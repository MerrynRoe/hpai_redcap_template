# Version: 2.1
# Date of last update: 20/8/2026

# Formatting PHESS IDs generated from bulk upload to PHESS (report .txt file) ready to bulk upload into REDCap

# Code written by Alex Fidao (alexander.fidao@health.vic.gov.au)

################################################################################### 
##### Roster import output convert code for uploading PHESSIDs to REDCap     ##### 
################################################################################### 
### Code to read in the .txt roster import 'results' file and outputs           ###
### a csv with a list of the created PHESS IDs, with their first and last name. ###
################################################################################### 
#                                                                                 #
# The .txt roster import 'results' file contains                                  #
# a list of the PHESS IDs created by the roster import, with first name           #
# and last name. The .txt results file is dirty though, with a lot of other       #
# text that needs to be ignored.                                                  #
#                                                                                 #
# As discussed this code can be replaces with a PHAR code that just looks up      #
# cases linked to the relevent outbreak (if the .txt file is first used to link   #
# the newly created cases to their Outbreak) or to the OTHER_REFERENCES           #
# field, if we can get it added to the roster import template, which can contain  #
# the REDCap ID.                                                                  #
#                                                                                 #
################################################################################### 

### 0. SETUP

# Load packages
pacman::p_load(
  rio,           # to import data
  here,          # to locate files
  tidyverse,     # to clean, handle, and plot the data (includes ggplot2 package)
  janitor        # to clean column names
)

# SET UP SHARED PROJECT DIRECTORY --------------------------------------
# Automatically locates the SharePoint project folder for each user.
# Only update the project folder name if using a different project.

base_path <- file.path("C:", "Users", Sys.getenv("USERNAME"))

project_dirs <- list.dirs(
  path = base_path,
  recursive = TRUE,
  full.names = TRUE
)

project_dirs <- project_dirs[
  basename(project_dirs) == "hpai_redcap_template_v2.1" &
    grepl("GippslandHealthAlliance", project_dirs, fixed = TRUE)
]

if (length(project_dirs) == 0) {
  stop("Shared SharePoint project folder not found.")
}

if (length(project_dirs) > 1) {
  stop("Multiple matching project folders found. Check SharePoint sync locations.")
}

project_dir <- project_dirs[1]

# Set input and output directories
input_dir <- file.path(project_dir, "raw_data")
output_dir <- file.path(project_dir, "outputs")

# Create outputs folder if needed
dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)

### 1. INPUT DATA
txt.filename <- "1785736554240_phess_bulk_upload_20260803 V2_AF_result.txt"   # USER IMPUT REQUIRIED: adjust filename of input
txt.line.vector <- readLines(file.path(input_dir, txt.filename), warn = FALSE)

### 2. EXTRACT FIELDS

## regex with three capture groups: 
# 1. digits after "created new event"
# 2. the first whitespace-free token after "created new person", and
# 3. everything to end of line:
string.pattern <- "created new event (\\d+) and (?:created new person|modified existing person) (\\S+)\\s+(.+)$"

## str_match returns a character matrix match.matrix, with one row per input line:
# col 1 (V1) returns the part of the line that matches the format in string.pattern IF there was a match
# cols 2:4 = the three capture groups (V2 = PHESS ID, V3 / V4 = first / last name
# unmatched lines have NA entries for all cols
match.matrix <- str_match(txt.line.vector, string.pattern)

# convert match.matrix to a DF:
ROSTER_IMPORT_CASE_LIST <- data.frame(
  EVENT_ID   = match.matrix[, 2],
  FIRST_NAME = match.matrix[, 3],
  LAST_NAME  = str_trim(match.matrix[, 4]),
  stringsAsFactors = FALSE
)

ROSTER_IMPORT_CASE_LIST <- ROSTER_IMPORT_CASE_LIST[!is.na(ROSTER_IMPORT_CASE_LIST$EVENT_ID), ]   # drop non-matching lines

### 3. Left join with existing minimum dataset
## TODO - add mobile / contact number in for better matching specificity? ##

## Run REDCap cleaning for most upto date REDCap data
source(file.path(project_dir, "code","03_Cleaning for reporting and PHESS.R"))

# CREATE NAME VARIABLES FOR PHESS MATCHING ------------------------------
# Prioritise names provided during triage, falling back to contact list names.
# Automatically includes all IP sites defined in Script 03.

dat_clean <- dat_clean %>%
  mutate(
    first_name = first_name_contact_list,
    last_name = last_name_contact_list
  )

for (ip in ip_sites) {
  dat_clean <- dat_clean %>%
    mutate(
      first_name = coalesce(
        na_if(as.character(.data[[paste0("first_name_", ip)]]), ""),
        first_name
      ),
      last_name = coalesce(
        na_if(as.character(.data[[paste0("last_name_", ip)]]), ""),
        last_name
      )
    )
}

## Check for any First / Last name duplicates in both datasets
# # IMPORTANT ! Ensure duplicates are removed from data sources (REDCap / PHESS) before progressing
ROSTER_IMPORT_CASE_LIST %>%
  count(FIRST_NAME, LAST_NAME) %>%
  filter(n > 1)

dat_clean %>%
  count(first_name, last_name) %>%
  filter(n > 1)

## Clean name text for better matching

dat_clean_joined <- dat_clean %>%
  mutate(
    first_name_join = str_to_upper(str_trim(first_name)),
    last_name_join  = str_to_upper(str_trim(last_name))
  ) %>%
  left_join(
    ROSTER_IMPORT_CASE_LIST %>%
      mutate(
        FIRST_NAME_JOIN = str_to_upper(str_trim(FIRST_NAME)),
        LAST_NAME_JOIN  = str_to_upper(str_trim(LAST_NAME))
      ),
    by = c(
      "first_name_join" = "FIRST_NAME_JOIN",
      "last_name_join"  = "LAST_NAME_JOIN"
    )
  ) %>%
  mutate(phess_id = EVENT_ID) %>%
  select(record_id, first_name, last_name, phess_id)

# This section checks which entries did not have a PHESS ID in this report and will shoot a message with the diagnostic
unmatched_phess <- ROSTER_IMPORT_CASE_LIST %>%
  mutate(
    FIRST_NAME_JOIN = str_to_upper(str_trim(FIRST_NAME)),
    LAST_NAME_JOIN  = str_to_upper(str_trim(LAST_NAME))
  ) %>%
  left_join(
    dat_clean %>%
      mutate(
        first_name_join = str_to_upper(str_trim(first_name)),
        last_name_join  = str_to_upper(str_trim(last_name)),
        MATCHED = TRUE
      ) %>%
      select(first_name_join, last_name_join, MATCHED),
    by = c(
      "FIRST_NAME_JOIN" = "first_name_join",
      "LAST_NAME_JOIN"  = "last_name_join"
    )
  ) %>%
  filter(is.na(MATCHED)) %>%
  select(-FIRST_NAME_JOIN, -LAST_NAME_JOIN, -MATCHED)

if (nrow(unmatched_phess) > 0) {
  
  warning(
    paste0(
      nrow(unmatched_phess),
      " record(s) from PHESS could not be matched to REDCap. ",
      "Please review the following names:\n",
      paste(
        paste(unmatched_phess$FIRST_NAME, unmatched_phess$LAST_NAME),
        collapse = "\n"
      )
    ),
    call. = FALSE
  )
  
} else {
  
  message("✓ All PHESS records were successfully matched to REDCap.")
  
}

## Export ready for REDCap import
output.file <- file.path(output_dir, paste0("PHESS import event name links ", format(Sys.Date(), "%d%m%Y"), ".csv"))

write.csv(
  dat_clean_joined,
  output.file,
  row.names = FALSE,
  na = "" # Ensure 'NA' don't overwrite values
)
