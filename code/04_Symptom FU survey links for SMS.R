# Version: 2.1
# Date of last update: 19/10/2026

# Merging the unique links and contact details from RedCap to input to SMS messaging system
# For symptom follow up

# NOTE: Review SMS follow-up eligibility criteria for each incident.
# Current code filters by exposure date only, not risk level.
# Consider adding a high-risk exposure filter if required.

# Load packages
pacman::p_load(
  rio,           # to import data
  here,          # to locate files
  tidyverse,     # to clean, handle, and plot the data (includes ggplot2 package)
  janitor,       # to clean column names
  ggplot2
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


# RUN PREVIOUS CLEANING -----------------------------------------------

source(file.path(
  project_dir,
  "code",
  "03_Cleaning for reporting and PHESS.R"
))



# # Don't forget to check your data!
# dat_clean %>%
#   #select(record_id, sms_consent, contains("exposure_date")) %>%
#   view()

# Cleaning further
contact_dat <- dat_clean %>%
  select(
    record_id,
    #sms_consent,
    phone_contact_list,
    first_name_contact_list, ## Note using name from contact list
    last_name_contact_list,
    exposure_date_ip1, # This is last date of IP1 exposure, helpful for SitReps
    last_exposure_date_all # This is last date of any exposure accross IP sites
  ) 

# There are still multiple rows per individual
contact_dat <- contact_dat %>%
  arrange(record_id, desc(last_exposure_date_all)) %>% # Sort with most recent exposure date/s first (might need checking per IP site)
  # One row per individual and back fill from repeat instances
  group_by(record_id) %>%
  summarise(
    across(everything(), ~ {
      x <- .
      if (all(is.na(x))) NA else x[which(!is.na(x))[1]]
    }),
    .groups = "drop"
  ) #%>%
  #filter(sms_consent == 1) # ensuring we only contact those who have consented for further SMS followup

# Renaming phone var
contact_dat <- contact_dat %>%
  mutate(contact_number = as.character(phone_contact_list),
         first_name = first_name_contact_list) %>%
  select(-phone_contact_list, first_name_contact_list)

# FIND AND IMPORT FOLLOW-UP SURVEY LINKS -------------------------------
# USER INPUT REQUIRED: Update filename pattern if needed.
# Searches raw_data and selects the most recently modified matching file.
# Follow-up link exports must end in _fu_link.csv.

file_pattern <- "HPAIToolV21_Participants_.*_fu_link\\.csv$"

# Find matching files
participant_files <- list.files(
  path = input_dir,
  pattern = file_pattern,
  full.names = TRUE
)

if (length(participant_files) == 0) {
  stop("No matching follow-up survey link files found in: ", input_dir)
}

# Select most recently modified matching file
participant_file <- participant_files[
  which.max(file.info(participant_files)$mtime)
]

message("Importing follow-up survey links: ", participant_file)

# Import participant links
link_dat <- read.csv(participant_file)


link_dat <- link_dat %>%
  clean_names() %>%
  rename(record_id = record) %>%
  filter(survey_link != "")

# Merge data
merged_data <- left_join(contact_dat, link_dat, by = "record_id") %>%
  mutate(exposure_date_ip1 = as.Date(exposure_date_ip1),
         #exposure_date_ip2 = as.Date(exposure_date_ip2),
         last_exposure_date_all =  as.Date(last_exposure_date_all))

# Filter to last high risk exposure in the last 10 days
date_10_days_ago <- Sys.Date() - 10 # Calculate the date 10 days ago from 'today' day of run

# PREPARE GRPHU SMS DISTRIBUTION LIST -----------------------------------

grphu_sms_distribution <- merged_data %>%
  
  # NOTE: Currently filters by exposure date only, not risk level.
  # Review eligibility criteria for each incident.
  filter(last_exposure_date_all >= date_10_days_ago) %>%
  
  select(first_name, contact_number, survey_link) %>%
  
  # Format phone number for SMS delivery
  mutate(contact_number = paste0("+", contact_number)) %>%
  
  filter(contact_number != "+NA") %>%
  
  mutate(
    first_name = str_to_title(first_name),
    
    # Create Telstra SMS gateway address for email-to-SMS distribution
    sms_email = paste0(
      contact_number,
      "@sms.tim.telstra.com"
    )
  )

# EXPORT SMS DISTRIBUTION FILES ----------------------------------------

library(openxlsx)

# Timestamp down to seconds
timestamp <- format(Sys.time(), "%Y%m%d_%H%M%S")

# Save CSV
write.csv(
  grphu_sms_distribution,
  file.path(
    output_dir,
    paste0("grphu_sms_distribution_symptom_fu_", timestamp, ".csv")
  ),
  row.names = FALSE
)

# STOP HERE: Open and check the file before proceeding (two files created csv for archiving and xlsx linked to power automate query which is overwritten each time its run).

# Create workbook
wb <- createWorkbook()

addWorksheet(wb, "SMS")

writeDataTable(
  wb,
  sheet = "SMS",
  x = grphu_sms_distribution,
  tableName = "SMS_Distribution"
)

# Save Excel workbook
saveWorkbook(
  wb,
  file = file.path(
    output_dir,
    "HPAI_sms_distribution_symptom_fu.xlsx"
  ),
  overwrite = TRUE
)