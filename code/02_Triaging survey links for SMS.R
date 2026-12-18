# Version: 2.1
# Date of last update: 8/12/2026

# Merging the unique links and contact details from RedCap to input to SMS messaging system
# For triage survey
# Ensure facility case list has been processed and uploaded to REDCap as per Set up work instructions section 11

# Load packages
# Loading packagaes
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


# Import updated REDCap data from API or adapt to be from a recent export

url <- "https://redcap.lrh.com.au/api/"
formData <- list("token"=keyring::key_get("hpai_redcap_token"),
                 content='record',
                 action='export',
                 format='csv',
                 type='flat',
                 csvDelimiter='',
                 rawOrLabel='raw',
                 rawOrLabelHeaders='raw',
                 exportCheckboxLabel='false',
                 exportSurveyFields='true',
                 exportDataAccessGroups='false',
                 returnFormat='json'
)
response <- httr::POST(url, body = formData, encode = "form")
redcap <- httr::content(response)

response$status_code 

# Pull IP1 name from the @SETVALUE annotation in REDCap metadata (update for IP2 etc)

metadata_form <- list(
  token = keyring::key_get("hpai_redcap_token"),
  content = "metadata",
  format = "json",
  returnFormat = "json"
)

metadata_response <- httr::POST(
  url,
  body = metadata_form,
  encode = "form"
)

metadata <- httr::content(
  metadata_response,
  as = "text",
  encoding = "UTF-8"
) %>%
  jsonlite::fromJSON() %>%
  as_tibble()

# Extract the value from:
# @SETVALUE="Apple Farm"

ip1_name <- metadata %>%
  filter(field_name == "ip_name_ip1") %>%
  pull(field_annotation) %>%
  stringr::str_match('@SETVALUE\\s*=\\s*"([^"]+)"') %>%
.[, 2]

# Stop if the IP1 name cannot be found
if (length(ip1_name) != 1 || is.na(ip1_name) || ip1_name == "") {
  stop(
    "The IP1 name could not be extracted from the @SETVALUE annotation for ip_name_ip1."
  )
}

contact_dat <- redcap %>%
  select(
    record_id,
    phone_contact_list,
    first_name_contact_list,
    triage_yn_ip1
  ) %>%
  mutate(
    ip_name_ip1 = ip1_name
  ) # Add other triage ip sites as needed


# FIND AND IMPORT REDCAP PARTICIPANT LINKS ------------------------------
# USER INPUT REQUIRED: Update the filename pattern if needed.
# Searches raw_data and selects the most recently modified matching file.

file_pattern <- "HPAIToolV21_Participants_.*\\.csv$"

# Find matching files
participant_files <- list.files(
  path = input_dir,
  pattern = file_pattern,
  full.names = TRUE
)

if (length(participant_files) == 0) {
  stop("No matching REDCap participant files found in: ", input_dir)
}

# Select most recently modified matching file
participant_file <- participant_files[
  which.max(file.info(participant_files)$mtime)
]

message("Importing REDCap participant links: ", participant_file)

# Import participant links
link_dat <- read.csv(participant_file)

link_dat <- link_dat %>%
  clean_names() %>%
  rename(record_id = record) %>%
  filter(survey_link != "")

# Merge data
merged_data <- left_join(contact_dat, link_dat, by = "record_id")


# Filter to send triage out if any triage exposure Qs are missing
## As per Work instructions Section 11.8 (b) update chunk below to reflect format required for your SMS system ##

grphu_sms_distribution <- merged_data %>%
  
  # When additional infected premises are included, update logic accordingly
  # filter(is.na(exposure_ip1_yn) | is.na(exposure_ip2_yn)) %>%
  
  filter(is.na(triage_yn_ip1)) %>%
  
  select(
    first_name_contact_list,
    phone_contact_list,
    survey_link,
    ip_name_ip1
  ) %>%
  
  # Format phone number for SMS delivery
  mutate(phone_contact_list = paste0("+", phone_contact_list)) %>%
  
  filter(phone_contact_list != "+NA") %>%
  
  mutate(
    first_name_contact_list = str_to_title(first_name_contact_list),
    
    # Create Telstra SMS gateway address for email-to-SMS distribution.
    sms_email = paste0(
      phone_contact_list,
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
    paste0("grphu_sms_distribution_", timestamp, ".csv")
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
    "HPAI_sms_distribution_triage.xlsx"
  ),
  overwrite = TRUE
)

