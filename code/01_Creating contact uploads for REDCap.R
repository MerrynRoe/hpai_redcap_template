# Version: 2.0
# Date of last update: 19/10/2026
# Edited by Dorothy GRPHU 1/12/2026


# Importing facility contact lists and matching to existing REDCap IDs

# Load packages
# Loading packagaes
pacman::p_load(
  rio,           # to import data
  here,          # to locate files
  tidyverse,     # to clean, handle, and plot the data (includes ggplot2 package)
  janitor,       # to clean column names
  ggplot2,
  keyring
)

# search both local and SharePoint-synced folders
base_path <- file.path("C:", "Users", Sys.getenv("USERNAME"))

# helper function to find files dynamically
find_data_file <- function(pattern, search_dir) {
  files <- list.files(path = search_dir, 
                      pattern = pattern, 
                      recursive = TRUE, 
                      full.names = TRUE)
  
  if (length(files) == 0) {
    stop(paste("File not found for pattern:", pattern))
  } else if (length(files) > 1) {
    warning(paste("Multiple files found for", pattern, "- using the first one found."))
  }
  
  return(files[1])
}

uname<-Sys.getenv("USERNAME")

contacts_raw_file<-find_data_file("AI_contact_upload_template_test\\.csv$", base_path)

dir_path<-dirname(dirname(contacts_raw_file))


# Import caselist - ensure most up to date version
## As per Work instructions Section 11.2 (a) update line below to reflect the name of your new import .csv ##
dat_contacts_facility_ip1 <- read.csv(contacts_raw_file)

# Set up the Keyring to store your API
## As per Work instructions Section 9 - see how to set up your API keyring for safe API handling##
# Run the line below just once per machine, add a hash '#' to start of line after it has been run for the first time
#keyring::key_set("hpai_redcap_token")

# Import updated REDCap data from API or adapt to be from a recent export
## As per Work instructions Section 9.4 update line below to reflect url for your REDCap server ##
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

# Confirmed correct API endpoint via REDCap API Playground.
# Successful connection should return status code 200.
response$status_code 


# If REDCap is completely empty, create a skeleton dataframe
if (is.null(redcap) || nrow(as.data.frame(redcap)) == 0) {
  redcap <- tibble::tibble(
    record_id = numeric(),
    first_name = character(),
    phone = character(),
    exposure_ip1_yn = numeric(),
    contact_name = character(),
    contact_number = character()
  )
} else {
  redcap <- as.data.frame(redcap)
}

redcap <- redcap %>%
  select(
    any_of(c(
      "record_id",
      "phone_contact_list",
      "triage_yn_ip1"
    )),
    starts_with("first_name")
  )

# Collect the maximum Record ID to assign new Record IDs for new contacts
max_id <- if (length(redcap$record_id) == 0 || all(is.na(redcap$record_id))) {
  0
} else {
  max(redcap$record_id, na.rm = TRUE) #if no values (ie first import) = 0
}

# Match on key fields, ie first name and mobile number

dat_contacts_facility_ip1 <- dat_contacts_facility_ip1 %>%
  mutate(contact_list_ip1_yn  = 1) %>% ### Create contact list flag, ensure variable is updated per facility ###
  mutate(
    phone_formatted = phone %>%
      str_remove_all("[^0-9]") %>%          # remove spaces, +, brackets, etc.
      str_replace("^0", "") %>%             # drop leading 0 (e.g., 04...)
      str_replace("^61", "61") %>%          # ensure consistent 61 prefix
      { ifelse(str_starts(., "4"), paste0("61", .), .) } # add "61" if missing
  ) %>%
  mutate(contact_name = str_to_lower(first_name)) %>% # Create a name to use on the SMS's 'contact name'
  select(contact_name, phone_formatted, email)

# Ensure columns exist, even when REDCap is empty
required_vars <- c(
  "phone_contact_list",
  "first_name_contact_list",
  "record_id",
  "triage_yn_ip1"
)

for (var in required_vars) {
  if (!var %in% names(redcap)) {
    redcap[[var]] <- NA_character_
  }
}

redcap <- redcap %>%
  mutate(
    phone_formatted = phone_contact_list %>%
      str_remove_all("[^0-9]") %>%
      str_remove("^0") %>%
      str_replace("^61", "61") %>%
      {
        ifelse(
          str_starts(., "4"),
          paste0("61", .),
          .
        )
      } %>%
      as.character(),
    
    contact_name = first_name_contact_list %>%
      str_to_lower() %>%
      as.character()
  ) %>%
  select(
    any_of(c(
      "contact_name",
      "phone_formatted",
      "record_id",
      "triage_yn_ip1"
    ))
  )



dat_contacts_facility_ip1 <- dat_contacts_facility_ip1 %>%
  left_join(redcap,
            by = c("contact_name", "phone_formatted")) # Matches by phone and contact number

# Only upload new cases
dat_contacts_facility_ip1_new <- dat_contacts_facility_ip1 %>%
  filter(is.na(record_id))

dat_contacts_facility_ip1_new <- dat_contacts_facility_ip1_new %>%
   mutate(
    record_id = if_else(       # Create new REDCap ID adding to the last value of pulled data
      is.na(record_id),
      max_id + row_number(),   # sequential values
      record_id
    )
  ) %>%
  mutate(
    first_name_contact_list = str_to_title(contact_name),   # Capitalise first letter
    phone_contact_list = phone_formatted,
    contact_upload_date = format(Sys.Date(), "%d/%m/%Y"), # Used for PHESS bulk upload event_date
    email = str_trim(email),
    email = case_when(
    ## As per Work instructions Section 11.2 (B) update line/S below to reflect the default email you'd like to use ##
    is.na(email) ~ "grphu.epi@lrh.com.au", # email can't be missing to get a unique link, using EPI email as default
    email == "" ~ "grphu.epi@lrh.com.au",
    !is.na(email) ~ email
  )) %>%
  select(record_id, everything(), -triage_yn_ip1, -phone_formatted, -contact_name)

# Export .csv to import into REDCap
timestamp <- format(Sys.time(), "%Y-%m-%d_%H-%M-%S")

# output_dir <- file.path("outputs")

dir.create(
  dir_path,
  showWarnings = FALSE,
  recursive = TRUE
)

write.csv(
  dat_contacts_facility_ip1_new,
  file.path(
    dir_path,
    "outputs",
    paste0(
      "TEST_REDCap_Import_",
      format(Sys.time(), "%Y%m%d_%H%M"),
      ".csv"
    )
  ),
  row.names = FALSE
)

