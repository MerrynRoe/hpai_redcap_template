# Version: 2.1
# Date of last update: 19/10/2026

# Merging the unique links and contact details from RedCap to input to SMS messaging system
# For symptom follow up

# Load packages
pacman::p_load(
  rio,           # to import data
  here,          # to locate files
  tidyverse,     # to clean, handle, and plot the data (includes ggplot2 package)
  janitor,       # to clean column names
  ggplot2
)

# Run previous cleaning
source(here::here("code", "03_Cleaning for reporting and PHESS.R"))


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

# REDCap unique survey link
## As per Work instructions Section 12.3 (a) update line below to reflect updated .csv ##
## remember to name the export '_fu_link' to avoid confusion ##
link_dat <- read.csv(here::here("raw_data", "HPAIExposureManagementV21_Participants_2026-12-10_0913_fu_link.csv")) # Update with most recent version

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

genesis <- merged_data %>%
  filter(last_exposure_date_all >= date_10_days_ago) %>% # Filter based on the 10 day cutoff defined above
  select(first_name, contact_number, survey_link) %>%
  mutate(contact_number = paste0("+", contact_number))%>% # Format phone number for genesis
  mutate(first_name = str_to_title(first_name))

## Export sheet ready for genesis
### Note if you open this excel sheet the contact number formatting breaks - check in R not in excel ### 

write.csv(genesis, file = here::here("outputs", paste0("sms_list_sympt_fu_", format(Sys.time(), "%Y%m%d_%H%M"), ".csv")), row.names = FALSE)

