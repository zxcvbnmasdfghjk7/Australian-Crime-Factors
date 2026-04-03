# load libraries
library(readabs)
library(dplyr)
library(readxl)
library(lubridate)
library(tidyr)
library(stringr)

# Define Paths for ABS data
# nsw data
nsw_abs_path <- download_abs_data_cube("recorded-crime-offenders", "2.%20Offenders%2C%20states%20and%20territories.xlsx")
# aus dataset
crime_offenders_aus <- read_xlsx(download_abs_data_cube("recorded-crime-offenders", "1.%20Offenders%2C%20Australia.xlsx"), sheet = "Table 1", skip = 5)
# vic data
# qld data
# tas data
# act data (includes jervis bay territory - is governed by ACT criminal law (refer to Jervis Bay Acceptance Act 1915)
# wa data
# sa data
# nt data

# Data Wrangling for NSW - Male
crime_offenders_nsw_male <- read_xlsx(nsw_abs_path, 
                                 sheet = "Table 7", 
                                 range = "A6:R24") %>%
  slice(-c(1)) %>%
  pivot_longer(cols = starts_with("20"), 
               names_to = "Financial_Year", 
               values_to = "Offences", 
               values_drop_na = FALSE, 
               values_transform = list(Offences = as.character)) %>%
  mutate(Financial_Year = str_replace_all(Financial_Year, "–", "-")) %>%
  mutate(Offences = as.numeric(Offences)) %>%
  rename(Offence_Type = `Principal offence(c)(d)`) %>%
  mutate(Offence_Type = replace_values(Offence_Type, "01 Homicide and related offences" ~ "Homicide"), 
         Offence_Type = replace_values(Offence_Type, "02 Acts intended to cause injury(e)" ~ "Acts_Injury"), 
         Offence_Type = replace_values(Offence_Type, "03 Sexual assault and related offences" ~ "Sexual_Assault"), 
         Offence_Type = replace_values(Offence_Type, "04 Dangerous/negligent acts(f)" ~ "Acts_Dangerous_Negligent"), 
         Offence_Type = replace_values(Offence_Type, "05 Abduction/harassment(e)" ~ "Abduction_Harassment"), 
         Offence_Type = replace_values(Offence_Type, "06 Robbery/extortion" ~ "Robbery_Extortion"), 
         Offence_Type = replace_values(Offence_Type, "07 Unlawful entry with intent" ~ "Unlawful_Entry_Intent"),
         Offence_Type = replace_values(Offence_Type, "08 Theft(g)" ~ "Theft"), 
         Offence_Type = replace_values(Offence_Type, "Fare evasion" ~ "Fare_Evasion"), 
         Offence_Type = replace_values(Offence_Type, "09 Fraud/deception" ~ "Fraud_Deception"), 
         Offence_Type = replace_values(Offence_Type, "10 Illicit drug offences" ~ "Illicit_Drugs"), 
         Offence_Type = replace_values(Offence_Type, "11 Weapons/explosives" ~ "Possession_Weapons_Explosives"), 
         Offence_Type = replace_values(Offence_Type, "12 Property damage and environmental pollution" ~ "Property_Damage_Environmental_Pollution"), 
         Offence_Type = replace_values(Offence_Type, "13 Public order offences" ~ "Public_Order"), 
         Offence_Type = replace_values(Offence_Type, "15 Offences against justice(h)" ~ "Justice"), 
         Offence_Type = replace_values(Offence_Type, "16 Miscellaneous offences" ~ "Miscellaneous_Other")) %>%
  mutate(Gender = "Male") %>%
  filter(!Offence_Type == "Total(i)")

# Data Wrangling for NSW - Female
crime_offenders_nsw_female <- read_xlsx(nsw_abs_path, sheet = "Table 7", range = "A6:R42") %>%
  slice(-(1:19)) %>%
  pivot_longer(cols = starts_with("20"), 
               names_to = "Financial_Year", 
               values_to = "Offences", 
               values_drop_na = FALSE, 
               values_transform = list(Offences = as.character)) %>%
  mutate(Financial_Year = str_replace_all(Financial_Year, "–", "-")) %>%
  mutate(Offences = as.numeric(Offences)) %>%
  rename(Offence_Type = `Principal offence(c)(d)`) %>%
  mutate(Financial_Year = replace_values(Financial_Year, "2017-18(d)" ~ "2017-18"), 
    Offence_Type = replace_values(Offence_Type, "01 Homicide and related offences" ~ "Homicide"), 
         Offence_Type = replace_values(Offence_Type, "02 Acts intended to cause injury(e)" ~ "Acts_Injury"), 
         Offence_Type = replace_values(Offence_Type, "03 Sexual assault and related offences" ~ "Sexual_Assault"), 
         Offence_Type = replace_values(Offence_Type, "04 Dangerous/negligent acts(f)" ~ "Acts_Dangerous_Negligent"), 
         Offence_Type = replace_values(Offence_Type, "05 Abduction/harassment(e)" ~ "Abduction_Harassment"), 
         Offence_Type = replace_values(Offence_Type, "06 Robbery/extortion" ~ "Robbery_Extortion"), 
         Offence_Type = replace_values(Offence_Type, "07 Unlawful entry with intent" ~ "Unlawful_Entry_Intent"),
         Offence_Type = replace_values(Offence_Type, "08 Theft(g)" ~ "Theft"), 
         Offence_Type = replace_values(Offence_Type, "Fare evasion" ~ "Fare_Evasion"), 
         Offence_Type = replace_values(Offence_Type, "09 Fraud/deception" ~ "Fraud_Deception"), 
         Offence_Type = replace_values(Offence_Type, "10 Illicit drug offences" ~ "Illicit_Drugs"), 
         Offence_Type = replace_values(Offence_Type, "11 Weapons/explosives" ~ "Possession_Weapons_Explosives"), 
         Offence_Type = replace_values(Offence_Type, "12 Property damage and environmental pollution" ~ "Property_Damage_Environmental_Pollution"), 
         Offence_Type = replace_values(Offence_Type, "13 Public order offences" ~ "Public_Order"), 
         Offence_Type = replace_values(Offence_Type, "15 Offences against justice(h)" ~ "Justice"), 
         Offence_Type = replace_values(Offence_Type, "16 Miscellaneous offences" ~ "Miscellaneous_Other")) %>%
  mutate(Gender = "Female") %>%
  filter(!Offence_Type == "Total(i)")

crime_offenders_nsw_total <- read_xlsx(nsw_abs_path, 
                                                sheet = "Table 7", 
                                                range = "A6:R60") %>%
  slice(-(1:37)) %>%
  pivot_longer(cols = starts_with("20"), 
               names_to = "Financial_Year", 
               values_to = "Offences", 
               values_drop_na = FALSE, 
               values_transform = list(Offences = as.character)) %>%
  mutate(Financial_Year = str_replace_all(Financial_Year, "–", "-")) %>%
  mutate(Offences = as.numeric(Offences)) %>%
  rename(Offence_Type = `Principal offence(c)(d)`) %>%
  mutate(Financial_Year = replace_values(Financial_Year, "2017-18(d)" ~ "2017-18"), 
         Offence_Type = replace_values(Offence_Type, "01 Homicide and related offences" ~ "Homicide"), 
         Offence_Type = replace_values(Offence_Type, "02 Acts intended to cause injury(e)" ~ "Acts_Injury"), 
         Offence_Type = replace_values(Offence_Type, "03 Sexual assault and related offences" ~ "Sexual_Assault"), 
         Offence_Type = replace_values(Offence_Type, "04 Dangerous/negligent acts(f)" ~ "Acts_Dangerous_Negligent"), 
         Offence_Type = replace_values(Offence_Type, "05 Abduction/harassment(e)" ~ "Abduction_Harassment"), 
         Offence_Type = replace_values(Offence_Type, "06 Robbery/extortion" ~ "Robbery_Extortion"), 
         Offence_Type = replace_values(Offence_Type, "07 Unlawful entry with intent" ~ "Unlawful_Entry_Intent"),
         Offence_Type = replace_values(Offence_Type, "08 Theft(g)" ~ "Theft"), 
         Offence_Type = replace_values(Offence_Type, "Fare evasion" ~ "Fare_Evasion"), 
         Offence_Type = replace_values(Offence_Type, "09 Fraud/deception" ~ "Fraud_Deception"), 
         Offence_Type = replace_values(Offence_Type, "10 Illicit drug offences" ~ "Illicit_Drugs"), 
         Offence_Type = replace_values(Offence_Type, "11 Weapons/explosives" ~ "Possession_Weapons_Explosives"), 
         Offence_Type = replace_values(Offence_Type, "12 Property damage and environmental pollution" ~ "Property_Damage_Environmental_Pollution"), 
         Offence_Type = replace_values(Offence_Type, "13 Public order offences" ~ "Public_Order"), 
         Offence_Type = replace_values(Offence_Type, "15 Offences against justice(h)" ~ "Justice"), 
         Offence_Type = replace_values(Offence_Type, "16 Miscellaneous offences" ~ "Miscellaneous_Other")) %>%
  mutate(Gender = "Other") %>%
  filter(!Offence_Type == "Total(i)")

crime_offenders_nsw_unknown <- bind_rows(crime_offenders_nsw_male, crime_offenders_nsw_female) %>%
  group_by(Offence_Type, Financial_Year) %>%
  summarise(Known_Offence = sum(Offences, na.rm = FALSE), .groups = 'drop') %>%
  left_join(crime_offenders_nsw_total, by = c("Offence_Type", "Financial_Year")) %>%
  mutate(True_Unknown_Offence = Offences - Known_Offence) %>%
  select(-Known_Offence, -Offences) %>%
  rename(Offences = True_Unknown_Offence) %>%
  filter(Offences >= 0)

# Final dataset
crime_offences_nsw <- bind_rows(crime_offenders_nsw_female, crime_offenders_nsw_male, crime_offenders_nsw_unknown) %>%
  mutate(State = "NSW")