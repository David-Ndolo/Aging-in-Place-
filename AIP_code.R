# Setting Working Directory

setwd("C:/Users/King David/OneDrive/Documents/Aging Project")


# Read datasets
CHURP <- read.csv("CHURP_Generational_Wealth_AIP.csv", stringsAsFactors = FALSE)
Geocoded <- read.csv("Geocoded_with_ACS_Full_6_29.csv", stringsAsFactors = FALSE)

# Merge as discussed
# Load dplyr for %>% and data manipulation
library(dplyr)

geo_vars <- Geocoded %>%
  select(RECORD.ID.NUMBER, INTERPOLATED.LONGITUDE.AND.LATITUDE, INTPTLAT, INTPTLON, 
         state_name, total_popE, median_incomeE, per_capita_incomeE, 
         poverty_totalE, poverty_belowE, hs_gradE, college_gradE, 
         unemploymentE, labor_forceE, rentersE, ownersE, median_rentE, median_home_valueE,
         vehicle_access_noneE, commute_driveE, commute_publicE, work_from_homeE,
         commute_timeE, internet_subscribedE, disability_totalE, disabledE, health_insuredE,
         computer_ownedE, gini_indexE, white_aloneE, black_aloneE, american_indian_aloneE,
         asian_aloneE, native_hawaiian_aloneE, other_race_aloneE, two_or_more_racesE,
         hispanic_latinoE)

#CHURP_with_ACS_9_24_2025 <- CHURP %>%
  left_join(geo_vars, by = c("Participant_ID" = "RECORD.ID.NUMBER")) %>%
  rename(longitude = INTERPOLATED.LONGITUDE.AND.LATITUDE,
         latitude = INTPTLAT)

# Save merged dataset
write.csv(CHURP_with_ACS_9_24_2025 , "CHURP_with_ACS_9_24_2025_merged.csv", row.names = FALSE)



#NEXT PERSON SHOULD ALWYAS START HERE 

#IMPORTING THE DATA


# --- Clean environment ---
rm(list = ls())
if(!is.null(dev.list())) dev.off()
cat("\014")

# --- Set working directory ---
setwd("C:/Users/King David/OneDrive/Documents/Aging Project")

# --- Read dataset ---
data_AIP <- read.csv("CHURP_with_ACS_9_24_2025_merged.csv", stringsAsFactors = FALSE)

# --- Preview ---
head(data_AIP)

# --- Load dplyr and remove duplicates ---
library(dplyr)
data_AIP <- data_AIP %>%
  distinct(Participant_ID, .keep_all = TRUE)



#NEIGHBORBORHOOD FROM ASC
# Update the xfun package
#install.packages("xfun")
library(xfun)
library(dplyr)
library(kableExtra)
library(vtable)
library(openxlsx)

# Define your neighborhood-level variable list from image
neighborhood_vars_extended <- c(
  "total_popE", "median_incomeE", "per_capita_incomeE", "poverty_totalE", "poverty_belowE",
  "hs_gradE", "college_gradE", "unemploymentE", "labor_forceE", "rentersE", "ownersE",
  "median_rentE", "median_home_valueE", "vehicle_access_noneE", "commute_driveE", "commute_publicE",
  "work_from_homeE", "commute_timeE", "internet_subscribedE", "disability_totalE", "disabledE",
  "health_insuredE", "computer_ownedE", "gini_indexE",
  "white_aloneE", "black_aloneE", "american_indian_aloneE", "asian_aloneE",
  "native_hawaiian_aloneE", "other_race_aloneE", "two_or_more_racesE", "hispanic_latinoE"
)

# Subset your data
neigh_full_summary <- data_AIP %>%
  select(all_of(neighborhood_vars_extended))

# Compute summary statistics
neigh_stats_full <- st(neigh_full_summary, add.median = TRUE, digits = 4, out = "return")

# Display with nice formatting
kbl(neigh_stats_full, caption = "Summary Statistics: Neighborhood-Level Variables") %>%
  kable_styling(bootstrap_options = c("striped", "hover"), full_width = FALSE)

# Export to Excel
#write.xlsx(as.data.frame(neigh_stats_full), file = "neighborhood_full_summary.xlsx", rowNames = TRUE)



#Exporting Neighborhood Characteristics in form of HTML
library(kableExtra)

kbl(neigh_stats_full, caption = "Neighborhood-Level Summary Statistics") %>%
  kable_styling(bootstrap_options = c("striped", "hover"), full_width = FALSE) %>%
  save_kable("Neighborhood_Summary.html")



#DEFINING VARIABLES DEMOGRAPHIC VARIABLES


## Race
library(dplyr)

data_AIP$Race_code <- recode(data_AIP$Race,
                             "White" = 1,
                             "Black/African American" = 2,
                             "Asian" = 3,
                             "Hispanic" = 4,
                             "Native American" = 5,
                             "Alaska Native" = 6,
                             "Native Hawaiian/Pacific Islander" = 7,
                             "Mixed race/Multiracial" = 8,
                             "Other (please specify)" = 9
)

head(data_AIP[c("Race", "Race_code")])
summary(data_AIP[c("Race", "Race_code")])
#View(data_AIP)

# Convert Race_code to a factor with labels
data_AIP$Race_factor <- factor(data_AIP$Race_code,
                               levels = 1:9,
                               labels = c("White",
                                          "Black/African American",
                                          "Asian",
                                          "Hispanic",
                                          "Native American",
                                          "Alaska Native",
                                          "Native Hawaiian/Pacific Islander",
                                          "Mixed race/Multiracial",
                                          "Other (please specify)"))

# Now count and arrange
library(dplyr)

data_AIP %>%
  count(Race_factor) %>%
  arrange(Race_factor)
#Creating columns for each race
# Create one-hot encoded columns for each race
data_AIP <- data_AIP %>%
  mutate(
    White = ifelse(Race == "White", 1, 0),
    Black_African_American = ifelse(Race == "Black/African American", 1, 0),
    Asian = ifelse(Race == "Asian", 1, 0),
    Hispanic = ifelse(Race == "Hispanic", 1, 0),
    Native_American = ifelse(Race == "Native American", 1, 0),
    Alaska_Native = ifelse(Race == "Alaska Native", 1, 0),
    Native_Hawaiian_Pacific_Islander = ifelse(Race == "Native Hawaiian/Pacific Islander", 1, 0),
    Mixed_race_Multiracial = ifelse(Race == "Mixed race/Multiracial", 1, 0),
    Other = ifelse(Race == "Other (please specify)", 1, 0)
  )

# Check the first few rows to confirm
head(data_AIP[, c("Race", "White", "Black_African_American", "Asian", "Hispanic")])



#Two race cayegory

data_AIP <- data_AIP %>%
  mutate(
    Black_binary = case_when(
      Race == "Black/African American" ~ 1,
      !is.na(Race) & Race != "Black/African American" ~ 0,
      is.na(Race) ~ NA_real_
    )
  )

# Check
table(data_AIP$Black_binary, useNA = "ifany")


# Gender 
library(dplyr)

## Recode Gender into numeric codes
data_AIP$Gender_code <- recode(data_AIP$gender,
                               "Male" = 1,
                               "Female" = 2,
                               "Other" = 3)

# View the first few rows to check
head(data_AIP[c("gender", "Gender_code")])

# Create dummy variables for each gender category
data_AIP <- data_AIP %>%
  mutate(
    Male = ifelse(gender == "Male", 1, 0),
    Female = ifelse(gender == "Female", 1, 0),
    Other = ifelse(gender == "Other", 1, 0)
  )

# Check dummy columns
head(data_AIP[, c("gender", "Male", "Female", "Other")])


summary(data_AIP$Other)



# Two Gender Category
data_AIP <- data_AIP %>%
  mutate(
    Female_binary = ifelse(gender == "Female", 1, 0)
  )

# Quick check
table(data_AIP$Female_binary, useNA = "ifany")



#MARITAL STATUS

library(dplyr)

data_AIP <- data_AIP %>%
  # Recode marital status into numeric codes
  mutate(
    marital_status_code = recode(marital_status,
                                 "Married" = 1,
                                 "Civil union" = 2,
                                 "Separated/Divorced" = 3,
                                 "Single" = 4,
                                 "Widowed/widower" = 5),
    # Binary demographic variables (NA treated as 0)
    Black_binary = ifelse(Race == "Black/African American", 1, 0),
    Female_binary = ifelse(gender == "Female", 1, 0),
    Married_binary = ifelse(marital_status == "Married", 1, 0),
    # Dummies for marital status categories
    Married = ifelse(marital_status == "Married", 1, 0),
    Civil_union = ifelse(marital_status == "Civil union", 1, 0),
    Separated_Divorced = ifelse(marital_status == "Separated/Divorced", 1, 0),
    Single = ifelse(marital_status == "Single", 1, 0),
    Widowed_widower = ifelse(marital_status == "Widowed/widower", 1, 0)
  )

# Quick checks
table(data_AIP$Black_binary)
table(data_AIP$Female_binary)
table(data_AIP$Married_binary)
summary(data_AIP[, c("Married", "Civil_union", "Separated_Divorced", "Single", "Widowed_widower")])



#VETERAN STATUS

## Create binary military status: 1 = Yes, 0 = No or others

# Create a proper 0/1 binary variable for veteran status
data_AIP <- data_AIP %>%
  mutate(veteran_status_Yes = ifelse(veteran_status == "Yes", 1, 0))

# Check counts
table(data_AIP$veteran_status_Yes, useNA = "ifany")




#LIVING ARRANGEMENT
library(dplyr)

# Recode to numeric
data_AIP <- data_AIP %>%
  mutate(
    living_arrangement_code = recode(living_arrangement,
                                     "I am the only adult in the household" = 1,
                                     "I live with my spouse/partner/significant other" = 2,
                                     "I live with my extended family (includes spouse/partner/significant other and/or children and/or grandchildren)" = 3,
                                     .default = NA_real_
    )
  )

# Convert to labeled factor
data_AIP <- data_AIP %>%
  mutate(
    living_arrangement_factor = factor(
      living_arrangement_code,
      levels = 1:3,
      labels = c("Only adult in household", 
                 "Live with spouse/partner", 
                 "Live with extended family")
    )
  )

# Create dummy variables
data_AIP <- data_AIP %>%
  mutate(
    Only_adult = ifelse(living_arrangement == "I am the only adult in the household", 1, 0),
    Live_with_spouse_partner = ifelse(living_arrangement == "I live with my spouse/partner/significant other", 1, 0),
    Live_with_extended_family = ifelse(living_arrangement == "I live with my extended family (includes spouse/partner/significant other and/or children and/or grandchildren)", 1, 0)
  )

# View first few rows to verify
head(data_AIP[, c("living_arrangement", "living_arrangement_code", "living_arrangement_factor",
                  "Only_adult", "Live_with_spouse_partner", "Live_with_extended_family")])



summary(data_AIP$Live_with_extended_family)
table(data_AIP$Live_with_extended_family)
summary(data_AIP$Only_adult)
table(data_AIP$Only_adult)


#EMPLOYMENT STATUS

library(dplyr)

data_AIP <- data_AIP %>%
  # Numeric code for employment status
  mutate(
    employment_status_code = recode(employment_status,
                                    "Self-employed" = 1,
                                    "Full-time employment" = 2,
                                    "Part-time employment" = 3,
                                    "Permanently unable to work due to illness or disability" = 4,
                                    "Unemployed including temporary layoff" = 5,
                                    "Retired" = 6),
    # Factor with labels
    employment_status_factor = factor(employment_status_code,
                                      levels = 1:6,
                                      labels = c("Self-employed",
                                                 "Full-time employment",
                                                 "Part-time employment",
                                                 "Unable to work",
                                                 "Unemployed",
                                                 "Retired")),
    # One-hot binary columns (NA treated as 0)
    Self_employed = ifelse(employment_status == "Self-employed", 1, 0),
    Full_time_employment = ifelse(employment_status == "Full-time employment", 1, 0),
    Part_time_employment = ifelse(employment_status == "Part-time employment", 1, 0),
    Unable_to_work = ifelse(employment_status == "Permanently unable to work due to illness or disability", 1, 0),
    Unemployed = ifelse(employment_status == "Unemployed including temporary layoff", 1, 0),
    Retired = ifelse(employment_status == "Retired", 1, 0)
  )

# Quick check
table(data_AIP$Self_employed)
table(data_AIP$Full_time_employment)
table(data_AIP$Unemployed)
table(data_AIP$Retired)





#HOME OWNERSHIP
library(dplyr)

data_AIP <- data_AIP %>%
  mutate(
    home_ownership_binary = ifelse(home_ownership == "Yes", 1, 0)  # Yes = 1, No or NA = 0
  )

# Quick frequency check
table(data_AIP$home_ownership_binary)


# yes and NA FOR 1
library(dplyr)

data_AIP <- data_AIP %>%
  mutate(
    home_ownership_NA_yes = ifelse(is.na(home_ownership) | home_ownership == "Yes", 1, 0)
  )

# Quick frequency check
table(data_AIP$home_ownership_NA_yes)

sum(is.na(data_AIP$home_ownership))   #Seems like there is no NA



#PLAN TO AGE IN PLACE
library(dplyr)

data_AIP <- data_AIP %>%
  mutate(
    planto_age_in_place_yes = ifelse(planto_age_in_place == "Yes", 1, 0)  # Yes=1, No/NA=0
  )

# Quick frequency check
table(data_AIP$planto_age_in_place_yes)

# Preview first few rows
head(data_AIP[, c("planto_age_in_place", "planto_age_in_place_yes")])



#Yes OR UNSURE TREATED AS 1 Otherwise zero
#library(dplyr)

data_AIP <- data_AIP %>%
  mutate(
    planto_age_in_place_yes_unsure = ifelse(planto_age_in_place %in% c("Yes", "I'm not sure"), 1, 0)
  )

# Quick frequency check
table(data_AIP$planto_age_in_place_yes_unsure)

# Preview first few rows
head(data_AIP[, c("planto_age_in_place", "planto_age_in_place_yes_unsure")])




#REASONS FOR AGING IN PLACE
# Recode RAIP responses to binary (1 = selected reason, 0 = not selected or NA)
# RAIP binary coding block with NA handled
data_AIP <- data_AIP %>%
  mutate(
    RAIP_familiarity_environment_code = ifelse(!is.na(RAIP_familiarity_environment) & RAIP_familiarity_environment == "I am familiar with and feel comfortable in my home environment", 1, 0),
    RAIP_Indpendence_autonomy_code = ifelse(!is.na(RAIP_Indpendence_autonomy) & RAIP_Indpendence_autonomy == "I desire to maintain independence and autonomy", 1, 0),
    RAIP_emotional_attachment_code = ifelse(!is.na(RAIP_emotional_attachment) & RAIP_emotional_attachment == "I have emotional attachment to my home and community", 1, 0),
    RAIP_family_friends_code = ifelse(!is.na(RAIP_family_friends) & RAIP_family_friends == "I live close to my family and friends", 1, 0),
    RAIP_resource_support_systems_code = ifelse(!is.na(RAIP_resource_support_systems) & RAIP_resource_support_systems == "I have access to familiar resources and support systems", 1, 0),
    RAIP_cost_effectiveness_code = ifelse(!is.na(RAIP_cost_effectiveness) & RAIP_cost_effectiveness == "It is more cost effective than other living arrangements", 1, 0),
    RAIP_healthcare_services_code = ifelse(!is.na(RAIP_healthcare_services) & RAIP_healthcare_services == "I have necessary healthcare services nearby", 1, 0),
    RAIP_avoid_stress_relocation_code = ifelse(!is.na(RAIP_avoid_stress_relocation) & RAIP_avoid_stress_relocation == "I want to avoid the stress and disruption associated with relocation", 1, 0),
    RAIP_preservestability_continuity_code = ifelse(!is.na(RAIP_preservestability_continuity) & RAIP_preservestability_continuity == "I want to preserve a sense of stability and continuity", 1, 0),
    RAIP_passonhome_code = ifelse(!is.na(RAIP_passonhome) & RAIP_passonhome == "I want to pass on my home to my children", 1, 0)
  )

summary(data_AIP$RAIP_familiarity_environment_code)
table(data_AIP$RAIP_avoid_stress_relocation_code)



# -----------------------------
# Compute RAIP overall score (proportion of items selected)
# -----------------------------
raip_items <- c(
  "RAIP_familiarity_environment_code",
  "RAIP_Indpendence_autonomy_code",
  "RAIP_emotional_attachment_code",
  "RAIP_family_friends_code",
  "RAIP_resource_support_systems_code",
  "RAIP_cost_effectiveness_code",
  "RAIP_healthcare_services_code",
  "RAIP_avoid_stress_relocation_code",
  "RAIP_preservestability_continuity_code",
  "RAIP_passonhome_code"
)

data_AIP <- data_AIP %>%
  rowwise() %>%
  mutate(RAIP_score_proportion = sum(c_across(all_of(raip_items)), na.rm = TRUE) / length(raip_items)) %>%
  ungroup()

# Check summary
summary(data_AIP$RAIP_score_proportion)



#BENEFITS OF AGING IN PLACE

data_AIP <- data_AIP %>%
  mutate(
    BAIP_environment_familiarity_code = ifelse(!is.na(BAIP_environment_familiarity) & BAIP_environment_familiarity == "Familiar surroundings", 1, 0),
    BAIP_independent_living_code = ifelse(!is.na(BAIP_independent_living) & BAIP_independent_living == "Independent living", 1, 0),
    BAIP_emotional_wellbeing_code = ifelse(!is.na(BAIP_emotional_wellbeing) & BAIP_emotional_wellbeing == "Emotional well-being", 1, 0),
    BAIP_community_connection_code = ifelse(!is.na(BAIP_community_connection) & BAIP_community_connection == "Community connection", 1, 0),
    BAIP_assistedliving_facility_code = ifelse(!is.na(BAIP_assistedliving_facility) & BAIP_assistedliving_facility == "Cheaper than staying in an assisted living facility", 1, 0),
    BAIP_sense_continuity_code = ifelse(!is.na(BAIP_sense_continuity) & BAIP_sense_continuity == "Sense of continuity", 1, 0),
    BAIP_hassle_moving_code = ifelse(!is.na(BAIP_hassle_moving) & BAIP_hassle_moving == "Avoid the hassle of moving", 1, 0),
    BAIP_safety_code = ifelse(!is.na(BAIP_safety) & BAIP_safety == "Feel safer at home", 1, 0),
    BAIP_none_code = ifelse(!is.na(BAIP_none) & BAIP_none == "None", 1, 0),
    BAIP_other_code = ifelse(!is.na(BAIP_other) & BAIP_other == "Other (please specify)", 1, 0)
  )

head(data_AIP %>% 
       select(starts_with("BAIP_") & ends_with("_code")), 10)


summary(data_AIP$BAIP_assistedliving_facility_code)
table(data_AIP$BAIP_community_connection_code)

#BAIP SCORE

library(dplyr)

data_AIP <- data_AIP %>%
  mutate(
    BAIP_total_score = BAIP_environment_familiarity_code +
      BAIP_independent_living_code +
      BAIP_emotional_wellbeing_code +
      BAIP_community_connection_code +
      BAIP_assistedliving_facility_code +
      BAIP_sense_continuity_code +
      BAIP_hassle_moving_code +
      BAIP_safety_code +
      BAIP_other_code +
      BAIP_none_code
  ) %>%
  # If "None" selected, override score to 0
  mutate(
    BAIP_total_score = ifelse(BAIP_none_code == 1, 0, BAIP_total_score)
  ) %>%
  mutate(
    BAIP_score_proportion = BAIP_total_score / 10,
    BAIP_score_percent = BAIP_score_proportion * 100,
    BAIP_score_label = paste0(BAIP_total_score, "/10")
  )

# View first few results
head(data_AIP %>% select(BAIP_total_score, BAIP_score_proportion, BAIP_score_percent, BAIP_score_label), 10)

head(data_AIP$BAIP_score_proportion)
table(data_AIP$BAIP_score_proportion)

# LIMITATIONS OF AGING IN PLACE

data_AIP <- data_AIP %>%
  mutate(
    LAIP_lack_safety_code = ifelse(grepl("Lack of personal/neighborhood safety", LAIP_lack_safety, ignore.case = TRUE), 1, 0),
    LAIP_goods_and_services_code = ifelse(grepl("My ability to access local goods and services", LAIP_goods_and_services, ignore.case = TRUE), 1, 0),
    LAIP_availability_goods_service_code = ifelse(grepl("Local availability of good and services", LAIP_availability_goods_service, ignore.case = TRUE), 1, 0),
    LAIP_stress_oncaregiver_code = ifelse(grepl("Too much stress on caregiver", LAIP_stress_oncaregiver, ignore.case = TRUE), 1, 0),
    LAIP_farfrom_relatives_code = ifelse(grepl("Too far away from relatives", LAIP_farfrom_relatives, ignore.case = TRUE), 1, 0),
    LAIP_cost_of_repairs_code = ifelse(grepl("Cost of making repairs", LAIP_cost_of.repairs, ignore.case = TRUE), 1, 0),
    LAIP_home_disrepair_code = ifelse(grepl("Home in disrepair", LAIP_home_disrepair, ignore.case = TRUE), 1, 0),
    LAIP_none_code = ifelse(grepl("None", LAIP_none, ignore.case = TRUE), 1, 0),
    LAIP_other_code = ifelse(grepl("Other", LAIP_other, ignore.case = TRUE), 1, 0)
  )

# View first 10 rows of these new binary columns to verify
head(data_AIP %>% select(starts_with("LAIP_") & ends_with("_code")), 10)

## LIMITATION SCORE
library(dplyr)

data_AIP <- data_AIP %>%
  mutate(
    LAIP_total_score = LAIP_lack_safety_code +
      LAIP_goods_and_services_code +
      LAIP_availability_goods_service_code +
      LAIP_stress_oncaregiver_code +
      LAIP_farfrom_relatives_code +
      LAIP_cost_of_repairs_code +
      LAIP_home_disrepair_code +
      LAIP_other_code +
      LAIP_none_code  # include or exclude depending on logic
  ) %>%
  # If "None" is selected, override score to 0 (assuming "None" means no limitations)
  mutate(
    LAIP_total_score = ifelse(LAIP_none_code == 1, 0, LAIP_total_score)
  ) %>%
  mutate(
    LAIP_score_proportion = LAIP_total_score / 9,
    LAIP_score_percent = LAIP_score_proportion * 100,
    LAIP_score_label = paste0(LAIP_total_score, "/10")
  )

# View first 10 results for scores
head(data_AIP %>% select(LAIP_total_score, LAIP_score_proportion, LAIP_score_percent, LAIP_score_label), 10)

# Summary statistics
summary(data_AIP$LAIP_score_proportion)



#YEAR OF HOME MODIFICATION

# Recode year_renovated into numeric code and binary indicators
data_AIP <- data_AIP %>%
  mutate(
    # Numeric code
    year_renovated_code = recode(year_renovated,
                                 "This year" = 1,
                                 "1 year ago" = 2,
                                 "2 years ago" = 3,
                                 "3 years ago" = 4,
                                 "4 or More Years Ago" = 5,
                                 .default = NA_real_),
    
    # Binary columns
    year_renovated_this_year = ifelse(year_renovated == "This year", 1, 0),
    year_renovated_1_year = ifelse(year_renovated == "1 year ago", 1, 0),
    year_renovated_2_years = ifelse(year_renovated == "2 years ago", 1, 0),
    year_renovated_3_years = ifelse(year_renovated == "3 years ago", 1, 0),
    year_renovated_4plus_years = ifelse(year_renovated == "4 or More Years Ago", 1, 0)
  )

# View first 10 rows of relevant columns
head(data_AIP %>%
       select(year_renovated, year_renovated_code,
              year_renovated_this_year, year_renovated_1_year,
              year_renovated_2_years, year_renovated_3_years,
              year_renovated_4plus_years), 10)


##PASSING WEALTH TO YOUNG GENERATION
library(dplyr)

# Recode anticipate_passwealth into numeric codes
data_AIP <- data_AIP %>%
  mutate(anticipate_passwealth_code = recode(anticipate_passwealth,
                                             "Yes" = 1,
                                             "No" = 2,
                                             "I’m not sure." = 3,
                                             .default = NA_real_))

# Convert to factor with labels
data_AIP$anticipate_passwealth_factor <- factor(data_AIP$anticipate_passwealth_code,
                                                levels = 1:3,
                                                labels = c("Yes", "No", "I’m not sure."))

# View the first 10 rows
head(data_AIP %>% 
       select(anticipate_passwealth, anticipate_passwealth_code, anticipate_passwealth_factor), 10)

###Yes to passing wealth

# BINARY: Anticipate passing wealth (1 = Yes, 0 = otherwise)
data_AIP <- data_AIP %>%
  mutate(anticipate_passwealth_yes_code = ifelse(anticipate_passwealth == "Yes", 1, 0))

summary(data_AIP$anticipate_passwealth_yes_code)
table(data_AIP$anticipate_passwealth_yes_code)



#PASS WEALTH-Yes and I'm not sure


library(dplyr)

data_AIP <- data_AIP %>%
  mutate(
    anticipate_passwealth_yes_unsure = ifelse(
      anticipate_passwealth %in% c("Yes", "I'm not sure", "I'm not sure."), 1, 0
    )
  )

# Quick frequency check
table(data_AIP$anticipate_passwealth_yes_unsure)

# Preview first few rows
head(data_AIP[, c("anticipate_passwealth", "anticipate_passwealth_yes_unsure")])




#TYPE OF WEALTH TO PASS 
data_AIP <- data_AIP %>%
  mutate(
    financial_assets_passed_code = ifelse(grepl("Financial assets", financial_assets_passed), 1, 0),
    home_passed_code = ifelse(grepl("Home", home_passed), 1, 0),
    business_passed_code = ifelse(grepl("Business", business_passed), 1, 0),
    land_passed_code = ifelse(grepl("Land", land_passed), 1, 0),
    personal_property_passed_code = ifelse(grepl("Personal property", personal_property_passed), 1, 0),
    not_sure_passed_code = ifelse(grepl("I'm not sure what type yet", notsure_what_topass), 1, 0),
    other_passed_code = ifelse(grepl("Other", other_type_passed) | grepl("Other", other_type_passed.1), 1, 0)
  )

#View(data_AIP)

# View first 10 rows of new binary columns:
head(data_AIP %>% 
       select(financial_assets_passed_code, home_passed_code, business_passed_code,
              land_passed_code, personal_property_passed_code, not_sure_passed_code, other_passed_code), 10)
table(data_AIP %>% 
       select(financial_assets_passed_code, home_passed_code, business_passed_code,
              land_passed_code, personal_property_passed_code, not_sure_passed_code, other_passed_code), 10)

table(data_AIP$financial_assets_passed_code)
table(data_AIP$home_passed_code)
table(data_AIP$business_passed_code)
table(data_AIP$land_passed_code)
table(data_AIP$personal_property_passed_code)
table(data_AIP$not_sure_passed_code)
table(data_AIP$other_passed_code)


#IMPORTANCE OF PASSING WEALTH

library(dplyr)

data_AIP <- data_AIP %>%
  mutate(
    imp_not_important = ifelse(importanceof_passing_wealth == "Not important at all", 1, 0),
    imp_somewhat_important = ifelse(importanceof_passing_wealth == "Somewhat important", 1, 0),
    imp_very_important = ifelse(importanceof_passing_wealth == "Very important", 1, 0),
    imp_not_applicable = ifelse(importanceof_passing_wealth == "Not applicable/I don’t know", 1, 0)
  )

# Quick frequency checks
table(data_AIP$imp_not_important, useNA = "ifany")
table(data_AIP$imp_somewhat_important, useNA = "ifany")
table(data_AIP$imp_very_important, useNA = "ifany")
table(data_AIP$imp_not_applicable, useNA = "ifany")

# Preview first few rows
head(data_AIP[, c("importanceof_passing_wealth",
                  "imp_not_important",
                  "imp_somewhat_important",
                  "imp_very_important",
                  "imp_not_applicable")])


data_AIP <- data_AIP %>%
  mutate(
    importance_passwealth_binary = ifelse(
      importanceof_passing_wealth %in% c("Somewhat important", "Very important"), 1, 0
    )
  )

# Quick frequency check
table(data_AIP$importance_passwealth_binary, useNA = "ifany")

# Preview first few rows
head(data_AIP[, c("importanceof_passing_wealth", "importance_passwealth_binary")])



# TYPE OF ARRANGEMENT TO PASSING WEALTH
data_AIP <- data_AIP %>%
  mutate(
    # Use grepl to catch variations and ignore case
    will_arrangement_code = ifelse(grepl("Have a will", will_arrangement, ignore.case = TRUE), 1, 0),
    trust_arrangement_code = ifelse(grepl("Created a trust", trust_arrangement, ignore.case = TRUE), 1, 0),
    beneficiary_deed_code = ifelse(grepl("Added beneficiary to deed", beneficiary_to_deed, ignore.case = TRUE), 1, 0),
    beneficiary_financial_account_code = ifelse(grepl("Added beneficiary to financial account", beneficiary_financial_account, ignore.case = TRUE), 1, 0)
  )

# Preview first 10 rows of the new codes
head(data_AIP %>% select(
  will_arrangement_code, trust_arrangement_code, 
  beneficiary_deed_code, beneficiary_financial_account_code), 10)



#MIDPOINT INCOME
library(dplyr)
library(stringr)

data_AIP <- data_AIP %>%
  mutate(
    income_midpoint = case_when(
      str_detect(household_income, "^\\$") ~ {
        # Clean and extract low/high ends of the range
        numeric_range <- str_extract_all(household_income, "\\d{1,3},?\\d{0,3}")
        
        sapply(numeric_range, function(x) {
          if (length(x) == 2) {
            # Remove commas and convert to numeric
            low <- as.numeric(gsub(",", "", x[1]))
            high <- as.numeric(gsub(",", "", x[2]))
            return((low + high) / 2)
          } else {
            return(NA_real_)
          }
        })
      },
      str_detect(household_income, "Below\\s*\\$10,000") ~ 5000,
      str_detect(household_income, "\\*No Response\\*") ~ NA_real_,
      TRUE ~ NA_real_
    )
  )

data_AIP %>%
  select(household_income, income_midpoint) %>%
  distinct() %>%
  arrange(income_midpoint)


#VALUE OF ASSET PASSED ON


library(dplyr)
library(stringr)

data_AIP <- data_AIP %>%
  mutate(
    # Remove commas and dollar signs if present
    value_of_asset_passed = str_replace_all(value_of_asset_passed, "[\\$,]", ""),
    # Convert to numeric
    value_of_asset_passed = as.numeric(value_of_asset_passed),
    # Create log-transformed variable
    log_value_of_asset_passed = log(value_of_asset_passed + 1)
  )

# Check how many values are now non-NA
summary(data_AIP$value_of_asset_passed)

# Preview results
head(data_AIP %>% select(value_of_asset_passed, log_value_of_asset_passed), 10)


#HEALTH AND QUALITY OF LIFE

## PHYSICAL HEALTH


library(dplyr)

data_AIP <- data_AIP %>%
  mutate(
    cardiovascular_disease_code = ifelse(!is.na(cardiovascular_disease) & cardiovascular_disease == "Cardiovascular disease (e.g. heart disease, stroke)", 1, 0),
    arthritis_code = ifelse(!is.na(arthritis) & arthritis == "Arthritis", 1, 0),
    chronic_obstructive_code = ifelse(!is.na(chronic_obstructive) & chronic_obstructive != "", 1, 0),
    mobility_issues_code = ifelse(!is.na(mobility_issues) & mobility_issues == "Mobility issues (use of aid cane, wheelchair, walker, etc.)", 1, 0),
    diabetes_code = ifelse(!is.na(diabetes) & diabetes == "Diabetes", 1, 0),
    cancer_code = ifelse(!is.na(Cancer) & Cancer == "Cancer", 1, 0),
    hypertension_code = ifelse(!is.na(hypertension) & hypertension == "Hypertension (high blood pressure)", 1, 0),
    neurological_disorders_code = ifelse(!is.na(neurological_disorders) & neurological_disorders != "", 1, 0),
    chronic_pain_code = ifelse(!is.na(chronic_pain_conditions) & chronic_pain_conditions == "Chronic pain conditions", 1, 0),
    osteoporosis_code = ifelse(!is.na(Osteoporosis) & Osteoporosis == "Osteoporosis", 1, 0)
  )

# View the first 10 rows
head(data_AIP %>%
       select(cardiovascular_disease_code, arthritis_code, chronic_obstructive_code, mobility_issues_code,
              diabetes_code, cancer_code, hypertension_code, neurological_disorders_code,
              chronic_pain_code, osteoporosis_code), 10)

#MENTAL HEALTH
library(dplyr)

data_AIP <- data_AIP %>%
  mutate(
    anxiety_code = ifelse(grepl("Anxiety", Anxiety), 1, 0),
    stress_code = ifelse(grepl("Stress", stress), 1, 0),
    depression_code = ifelse(grepl("Depression", depression), 1, 0),
    ptsd_code = ifelse(grepl("Post traumatic stress disorder", post_traumatic_stress_disorder), 1, 0),
    cognitive_impairment_code = ifelse(grepl("Cognitive impairment", cognitive_impairment), 1, 0),
    noreply_mental_health_code = ifelse(trimws(noreply_mental_health) == "*No Response*", 1, 0),
    other_mental_health_issues_code = ifelse(!is.na(other_mental_health_issues) & trimws(other_mental_health_issues) != "", 1, 0)
  )

# Show first 10 rows of the new binary variables
head(data_AIP %>%
       select(anxiety_code, stress_code, depression_code, ptsd_code,
              cognitive_impairment_code, noreply_mental_health_code,
              other_mental_health_issues_code), 10)


#SOCIAL CONNECTION TO NEIGHBORHOOD
library(dplyr)

# Recode into numeric codes
data_AIP$social_connectivity_code <- recode(data_AIP$social_connectivity_tocommunity,
                                            "Not connected" = 1,
                                            "A little connected" = 2,
                                            "Somewhat connected" = 3,
                                            "Moderately connected" = 4,
                                            "Very Connected" = 5)

# Convert to factor with labels
data_AIP$social_connectivity_factor <- factor(data_AIP$social_connectivity_code,
                                              levels = 1:5,
                                              labels = c("Not connected",
                                                         "A little connected",
                                                         "Somewhat connected",
                                                         "Moderately connected",
                                                         "Very Connected"))

# View the first 10 rows
head(data_AIP %>%
       select(social_connectivity_tocommunity, social_connectivity_code, social_connectivity_factor), 10)

###VARIABLE FOR EACH

data_AIP <- data_AIP %>%
  mutate(
    Not_connected = ifelse(social_connectivity_tocommunity == "Not connected", 1, 0),
    A_little_connected = ifelse(social_connectivity_tocommunity == "A little connected", 1, 0),
    Somewhat_connected = ifelse(social_connectivity_tocommunity == "Somewhat connected", 1, 0),
    Moderately_connected = ifelse(social_connectivity_tocommunity == "Moderately connected", 1, 0),
    Very_Connected = ifelse(social_connectivity_tocommunity == "Very Connected", 1, 0)
  )


table(data_AIP$A_little_connected)

# View first 10 rows to confirm
head(data_AIP %>% select(social_connectivity_tocommunity, Not_connected, A_little_connected, Somewhat_connected, Moderately_connected, Very_Connected), 10)



#EXPERIENCE FALL/FEAR OF FALL
data_AIP <- data_AIP %>%
  mutate(
    experience_fall_binary = ifelse(experience_fall == "Yes", 1, 0)
  )

# View first 10 rows to confirm
head(data_AIP %>% select(experience_fall, experience_fall_binary), 10)
table(data_AIP$experience_fall_binary)

##MODIFICATIONS HAVE HELPED REDUCE  FALLS

data_AIP <- data_AIP %>%
  mutate(
    mod_reduce_fear_yes = ifelse(modification_to_reduce_fallingfear == "Yes", 1, 0),
    mod_reduce_fear_no_response = ifelse(modification_to_reduce_fallingfear == "*No Response*", 1, 0),
    mod_reduce_fear_sometimes = ifelse(modification_to_reduce_fallingfear == "Sometimes", 1, 0)
  )

# Show first 10 rows of new columns
head(data_AIP %>% select(modification_to_reduce_fallingfear, mod_reduce_fear_yes, mod_reduce_fear_no_response, mod_reduce_fear_sometimes), 10)

#CHANGES IN HEALTHCARE COST
data_AIP <- data_AIP %>%
  mutate(
    healthcare_cost_remained_same = ifelse(change_in.healthcare_cost == "No, my healthcare costs or expenses have remained the same", 1, 0),
    healthcare_cost_increased_slightly = ifelse(change_in.healthcare_cost == "Yes, my healthcare costs or expenses have increased slightly", 1, 0),
    healthcare_cost_increased_a_lot = ifelse(change_in.healthcare_cost == "Yes, my healthcare costs or expenses have increased a lot", 1, 0),
    healthcare_cost_no_opinion = ifelse(change_in.healthcare_cost == "No opinion", 1, 0),
    healthcare_cost_decreased = ifelse(change_in.healthcare_cost == "No, my healthcare costs or expenses have decreased", 1, 0)
  )

# Show first 10 rows of these new columns
head(data_AIP %>% 
       select(change_in.healthcare_cost, healthcare_cost_remained_same, healthcare_cost_increased_slightly, healthcare_cost_increased_a_lot, healthcare_cost_no_opinion, healthcare_cost_decreased), 10)


#HEALTHCARE COST STRESS
data_AIP <- data_AIP %>%
  mutate(
    shealthcare_cost_stress_Never_or_Almost_Never = ifelse(shealthcare_cost_stress == "Never or Almost Never", 1, 0),
    shealthcare_cost_stress_Rarely = ifelse(shealthcare_cost_stress == "Rarely", 1, 0),
    shealthcare_cost_stress_Sometimes = ifelse(shealthcare_cost_stress == "Sometimes", 1, 0),
    shealthcare_cost_stress_Often = ifelse(shealthcare_cost_stress == "Often", 1, 0),
    shealthcare_cost_stress_Always_or_Almost_Always = ifelse(shealthcare_cost_stress == "Always or Almost Always", 1, 0)
  )

# Check first 10 rows of these new dummy columns:
head(data_AIP %>% select(starts_with("shealthcare_cost_stress_")), 10)


#OVERAL QUALITY OF LIFE
data_AIP <- data_AIP %>%
  mutate(
    overall_life_quality_Poor = ifelse(overall_life_quality == "Poor", 1, 0),
    overall_life_quality_Fair = ifelse(overall_life_quality == "Fair", 1, 0),
    overall_life_quality_Good = ifelse(overall_life_quality == "Good", 1, 0),
    overall_life_quality_Very_good = ifelse(overall_life_quality == "Very good", 1, 0),
    overall_life_quality_Excellent = ifelse(overall_life_quality == "Excellent", 1, 0)
  )

# Display the first 10 rows of the new columns
head(data_AIP %>% select(starts_with("overall_life_quality_")), 10)



#HEALTH QUESTIONNAIRE
library(dplyr)
library(kableExtra)
library(vtable)


library(dplyr)
library(stargazer)

# 1. Create one-hot encoded health variables
data_AIP <- data_AIP %>%
  mutate(
    mobility_none = ifelse(mobility == "I have no problems walking", 1, 0),
    mobility_slight = ifelse(mobility == "I have slight problems walking", 1, 0),
    mobility_moderate = ifelse(mobility == "I have moderate problems walking", 1, 0),
    mobility_severe = ifelse(mobility == "I have severe problems walking", 1, 0),
    mobility_unable = ifelse(mobility == "I am unable to walk", 1, 0),
    
    selfcare_none = ifelse(self_care == "I have no problems washing or dressing myself", 1, 0),
    selfcare_slight = ifelse(self_care == "I have slight problems washing or dressing myself", 1, 0),
    selfcare_moderate = ifelse(self_care == "I have moderate problems washing or dressing myself", 1, 0),
    selfcare_severe = ifelse(self_care == "I have severe problems washing or dressing myself", 1, 0),
    selfcare_unable = ifelse(self_care == "I am unable to wash or dress myself", 1, 0),
    
    usualact_none = ifelse(usual_activities == "I have no problems doing my usual activities", 1, 0),
    usualact_slight = ifelse(usual_activities == "I have slight problems doing my usual activities", 1, 0),
    usualact_moderate = ifelse(usual_activities == "I have moderate problems doing my usual activities", 1, 0),
    usualact_severe = ifelse(usual_activities == "I have severe problems doing my usual activities", 1, 0),
    usualact_unable = ifelse(usual_activities == "I am unable to do my usual activities", 1, 0),
    
    pain_none = ifelse(pain_discomfort == "I have no pain or discomfort", 1, 0),
    pain_slight = ifelse(pain_discomfort == "I have slight pain or discomfort", 1, 0),
    pain_moderate = ifelse(pain_discomfort == "I have moderate pain or discomfort", 1, 0),
    pain_severe = ifelse(pain_discomfort == "I have severe pain or discomfort", 1, 0),
    pain_extreme = ifelse(pain_discomfort == "I have extreme pain or discomfort", 1, 0),
    
    anxiety_none = ifelse(anxiety_depression == "I am not anxious or depressed", 1, 0),
    anxiety_slight = ifelse(anxiety_depression == "I am slightly anxious or depressed", 1, 0),
    anxiety_moderate = ifelse(anxiety_depression == "I am moderately anxious or depressed", 1, 0),
    anxiety_severe = ifelse(anxiety_depression == "I am severely anxious or depressed", 1, 0),
    anxiety_extreme = ifelse(anxiety_depression == "I am extremely anxious or depressed", 1, 0)
  )

# 2. Numeric-only health quality score (non-numeric -> 0)
data_AIP <- data_AIP %>%
  mutate(
    health_quality_score_numeric_only = suppressWarnings(as.numeric(as.character(health_quality_score))),
    health_quality_score_numeric_only = ifelse(is.na(health_quality_score_numeric_only), 0, health_quality_score_numeric_only)
  )

# 3. Fit the linear model
model <- lm(health_quality_score_numeric_only ~
              mobility_slight + mobility_moderate + mobility_severe + mobility_unable +
              selfcare_slight + selfcare_moderate + selfcare_severe + selfcare_unable +
              usualact_slight + usualact_moderate + usualact_severe + usualact_unable +
              pain_slight + pain_moderate + pain_severe + pain_extreme +
              anxiety_slight + anxiety_moderate + anxiety_severe + anxiety_extreme,
            data = data_AIP)

# 4. Output regression results with stargazer
stargazer(model, type = "text", title = "Regression Results", digits = 3)




library(dplyr)
library(stargazer)



# 2. Convert health_quality_score to numeric, non-numeric -> 0, then scale by 100
data_AIP <- data_AIP %>%
  mutate(
    health_quality_score_numeric_only = suppressWarnings(as.numeric(as.character(health_quality_score))),
    health_quality_score_numeric_only = ifelse(is.na(health_quality_score_numeric_only), 0, health_quality_score_numeric_only),
    health_quality_score_scaled = health_quality_score_numeric_only / 100
  )

# 3. Run regression with scaled dependent variable
model_scaled <- lm(health_quality_score_scaled ~
                     mobility_slight + mobility_moderate + mobility_severe + mobility_unable +
                     selfcare_slight + selfcare_moderate + selfcare_severe + selfcare_unable +
                     usualact_slight + usualact_moderate + usualact_severe + usualact_unable +
                     pain_slight + pain_moderate + pain_severe + pain_extreme +
                     anxiety_slight + anxiety_moderate + anxiety_severe + anxiety_extreme,
                   data = data_AIP)
summary(data_AIP$health_quality_score_scaled)

# 4. Output results with stargazer
stargazer(model_scaled, type = "text", title = "Regression Results (Scaled DV)", digits = 3)









#SUMMARY STATISTICS

library(dplyr)
library(vtable)
library(kableExtra)
library(openxlsx)


# Generate log-transformed income
#data_AIP <- data_AIP %>%
  #mutate(log_income = if_else(median_income > 0, log(median_income), NA_real_))

# Adding ACS VARIABLES 
data_AIP <- data_AIP %>%
  mutate(
    pct_white = 100 * white_aloneE / total_popE,
    pct_black = 100 * black_aloneE / total_popE,
    pct_native = 100 * american_indian_aloneE / total_popE,
    pct_asian = 100 * asian_aloneE / total_popE,
    pct_hawaiian = 100 * native_hawaiian_aloneE / total_popE,
    pct_other = 100 * other_race_aloneE / total_popE,
    pct_two_or_more = 100 * two_or_more_racesE / total_popE,
    pct_hispanic = 100 * hispanic_latinoE / total_popE,
    
    # Log of median income (add small constant to avoid log(0))
    log_median_income = log(median_incomeE + 1)
  )


# Load necessary libraries
# Load necessary libraries
# Load necessary libraries
library(dplyr)
library(kableExtra)
library(vtable)

# Define your Demographic Variable list
demographic_vars <- c(
  "White", "Black_African_American", "Asian", "Hispanic",
  "Native_American", "Alaska_Native", "Native_Hawaiian_Pacific_Islander",
  "Mixed_race_Multiracial", "Other", "Black_binary",
  "Gender_code", "Male", "Female", "Other", "Female_binary",
  "marital_status_code", "Married_binary", "Married", "Civil_union",
  "Separated_Divorced", "Single", "Widowed_widower",
  "veteran_status_binary",
  "living_arrangement_code",
  "Only_adult", "Live_with_spouse_partner", "Live_with_extended_family",
  "employment_status_code", "Self_employed",
  "Full_time_employment", "Part_time_employment", "Unable_to_work",
  "Unemployed", "Retired",
  "home_ownership_binary", "home_ownership_NA_yes",
  "planto_age_in_place_yes", "planto_age_in_place_yes_unsure"
)

# Subset your data
demographic_summary <- data_AIP %>%
  select(all_of(demographic_vars))

# Compute summary statistics
demographic_stats <- st(demographic_summary, add.median = TRUE, digits = 4, out = "return")

# Display nicely
demographic_table <- kbl(demographic_stats, caption = "Summary Statistics: Demographic Variables") %>%
  kable_styling(bootstrap_options = c("striped", "hover"), full_width = FALSE)

# Export as HTML
demographic_table %>% save_kable("Demographic_Summary.html")

# Optional: Export as Excel
# write.xlsx(as.data.frame(demographic_stats), file = "Demographic_Summary.xlsx", rowNames = TRUE)





## Load necessary libraries
library(dplyr)
library(kableExtra)
library(vtable)
library(openxlsx)  # optional for Excel export

# --------------------------
# 1) Reasons for Aging in Place (RAIP)
# --------------------------
RAIP_vars <- c(
  "RAIP_familiarity_environment_code",
  "RAIP_Indpendence_autonomy_code",
  "RAIP_emotional_attachment_code",
  "RAIP_family_friends_code",
  "RAIP_resource_support_systems_code",
  "RAIP_cost_effectiveness_code",
  "RAIP_healthcare_services_code",
  "RAIP_avoid_stress_relocation_code",
  "RAIP_preservestability_continuity_code",
  "RAIP_passonhome_code"
)

RAIP_summary <- data_AIP %>% select(all_of(RAIP_vars))
RAIP_stats <- st(RAIP_summary, add.median = TRUE, digits = 4, out = "return")
RAIP_table <- kbl(RAIP_stats, caption = "Summary Statistics: RAIP") %>%
  kable_styling(bootstrap_options = c("striped", "hover"), full_width = FALSE)
RAIP_table %>% save_kable("RAIP_Summary.html")
# write.xlsx(as.data.frame(RAIP_stats), file = "RAIP_Summary.xlsx", rowNames = TRUE)

# --------------------------
# 2) Benefits of Aging in Place (BAIP)
# --------------------------
BAIP_vars <- c(
  "BAIP_environment_familiarity_code",
  "BAIP_independent_living_code",
  "BAIP_emotional_wellbeing_code",
  "BAIP_community_connection_code",
  "BAIP_assistedliving_facility_code",
  "BAIP_sense_continuity_code",
  "BAIP_hassle_moving_code",
  "BAIP_safety_code",
  "BAIP_none_code",
  "BAIP_other_code",
  "BAIP_total_score",
  "BAIP_score_proportion",
  "BAIP_score_percent",
  "BAIP_score_label"
)

BAIP_summary <- data_AIP %>% select(all_of(BAIP_vars))
BAIP_stats <- st(BAIP_summary, add.median = TRUE, digits = 4, out = "return")
BAIP_table <- kbl(BAIP_stats, caption = "Summary Statistics: BAIP") %>%
  kable_styling(bootstrap_options = c("striped", "hover"), full_width = FALSE)
BAIP_table %>% save_kable("BAIP_Summary.html")
# write.xlsx(as.data.frame(BAIP_stats), file = "BAIP_Summary.xlsx", rowNames = TRUE)

# --------------------------
# 3) Limitations of Aging in Place (LAIP)
# --------------------------
LAIP_vars <- c(
  "LAIP_lack_safety_code",
  "LAIP_goods_and_services_code",
  "LAIP_availability_goods_service_code",
  "LAIP_stress_oncaregiver_code",
  "LAIP_farfrom_relatives_code",
  "LAIP_cost_of_repairs_code",
  "LAIP_home_disrepair_code",
  "LAIP_none_code",
  "LAIP_other_code",
  "LAIP_total_score",
  "LAIP_score_proportion",
  "LAIP_score_percent",
  "LAIP_score_label"
)

LAIP_summary <- data_AIP %>% select(all_of(LAIP_vars))
LAIP_stats <- st(LAIP_summary, add.median = TRUE, digits = 4, out = "return")
LAIP_table <- kbl(LAIP_stats, caption = "Summary Statistics: LAIP") %>%
  kable_styling(bootstrap_options = c("striped", "hover"), full_width = FALSE)
LAIP_table %>% save_kable("LAIP_Summary.html")
# write.xlsx(as.data.frame(LAIP_stats), file = "LAIP_Summary.xlsx", rowNames = TRUE)

# --------------------------
## Load libraries
library(dplyr)
library(kableExtra)
library(vtable)
library(openxlsx)  # optional for Excel export

# Home Modification variables
HomeMod_vars <- c(
  "year_renovated_code",
  "year_renovated_this_year",
  "year_renovated_1_year",
  "year_renovated_2_years",
  "year_renovated_3_years",
  "year_renovated_4plus_years"
)

# Subset data
HomeMod_summary <- data_AIP %>% select(all_of(HomeMod_vars))

# Compute summary statistics
HomeMod_stats <- st(HomeMod_summary, add.median = TRUE, digits = 4, out = "return")

# Create clean table
HomeMod_table <- kbl(HomeMod_stats, caption = "Summary Statistics: Home Modification") %>%
  kable_styling(bootstrap_options = c("striped", "hover"), full_width = FALSE)

# Export as HTML
HomeMod_table %>% save_kable("HomeMod_Summary.html")

# Optional: export as Excel
# write.xlsx(as.data.frame(HomeMod_stats), file = "HomeMod_Summary.xlsx", rowNames = TRUE)

# --------------------------
# 5) Passing Wealth
# --------------------------
PassWealth_vars <- c(
  "anticipate_passwealth_code",
  "anticipate_passwealth_factor",
  "anticipate_passwealth_yes_code",
  "anticipate_passwealth_yes_unsure",
  "financial_assets_passed_code",
  "home_passed_code",
  "business_passed_code",
  "land_passed_code",
  "personal_property_passed_code",
  "not_sure_passed_code",
  "other_passed_code",
  "imp_not_important",
  "imp_somewhat_important",
  "imp_very_important",
  "imp_not_applicable",
  "importance_passwealth_binary",
  "will_arrangement_code",
  "trust_arrangement_code",
  "beneficiary_deed_code",
  "beneficiary_financial_account_code",
  "income_midpoint",
  "value_of_asset_passed",
  "log_value_of_asset_passed"
)

PassWealth_summary <- data_AIP %>% select(all_of(PassWealth_vars))
PassWealth_stats <- st(PassWealth_summary, add.median = TRUE, digits = 4, out = "return")
PassWealth_table <- kbl(PassWealth_stats, caption = "Summary Statistics: Passing Wealth") %>%
  kable_styling(bootstrap_options = c("striped", "hover"), full_width = FALSE)
PassWealth_table %>% save_kable("PassWealth_Summary.html")
# write.xlsx(as.data.frame(PassWealth_stats), file = "PassWealth_Summary.xlsx", rowNames = TRUE)

# --------------------------
# 6) Physical & Mental Health
# --------------------------
Health_vars <- c(
  "cardiovascular_disease_code", "arthritis_code", "chronic_obstructive_code",
  "mobility_issues_code", "diabetes_code", "cancer_code", "hypertension_code",
  "neurological_disorders_code", "chronic_pain_code", "osteoporosis_code",
  "anxiety_code", "stress_code", "depression_code", "ptsd_code",
  "cognitive_impairment_code", "noreply_mental_health_code",
  "other_mental_health_issues_code"
)

Health_summary <- data_AIP %>% select(all_of(Health_vars))
Health_stats <- st(Health_summary, add.median = TRUE, digits = 4, out = "return")
Health_table <- kbl(Health_stats, caption = "Summary Statistics: Health") %>%
  kable_styling(bootstrap_options = c("striped", "hover"), full_width = FALSE)
Health_table %>% save_kable("Health_Summary.html")
# write.xlsx(as.data.frame(Health_stats), file = "Health_Summary.xlsx", rowNames = TRUE)

# --------------------------
# 7) Social Connectivity
# --------------------------
Social_vars <- c(
  "social_connectivity_code", "social_connectivity_factor",
  "Not_connected", "A_little_connected", "Somewhat_connected",
  "Moderately_connected", "Very_Connected"
)

Social_summary <- data_AIP %>% select(all_of(Social_vars))
Social_stats <- st(Social_summary, add.median = TRUE, digits = 4, out = "return")
Social_table <- kbl(Social_stats, caption = "Summary Statistics: Social Connectivity") %>%
  kable_styling(bootstrap_options = c("striped", "hover"), full_width = FALSE)
Social_table %>% save_kable("Social_Summary.html")
# write.xlsx(as.data.frame(Social_stats), file = "Social_Summary.xlsx", rowNames = TRUE)

# --------------------------
# 8) Falls
# --------------------------
Falls_vars <- c(
  "experience_fall_binary",
  "mod_reduce_fear_yes", "mod_reduce_fear_no_response",
  "mod_reduce_fear_sometimes"
)

Falls_summary <- data_AIP %>% select(all_of(Falls_vars))
Falls_stats <- st(Falls_summary, add.median = TRUE, digits = 4, out = "return")
Falls_table <- kbl(Falls_stats, caption = "Summary Statistics: Falls") %>%
  kable_styling(bootstrap_options = c("striped", "hover"), full_width = FALSE)
Falls_table %>% save_kable("Falls_Summary.html")
# write.xlsx(as.data.frame(Falls_stats), file = "Falls_Summary.xlsx", rowNames = TRUE)

# --------------------------
# 9) Healthcare Costs
# --------------------------
HealthCost_vars <- c(
  "healthcare_cost_remained_same", "healthcare_cost_increased_slightly",
  "healthcare_cost_increased_a_lot", "healthcare_cost_no_opinion",
  "healthcare_cost_decreased",
  "shealthcare_cost_stress_Never_or_Almost_Never",
  "shealthcare_cost_stress_Rarely", "shealthcare_cost_stress_Sometimes",
  "shealthcare_cost_stress_Often", "shealthcare_cost_stress_Always_or_Almost_Always"
)

HealthCost_summary <- data_AIP %>% select(all_of(HealthCost_vars))
HealthCost_stats <- st(HealthCost_summary, add.median = TRUE, digits = 4, out = "return")
HealthCost_table <- kbl(HealthCost_stats, caption = "Summary Statistics: Healthcare Costs") %>%
  kable_styling(bootstrap_options = c("striped", "hover"), full_width = FALSE)
HealthCost_table %>% save_kable("HealthCost_Summary.html")
# write.xlsx(as.data.frame(HealthCost_stats), file = "HealthCost_Summary.xlsx", rowNames = TRUE)

# --------------------------
# 10) Overall Quality of Life
# --------------------------
QoL_vars <- c(
  "overall_life_quality_Poor", "overall_life_quality_Fair",
  "overall_life_quality_Good", "overall_life_quality_Very_good",
  "overall_life_quality_Excellent"
)

QoL_summary <- data_AIP %>% select(all_of(QoL_vars))
QoL_stats <- st(QoL_summary, add.median = TRUE, digits = 4, out = "return")
QoL_table <- kbl(QoL_stats, caption = "Summary Statistics: Overall Quality of Life") %>%
  kable_styling(bootstrap_options = c("striped", "hover"), full_width = FALSE)
QoL_table %>% save_kable("QoL_Summary.html")
# write.xlsx(as.data.frame(QoL_stats), file = "QoL_Summary.xlsx", rowNames = TRUE)







#REGRESSION MODELS-PASS WEALTH


#DIAGNOSTIC TESTS
library(ggplot2)
library(dplyr)
library(patchwork)  # for side-by-side plots
##1.Plan to Age in Place
# Whole sample distribution
p1 <- ggplot(data_AIP, aes(x = planto_age_in_place_yes)) +
  geom_bar(fill = "dodgerblue") +
  labs(title = "Plan to Age in Place: Whole Sample",
       x = "Plan to Age in Place (0 = No, 1 = Yes)",
       y = "Count") +
  theme_minimal()

# Distribution by race (Black vs Non-Black)
p2 <- ggplot(data_AIP, aes(x = planto_age_in_place_yes, fill = factor(Black_binary))) +
  geom_bar(position = "dodge") +
  scale_fill_manual(values = c("grey", "black"), labels = c("Non-Black", "Black")) +
  labs(title = "Plan to Age in Place by Race:Black Vs Non-Black",
       x = "Plan to Age in Place (0 = No, 1 = Yes)",
       y = "Count",
       fill = "Race") +
  theme_minimal()

# Combine side by side
p1 + p2
# Export side-by-side plot as PNG
ggsave("Plan_to_Age_in_Place_Distribution.png", plot = p1 + p2, 
       width = 12, height = 6, dpi = 300)


##2 -Plan to Pass on Wealth
# Whole sample distribution
p1_pw <- ggplot(data_AIP, aes(x = anticipate_passwealth_yes_code)) +
  geom_bar(fill = "dodgerblue") +
  labs(title = "Plan to Pass on Wealth: Whole Sample",
       x = "Plan to Pass on Wealth (0 = No, 1 = Yes)",
       y = "Count") +
  theme_minimal()

# Distribution by race (Black vs Non-Black)
p2_pw <- ggplot(data_AIP, aes(x = anticipate_passwealth_yes_code, fill = factor(Black_binary))) +
  geom_bar(position = "dodge") +
  scale_fill_manual(values = c("grey", "black"), labels = c("Non-Black", "Black")) +
  labs(title = "Plan to Pass on Wealth by Race: Black Vs Non-Black",
       x = "Plan to Pass on Wealth (0 = No, 1 = Yes)",
       y = "Count",
       fill = "Race") +
  theme_minimal()

# Combine side by side
p1_pw + p2_pw

# Export side-by-side plot as PNG
ggsave("Plan_to_Pass_on_Wealth_Distribution.png", plot = p1_pw + p2_pw, 
       width = 12, height = 6, dpi = 300)





##3-plan to age in place and pass wealth too


library(ggplot2)
library(dplyr)
library(patchwork)

# Filter only those who plan to age in place
age_in_place <- data_AIP %>%
  filter(planto_age_in_place_yes == 1) %>%
  mutate(pass_wealth_group = ifelse(anticipate_passwealth_yes_code == 1, 
                                    "Pass Wealth", "Do Not Pass Wealth"))

# Whole sample distribution
p1_both <- ggplot(age_in_place, aes(x = pass_wealth_group, fill = pass_wealth_group)) +
  geom_bar() +
  scale_fill_manual(values = c("dodgerblue", "orange")) +
  labs(title = "Plan to Age in Place: Pass Wealth vs Not Pass Wealth",
       x = "",
       y = "Count",
       fill = "") +
  theme_minimal()

# By race (Black vs Non-Black)
p2_both <- ggplot(age_in_place, aes(x = pass_wealth_group, fill = factor(Black_binary))) +
  geom_bar(position = "dodge") +
  scale_fill_manual(values = c("grey", "black"), labels = c("Non-Black", "Black")) +
  labs(title = "Plan to Age in Place: Pass Wealth vs Not by Race:Black vs Non-Black",
       x = "",
       y = "Count",
       fill = "Race") +
  theme_minimal()

# Side-by-side
p1_both + p2_both

# Optional export
ggsave("Age_in_Place_vs_Pass_Wealth12.png", plot = p1_both + p2_both,
       width = 12, height = 6, dpi = 300)




#4-FEAR OF FALLING

library(ggplot2)
library(dplyr)
library(patchwork)

# Whole sample
p1_fall <- ggplot(data_AIP, aes(x = factor(experience_fall_binary, labels = c("No", "Yes")),
                                fill = factor(experience_fall_binary, labels = c("No", "Yes")))) +
  geom_bar() +
  scale_fill_manual(values = c("No" = "grey", "Yes" = "dodgerblue")) +
  labs(title = "Fear of Falling: Whole Sample",
       x = "Fear of Falling",
       y = "Count",
       fill = "Fear") +
  theme_minimal()


# By race (Black vs Non-Black)
p2_fall <- ggplot(data_AIP, aes(x = factor(experience_fall_binary, labels = c("No", "Yes")), fill = factor(Black_binary))) +
  geom_bar(position = "dodge") +
  scale_fill_manual(values = c("grey", "black"), labels = c("Non-Black", "Black")) +
  labs(title = "Fear of Falling by Race: Black vs Non-Black",
       x = "Fear of Falling",
       y = "Count",
       fill = "Race") +
  theme_minimal()

# Side-by-side
p1_fall + p2_fall

# Optional export
ggsave("Fear_of_Falling_Distribution.png", plot = p1_fall + p2_fall,
       width = 12, height = 6, dpi = 300)


#5-PHYSICAL HEALTH
library(ggplot2)
library(dplyr)
library(patchwork)

# Physical health condition variables
physical_vars <- c(
  "cardiovascular_disease_code", "arthritis_code", "chronic_obstructive_code",
  "mobility_issues_code", "diabetes_code", "cancer_code", "hypertension_code",
  "neurological_disorders_code", "chronic_pain_code", "osteoporosis_code"
)

# Real labels for the plots
physical_labels <- c(
  "Cardiovascular Disease", "Arthritis", "Chronic Obstructive Pulmonary Disease",
  "Mobility Issues", "Diabetes", "Cancer", "Hypertension",
  "Neurological Disorders", "Chronic Pain", "Osteoporosis"
)
names(physical_labels) <- physical_vars

# ---------------------------
# 1) Whole sample plots
# ---------------------------
whole_plots <- lapply(physical_vars, function(var) {
  ggplot(data_AIP, aes(x = factor(.data[[var]], labels = c("No", "Yes")),
                       fill = factor(.data[[var]], labels = c("No", "Yes")))) +
    geom_bar() +
    scale_fill_manual(values = c("No" = "grey", "Yes" = "dodgerblue")) +
    labs(title = physical_labels[var], x = "Condition", y = "Count", fill = "Has Condition") +
    theme_minimal() +
    theme(plot.title = element_text(size = 10))
})

whole_patch <- wrap_plots(whole_plots, ncol = 2)

# ---------------------------
# 2) By race plots (Black vs Non-Black)
# ---------------------------
race_plots <- lapply(physical_vars, function(var) {
  ggplot(data_AIP, aes(x = factor(.data[[var]], labels = c("No", "Yes")),
                       fill = factor(Black_binary))) +
    geom_bar(position = "dodge") +
    scale_fill_manual(values = c("grey", "black"), labels = c("Non-Black", "Black")) +
    labs(title = physical_labels[var], x = "Condition", y = "Count", fill = "Race") +
    theme_minimal() +
    theme(plot.title = element_text(size = 10))
})

race_patch <- wrap_plots(race_plots, ncol = 2)

# ---------------------------
# 3) Display side by side
# ---------------------------
whole_patch  # Whole sample panel
race_patch   # By race panel

# Export Whole Sample Physical Health Panel
ggsave("Physical_Health_Whole_Sample.png", plot = whole_patch,
       width = 12, height = 10, dpi = 300)

# Export By Race Physical Health Panel
ggsave("Physical_Health_By_Race.png", plot = race_patch,
       width = 12, height = 10, dpi = 300)



#6-MENTAL HEALTH 

# List of mental health variables with real names for titles
mental_vars <- list(
  anxiety = "Anxiety",
  stress = "Stress",
  depression = "Depression",
  ptsd = "Post-Traumatic Stress Disorder",
  cognitive_impairment = "Cognitive Impairment",
  other_mental_health_issues = "Other Mental Health Issues"
)

# Split variables into two groups
mental_group1 <- names(mental_vars)[1:3]  # Anxiety, Stress, Depression
mental_group2 <- names(mental_vars)[4:6]  # PTSD, Cognitive Impairment, Other

create_mental_plots <- function(var_group) {
  lapply(var_group, function(var) {
    
    # Whole sample
    p1 <- ggplot(data_AIP, aes(x = .data[[paste0(var, "_code")]], 
                               fill = factor(.data[[paste0(var, "_code")]], labels = c("No", "Yes")))) +
      geom_bar() +
      scale_fill_manual(values = c("No" = "grey", "Yes" = "dodgerblue")) +
      labs(title = paste0(mental_vars[[var]], ": Whole Sample"),
           x = "0 = No, 1 = Yes",
           y = "Count",
           fill = "Has Condition") +
      theme_minimal() +
      theme(plot.title = element_text(size = 10))
    
    # By race
    p2 <- ggplot(data_AIP, aes(x = .data[[paste0(var, "_code")]], fill = factor(Black_binary))) +
      geom_bar(position = "dodge") +
      scale_fill_manual(values = c("grey", "black"), labels = c("Non-Black", "Black")) +
      labs(title = paste0(mental_vars[[var]], " by Race"),
           x = "0 = No, 1 = Yes",
           y = "Count",
           fill = "Race") +
      theme_minimal() +
      theme(plot.title = element_text(size = 10))
    
    p1 + p2
  })
}

# Create two patches
mental_plots1 <- create_mental_plots(mental_group1)
mental_patch1 <- wrap_plots(mental_plots1, ncol = 1)

mental_plots2 <- create_mental_plots(mental_group2)
mental_patch2 <- wrap_plots(mental_plots2, ncol = 1)

# Display patches separately
mental_patch1
mental_patch2

# Export each patch as PNG
ggsave("Mental_Health_Distributions_1.png", plot = mental_patch1, width = 12, height = 12, dpi = 300)
ggsave("Mental_Health_Distributions_2.png", plot = mental_patch2, width = 12, height = 12, dpi = 300)



# 7 HEALTHCARE COSTS


# Real column names with readable titles
healthcost_vars <- list(
  healthcare_cost_remained_same = "Costs Remained Same",
  healthcare_cost_increased_slightly = "Costs Increased Slightly",
  healthcare_cost_increased_a_lot = "Costs Increased A Lot",
  healthcare_cost_decreased = "Costs Decreased"
)

# Create plots
healthcost_plots <- lapply(names(healthcost_vars), function(var) {
  
  # Whole sample with Yes = dodgerblue, No = grey
  p1 <- ggplot(data_AIP, aes(x = .data[[var]], fill = factor(.data[[var]], labels = c("No", "Yes")))) +
    geom_bar() +
    scale_fill_manual(values = c("No" = "grey", "Yes" = "dodgerblue")) +
    labs(title = paste0(healthcost_vars[[var]], ": Whole Sample"),
         x = "0 = No, 1 = Yes",
         y = "Count",
         fill = "Response") +
    theme_minimal() +
    theme(plot.title = element_text(size = 10))
  
  # By race (Black vs Non-Black)
  p2 <- ggplot(data_AIP, aes(x = .data[[var]], fill = factor(Black_binary))) +
    geom_bar(position = "dodge") +
    scale_fill_manual(values = c("grey", "black"), labels = c("Non-Black", "Black")) +
    labs(title = paste0(healthcost_vars[[var]], " by Race"),
         x = "0 = No, 1 = Yes",
         y = "Count",
         fill = "Race") +
    theme_minimal() +
    theme(plot.title = element_text(size = 10))
  
  p1 + p2
})

# Stack vertically
healthcost_patch <- wrap_plots(healthcost_plots, ncol = 1)

# Display
healthcost_patch

# Export as PNG
ggsave("Healthcare_Costs_Distributions.png", plot = healthcost_patch, width = 12, height = 12, dpi = 300)




#8 REASONS FOR AGING IN PLACE-Distribution


# RAIP variables and their descriptive titles
RAIP_vars <- list(
  RAIP_familiarity_environment_code = "Familiarity with Environment",
  RAIP_Indpendence_autonomy_code = "Independence / Autonomy",
  RAIP_emotional_attachment_code = "Emotional Attachment",
  RAIP_family_friends_code = "Family & Friends Nearby",
  RAIP_resource_support_systems_code = "Resource / Support Systems",
  RAIP_cost_effectiveness_code = "Cost Effectiveness",
  RAIP_healthcare_services_code = "Access to Healthcare Services",
  RAIP_avoid_stress_relocation_code = "Avoid Stress of Relocation",
  RAIP_preservestability_continuity_code = "Preserve Stability / Continuity",
  RAIP_passonhome_code = "Plan to Pass on Home"
)

# Split into two patches (first 5, last 5)
RAIP_vars_patch1 <- RAIP_vars[1:5]
RAIP_vars_patch2 <- RAIP_vars[6:10]

# Function to create plots for a set of RAIP variables
create_RAIP_plots <- function(var_list) {
  lapply(names(var_list), function(var) {
    # Whole sample
    p1 <- ggplot(data_AIP, aes(x = .data[[var]])) +
      geom_bar(aes(fill = factor(.data[[var]], labels = c("No", "Yes")))) +
      scale_fill_manual(values = c("No" = "grey", "Yes" = "dodgerblue")) +
      labs(title = paste0(var_list[[var]], ": Whole Sample"),
           x = "0 = No, 1 = Yes",
           y = "Count",
           fill = "") +
      theme_minimal() +
      theme(plot.title = element_text(size = 10))
    
    # By race
    p2 <- ggplot(data_AIP, aes(x = .data[[var]], fill = factor(Black_binary))) +
      geom_bar(position = "dodge") +
      scale_fill_manual(values = c("grey", "black"), labels = c("Non-Black", "Black")) +
      labs(title = paste0(var_list[[var]], " by Race"),
           x = "0 = No, 1 = Yes",
           y = "Count",
           fill = "Race") +
      theme_minimal() +
      theme(plot.title = element_text(size = 10))
    
    p1 + p2
  })
}

# Create patches
RAIP_plots_patch1 <- wrap_plots(create_RAIP_plots(RAIP_vars_patch1), ncol = 1)
RAIP_plots_patch2 <- wrap_plots(create_RAIP_plots(RAIP_vars_patch2), ncol = 1)

# Display patches
RAIP_plots_patch1
RAIP_plots_patch2

# Export as PNG
ggsave("RAIP_Distributions_Patch1.png", plot = RAIP_plots_patch1, width = 12, height = 18, dpi = 300)
ggsave("RAIP_Distributions_Patch2.png", plot = RAIP_plots_patch2, width = 12, height = 18, dpi = 300)





#9 RENOVATIONS YEAR


library(ggplot2)
library(dplyr)
library(patchwork)

# Home modification variables
HomeMod_vars <- c(
  "year_renovated_this_year",
  "year_renovated_1_year",
  "year_renovated_2_years",
  "year_renovated_3_years",
  "year_renovated_4plus_years"
)

# Titles for the plots
HomeMod_titles <- c(
  "Renovated This Year",
  "Renovated 1 Year Ago",
  "Renovated 2 Years Ago",
  "Renovated 3 Years Ago",
  "Renovated 4+ Years Ago"
)

# Create plots for each modification variable
HomeMod_plots <- lapply(seq_along(HomeMod_vars), function(i) {
  
  var <- HomeMod_vars[i]
  title <- HomeMod_titles[i]
  
  # Whole sample plot
  p1_renov <- ggplot(data_AIP, aes(x = factor(.data[[var]], levels = c(0,1)), 
                                   fill = factor(.data[[var]], levels = c(0,1)))) +
    geom_bar() +
    scale_fill_manual(values = c("0" = "grey", "1" = "dodgerblue"),
                      labels = c("No Renovation", "Renovated")) +
    labs(title = paste0(title, ": Whole Sample"),
         x = "Renovation Status",
         y = "Number of Respondents",
         fill = "") +
    theme_minimal() +
    theme(plot.title = element_text(size = 11, face = "bold"))
  
  # By race plot
  p2_renov <- ggplot(data_AIP, aes(x = factor(.data[[var]], levels = c(0,1)), fill = factor(Black_binary))) +
    geom_bar(position = "dodge") +
    scale_fill_manual(values = c("grey", "black"), labels = c("Non-Black", "Black")) +
    labs(title = paste0(title, " by Race"),
         x = "Renovation Status",
         y = "Number of Respondents",
         fill = "Race") +
    theme_minimal() +
    theme(plot.title = element_text(size = 11, face = "bold"))
  
  p1_renov + p2_renov
})

# Stack in two patches (3 + 2)
HomeMod_patch1 <- wrap_plots(HomeMod_plots[1:3], ncol = 1)
HomeMod_patch2 <- wrap_plots(HomeMod_plots[4:5], ncol = 1)

# Display patches
HomeMod_patch1
HomeMod_patch2

# Export as PNG
ggsave("HomeModification_Distributions_Patch1.png", plot = HomeMod_patch1, width = 12, height = 12, dpi = 300)
ggsave("HomeModification_Distributions_Patch2.png", plot = HomeMod_patch2, width = 12, height = 8, dpi = 300)



#10 Plan to age in place and type of modification

library(ggplot2)
library(dplyr)
library(patchwork)

# Create a combined variable for "any renovation"
data_AIP <- data_AIP %>%
  mutate(any_renovation = if_else(
    year_renovated_this_year == 1 |
      year_renovated_1_year == 1 |
      year_renovated_2_years == 1 |
      year_renovated_3_years == 1 |
      year_renovated_4plus_years == 1, 1, 0
  ))

# Whole sample: Plan to age in place vs any renovation
p1_renov <- ggplot(data_AIP, aes(x = factor(planto_age_in_place_yes),
                                 fill = factor(any_renovation, labels = c("No Renovation", "Renovation")))) +
  geom_bar(position = "dodge") +
  scale_fill_manual(values = c("No Renovation" = "grey", "Renovation" = "dodgerblue")) +
  labs(title = "Plan to Age in Place vs Home Renovation for the last for years or more : Whole Sample",
       x = "Plan to Age in Place (0 = No, 1 = Yes)",
       y = "Count",
       fill = "Renovation Status") +
  theme_minimal()

# By race: Plan to age in place vs any renovation
p2_renov <- ggplot(data_AIP, aes(x = factor(planto_age_in_place_yes),
                                 fill = factor(Black_binary))) +
  geom_bar(position = "dodge") +
  scale_fill_manual(values = c("grey", "black"), labels = c("Non-Black", "Black")) +
  labs(title = "Plan to Age in Place vs Home Renovation by Race:Black vs Non-Black",
       x = "Plan to Age in Place (0 = No, 1 = Yes)",
       y = "Count",
       fill = "Race") +
  theme_minimal()

# Combine side by side
p1_renov + p2_renov

# Export as PNG
ggsave("Plan_to_Age_in_Place_vs_Home_Renovation.png", plot = p1_renov + p2_renov,
       width = 12, height = 6, dpi = 300)






#CORRELATION MATRIX

##CORRELATION MATRIX-Physical and mental health
# ------------------------------
# 1. Load packages
# ------------------------------
# install.packages(c("ggcorrplot", "patchwork"))  # Uncomment if not installed
library(ggcorrplot)
library(patchwork)

# ------------------------------
# 2. Define variables
# ------------------------------
phys_vars <- c(
  "cardiovascular_disease_code", "arthritis_code", "chronic_obstructive_code",
  "mobility_issues_code", "diabetes_code", "cancer_code", "hypertension_code",
  "neurological_disorders_code", "chronic_pain_code", "osteoporosis_code"
)

mental_vars <- c(
  "anxiety_code", "stress_code", "depression_code", "ptsd_code",
  "cognitive_impairment_code"
  # Removed "other_mental_health_issues_code"
)

# Real names for axis labels
phys_labels <- c(
  "Cardiovascular Disease", "Arthritis", "Chronic Obstructive",
  "Mobility Issues", "Diabetes", "Cancer", "Hypertension",
  "Neurological Disorders", "Chronic Pain", "Osteoporosis"
)

mental_labels <- c(
  "Anxiety", "Stress", "Depression", "PTSD", "Cognitive Impairment"
)

# ------------------------------
# 3. Subset and convert to numeric
# ------------------------------
phys_data <- as.data.frame(lapply(data_AIP[, phys_vars], as.numeric))
mental_data <- as.data.frame(lapply(data_AIP[, mental_vars], as.numeric))

# ------------------------------
# 4. Compute correlation matrices
# ------------------------------
phys_corr <- cor(phys_data, use = "pairwise.complete.obs", method = "pearson")
mental_corr <- cor(mental_data, use = "pairwise.complete.obs", method = "pearson")

# ------------------------------
# 5. Assign real variable names
# ------------------------------
rownames(phys_corr) <- colnames(phys_corr) <- phys_labels
rownames(mental_corr) <- colnames(mental_corr) <- mental_labels

# Physical health: use circles (closest to ellipse visualization)
phys_plot <- ggcorrplot(phys_corr,
                        method = "circle",   # "circle" instead of "ellipse"
                        type = "lower",
                        lab = TRUE, lab_size = 3,
                        colors = c("red", "white", "blue"),
                        title = "Physical Health Correlation Matrix ",
                        tl.cex = 10)

# Mental health: use squares
mental_plot <- ggcorrplot(mental_corr,
                          method = "square",
                          type = "lower",
                          lab = TRUE, lab_size = 3,
                          colors = c("red", "white", "blue"),
                          title = "Mental Health Correlation Matrix",
                          tl.cex = 10)

# Combine side by side
phys_plot + mental_plot + plot_layout(ncol = 2)
# Combine side by side and assign to object
combined_plot <- phys_plot + mental_plot + plot_layout(ncol = 2)

# Display the plot
combined_plot

# Save the combined plot as PNG
ggsave("Health_Correlations.png", plot = combined_plot, width = 14, height = 7, dpi = 300)



##CORRELATION MATRIX FOR REASONS FOR AGING IN PLACE
# ------------------------------
# 1. Load required packages
# ------------------------------
# 1. Load required packages
# ------------------------------
library(ggcorrplot)
library(patchwork)

# ------------------------------
# 2. Define RAIP variables (numeric/code versions)
# ------------------------------
raip_vars <- c(
  "RAIP_familiarity_environment_code",
  "RAIP_Indpendence_autonomy_code",
  "RAIP_emotional_attachment_code",
  "RAIP_family_friends_code",
  "RAIP_resource_support_systems_code",
  "RAIP_cost_effectiveness_code",
  "RAIP_healthcare_services_code",
  "RAIP_avoid_stress_relocation_code",
  "RAIP_preservestability_continuity_code",
  "RAIP_passonhome_code"
)

# Readable labels for plotting
raip_labels <- c(
  "Familiarity with Environment",
  "Independence/Autonomy",
  "Emotional Attachment",
  "Family & Friends",
  "Resource Support",
  "Cost Effectiveness",
  "Healthcare Services",
  "Avoid Stress/Relocation",
  "Preserve Stability/Continuity",
  "Pass on Home"
)

# ------------------------------
# 3. Subset and convert to numeric
# ------------------------------
raip_data <- as.data.frame(lapply(data_AIP[, raip_vars], as.numeric))

# ------------------------------
# 4. Compute correlation matrix
# ------------------------------
raip_corr <- cor(raip_data, use = "pairwise.complete.obs", method = "pearson")

# Rename rows and columns with readable labels
rownames(raip_corr) <- raip_labels
colnames(raip_corr) <- raip_labels

# ------------------------------
# 5. Create RAIP correlation plot (lower-left triangle)
# ------------------------------
raip_plot <- ggcorrplot(raip_corr,
                        method = "square",       # squares
                        type = "lower",          # show lower triangle only
                        lab = TRUE, lab_size = 3, # show correlation numbers
                        colors = c("red", "white", "blue"),
                        title = "RAIP Variables Correlations (Lower Triangle)",
                        tl.cex = 10)             # text label size

# ------------------------------
# 6. Display the plot
# ------------------------------
print(raip_plot)

# ------------------------------
# 7. Optional: Save figure
# ------------------------------
ggsave("RAIP_Correlations_LowerTriangle.png", raip_plot, width = 10, height = 8, dpi = 300)









#REGRESSION ANALYSIS


##1-1PLANNING TO AGE IN PLACE REGRESSIONS -YES
library(dplyr)
library(stargazer)

# -----------------------------
# 1) Dependent variable
# -----------------------------
dep_var <- "planto_age_in_place_yes"

# -----------------------------
# 2) RAIP predictors (exclude 'none' option)
# -----------------------------
raip_vars <- c(
  "RAIP_familiarity_environment_code",
  "RAIP_Indpendence_autonomy_code",
  "RAIP_emotional_attachment_code",
  "RAIP_family_friends_code",
  "RAIP_resource_support_systems_code",
  "RAIP_cost_effectiveness_code",
  "RAIP_healthcare_services_code",
  "RAIP_avoid_stress_relocation_code",
  "RAIP_preservestability_continuity_code",
  "RAIP_passonhome_code"
)

raip_labels <- c(
  "Familiarity with Environment",
  "Independence/Autonomy",
  "Emotional Attachment",
  "Family and Friends",
  "Resource Support",
  "Cost Effectiveness",
  "Healthcare Services",
  "Avoid Stress/Relocation",
  "Preserve Stability/Continuity",
  "Pass on Home"
)

# -----------------------------
# 3) Demographic controls
# -----------------------------
controls <- c(
  "Female", 
  "Black_binary", 
  "Retired", 
  "Only_adult",
  "veteran_status_Yes"
)

control_labels <- c(
  "Female",
  "Black",
  "Retired",
  "Lives Alone (Only Adult)",
  "Veteran"
)

# -----------------------------
# 4) Neighborhood & life satisfaction variables
# -----------------------------
additional_vars <- c(
  "walkability_index", 
  "access_to_healthcare_services", 
  "access_to_transport", 
  "overall_life_quality_Good",
  "overall_life_quality_Very_good", 
  "overall_life_quality_Excellent"
)

additional_labels <- c(
  "Walkability Index", 
  "Access to Healthcare", 
  "Access to Transport", 
  "Overall Life Quality: Good",
  "Overall Life Quality: Very Good", 
  "Overall Life Quality: Excellent"
)

# -----------------------------
# 5) Full RAIP items model
# -----------------------------
vars_full <- c(raip_vars, controls, additional_vars)
vars_full <- vars_full[vars_full %in% colnames(data_AIP)]

data_full <- data_AIP %>% select(all_of(dep_var), all_of(vars_full)) %>% na.omit()
formula_full <- as.formula(paste(dep_var, "~", paste(vars_full, collapse = " + ")))
raip_full_logit <- glm(formula_full, data = data_full, family = binomial(link = "logit"))

# -----------------------------
# 6) Compute RAIP overall score
# -----------------------------
data_AIP <- data_AIP %>%
  mutate(RAIP_score_proportion = rowMeans(select(., all_of(raip_vars)), na.rm = TRUE))

# -----------------------------
# 7) RAIP overall score model
# -----------------------------
vars_score <- c("RAIP_score_proportion", controls, additional_vars)
vars_score <- vars_score[vars_score %in% colnames(data_AIP)]

data_score <- data_AIP %>% select(all_of(dep_var), all_of(vars_score)) %>% na.omit()
formula_score <- as.formula(paste(dep_var, "~", paste(vars_score, collapse = " + ")))
raip_score_logit <- glm(formula_score, data = data_score, family = binomial(link = "logit"))

# -----------------------------
# 8) Stargazer output (text + HTML)
# -----------------------------

# Text output
stargazer(
  raip_full_logit, raip_score_logit,
  type = "text",
  title = "Logit Regression: RAIP Items vs RAIP Overall Score (Demographics + Neighborhood + Life Quality)",
  dep.var.labels = "Plan to Age in Place (Yes)",
  covariate.labels = c(
    raip_labels,        # RAIP items (first model)
    "RAIP Overall Score", # RAIP score (second model)
    control_labels,
    additional_labels
  ),
  single.row = TRUE,
  no.space = TRUE
)

# HTML output
stargazer(
  raip_full_logit, raip_score_logit,
  type = "html",
  out = "RAIP_Full_vs_Score_Models.html",
  title = "Logit Regression: RAIP Items vs RAIP Overall Score (Demographics + Neighborhood + Life Quality)",
  dep.var.labels = "Plan to Age in Place (Yes)",
  covariate.labels = c(
    raip_labels, 
    "RAIP Overall Score",
    control_labels,
    additional_labels
  ),
  single.row = TRUE,
  no.space = TRUE,
  omit.stat = c("LL","aic")
)

browseURL("RAIP_Full_vs_Score_Models.html")




#1.2 PLANNING TO AGE IN PLACE REGRESSIONS -YES and UNSURE


library(dplyr)
library(stargazer)

# -----------------------------
# 1) Dependent variable
# -----------------------------
dep_var <- "planto_age_in_place_yes_unsure"

# -----------------------------
# 2) RAIP predictors
# -----------------------------
raip_vars <- c(
  "RAIP_familiarity_environment_code",
  "RAIP_Indpendence_autonomy_code",
  "RAIP_emotional_attachment_code",
  "RAIP_family_friends_code",
  "RAIP_resource_support_systems_code",
  "RAIP_cost_effectiveness_code",
  "RAIP_healthcare_services_code",
  "RAIP_avoid_stress_relocation_code",
  "RAIP_preservestability_continuity_code",
  "RAIP_passonhome_code"
)

raip_labels <- c(
  "Familiarity with Environment",
  "Independence/Autonomy",
  "Emotional Attachment",
  "Family and Friends",
  "Resource Support",
  "Cost Effectiveness",
  "Healthcare Services",
  "Avoid Stress/Relocation",
  "Preserve Stability/Continuity",
  "Pass on Home"
)

# -----------------------------
# 3) Demographic controls
# -----------------------------
controls <- c(
  "Female", 
  "Black_binary", 
  "Retired", 
  "Only_adult",
  "veteran_status_Yes"
)

control_labels <- c(
  "Female",
  "Black",
  "Retired",
  "Lives Alone (Only Adult)",
  "Veteran"
)

# -----------------------------
# 4) Neighborhood & life satisfaction
# -----------------------------
additional_vars <- c(
  "walkability_index", 
  "access_to_healthcare_services", 
  "access_to_transport", 
  "overall_life_quality_Good",
  "overall_life_quality_Very_good", 
  "overall_life_quality_Excellent"
)

additional_labels <- c(
  "Walkability Index", 
  "Access to Healthcare", 
  "Access to Transport", 
  "Overall Life Quality: Good",
  "Overall Life Quality: Very Good", 
  "Overall Life Quality: Excellent"
)

# -----------------------------
# 5) Full RAIP items model
# -----------------------------
vars_full <- c(raip_vars, controls, additional_vars)
vars_full <- vars_full[vars_full %in% colnames(data_AIP)]

data_full <- data_AIP %>% select(all_of(dep_var), all_of(vars_full)) %>% na.omit()
formula_full <- as.formula(paste(dep_var, "~", paste(vars_full, collapse = " + ")))
raip_full_logit <- glm(formula_full, data = data_full, family = binomial(link = "logit"))

# -----------------------------
# 6) Compute RAIP overall score
# -----------------------------
data_AIP <- data_AIP %>%
  mutate(RAIP_score_proportion = rowMeans(select(., all_of(raip_vars)), na.rm = TRUE))

# -----------------------------
# 7) RAIP overall score model
# -----------------------------
vars_score <- c("RAIP_score_proportion", controls, additional_vars)
vars_score <- vars_score[vars_score %in% colnames(data_AIP)]

data_score <- data_AIP %>% select(all_of(dep_var), all_of(vars_score)) %>% na.omit()
formula_score <- as.formula(paste(dep_var, "~", paste(vars_score, collapse = " + ")))
raip_score_logit <- glm(formula_score, data = data_score, family = binomial(link = "logit"))

# -----------------------------
# 8) Stargazer output
# -----------------------------

# Text output
stargazer(
  raip_full_logit, raip_score_logit,
  type = "text",
  title = "Logit Regression: RAIP Items vs RAIP Overall Score (Demographics + Neighborhood + Life Quality)",
  dep.var.labels = "Plan to Age in Place (Yes/Unsure)",
  covariate.labels = c(
    raip_labels,        # RAIP items (first model)
    "RAIP Overall Score", # RAIP score (second model)
    control_labels,
    additional_labels
  ),
  single.row = TRUE,
  no.space = TRUE
)

# HTML output
stargazer(
  raip_full_logit, raip_score_logit,
  type = "html",
  out = "RAIP_Full_vs_Score_Yes_Unsure.html",
  title = "Logit Regression: RAIP Items vs RAIP Overall Score (Demographics + Neighborhood + Life Quality)",
  dep.var.labels = "Plan to Age in Place (Yes/Unsure)",
  covariate.labels = c(
    raip_labels, 
    "RAIP Overall Score",
    control_labels,
    additional_labels
  ),
  single.row = TRUE,
  no.space = TRUE,
  omit.stat = c("LL","aic")
)

# Open HTML file in browser
browseURL("RAIP_Full_vs_Score_Yes_Unsure.html")






### PLAN TO PASS WEALTH


# Load necessary packages
library(dplyr)
library(stargazer)

# -----------------------------
# Dependent variables
# -----------------------------
dep_var_yes <- "anticipate_passwealth_yes_code"
dep_var_yes_unsure <- "anticipate_passwealth_yes_unsure"

# -----------------------------
# Relevant individual-level predictors
# -----------------------------
predictors <- c(
  "importance_passwealth_binary",    
  "Female", "Black_binary", "Retired", "Widowed_widower", "Only_adult", "veteran_status_Yes",
  "overall_life_quality_Good", "overall_life_quality_Very_good"
)

# -----------------------------
# Neighborhood/economic variables
# -----------------------------
neigh_vars <- c("median_incomeE", "college_gradE")

# Combine predictors
all_vars <- c(predictors, neigh_vars)

# -----------------------------
# 1) Model for Yes only
# -----------------------------
vars_yes <- all_vars[all_vars %in% colnames(data_AIP)]
data_yes <- data_AIP %>% select(all_of(dep_var_yes), all_of(vars_yes)) %>% na.omit()
formula_yes <- as.formula(paste(dep_var_yes, "~", paste(vars_yes, collapse = " + ")))
model_yes <- glm(formula_yes, data = data_yes, family = binomial(link = "logit"))

# -----------------------------
# 2) Model for Yes + Unsure
# -----------------------------
vars_yes_unsure <- all_vars[all_vars %in% colnames(data_AIP)]
data_yes_unsure <- data_AIP %>% select(all_of(dep_var_yes_unsure), all_of(vars_yes_unsure)) %>% na.omit()
formula_yes_unsure <- as.formula(paste(dep_var_yes_unsure, "~", paste(vars_yes_unsure, collapse = " + ")))
model_yes_unsure <- glm(formula_yes_unsure, data = data_yes_unsure, family = binomial(link = "logit"))

# -----------------------------
# 3) Stargazer output (text)
# -----------------------------
stargazer(
  model_yes, model_yes_unsure,
  type = "text",
  title = "Logit Regression: Predictors of Passing Wealth",
  dep.var.labels = c("Passing Wealth (Yes)", "Passing Wealth (Yes or Unsure)"),
  covariate.labels = c(
    "Importance of Passing Wealth",
    "Female", "Black", "Retired", "Widowed/Widower", "Lives Alone (Only Adult)", "Veteran",
    "Overall Life Quality: Good", "Overall Life Quality: Very Good",
    "Median Income", "College Graduates"
  ),
  single.row = TRUE,
  no.space = TRUE,
  omit.stat = c("LL","aic")
)

# -----------------------------
# 4) Stargazer output (HTML)
# -----------------------------
stargazer(
  model_yes, model_yes_unsure,
  type = "html",
  out = "Passing_Wealth_Yes_vs_YesUnsure_Full.html",
  title = "Logit Regression: Predictors of Passing Wealth",
  dep.var.labels = c("Passing Wealth (Yes)", "Passing Wealth (Yes or Unsure)"),
  covariate.labels = c(
    "Importance of Passing Wealth",
    "Female", "Black", "Retired", "Widowed/Widower", "Lives Alone (Only Adult)", "Veteran",
    "Overall Life Quality: Good", "Overall Life Quality: Very Good", "Overall Life Quality: Excellent",
    "Median Income", "College Graduates"
  ),
  single.row = TRUE,
  no.space = TRUE,
  omit.stat = c("LL","aic")
)

# -----------------------------
# 5) Open HTML file in browser
# -----------------------------
browseURL("Passing_Wealth_Yes_vs_YesUnsure_Full.html")








##mfx

# =========================
# Load necessary packages
# =========================
library(dplyr)
library(stargazer)
library(margins)

## =========================
# Load necessary packages
# =========================
library(dplyr)
library(stargazer)
library(margins)

# =========================
# 1) RAIP: Planning to Age in Place - Yes
# =========================
dep_var_raip_yes <- "planto_age_in_place_yes"
controls <- c("Female", "Black_binary", "Retired", "Only_adult", "veteran_status_Yes")
additional_vars <- c(
  "walkability_index", "access_to_healthcare_services", "access_to_transport",
  "overall_life_quality_Good", "overall_life_quality_Very_good", "overall_life_quality_Excellent"
)
vars_raip <- c(controls, additional_vars)
vars_raip <- vars_raip[vars_raip %in% colnames(data_AIP)]

data_raip_yes <- data_AIP %>% select(all_of(dep_var_raip_yes), all_of(vars_raip)) %>% na.omit()
formula_raip_yes <- as.formula(paste(dep_var_raip_yes, "~", paste(vars_raip, collapse = " + ")))
raip_yes_model <- glm(formula_raip_yes, data = data_raip_yes, family = binomial(link = "logit"))

# Compute MFX
mfx_raip_yes <- margins(raip_yes_model)
stargazer(as.data.frame(summary(mfx_raip_yes)), type = "html", summary = FALSE,
          out = "MFX_RAIP_Yes.html", title = "MFX: RAIP Planning to Age in Place (Yes)")

# =========================
# 2) RAIP: Planning to Age in Place - Yes/Unsure
# =========================
dep_var_raip_yes_unsure <- "planto_age_in_place_yes_unsure"
data_raip_yes_unsure <- data_AIP %>% select(all_of(dep_var_raip_yes_unsure), all_of(vars_raip)) %>% na.omit()
formula_raip_yes_unsure <- as.formula(paste(dep_var_raip_yes_unsure, "~", paste(vars_raip, collapse = " + ")))
raip_yes_unsure_model <- glm(formula_raip_yes_unsure, data = data_raip_yes_unsure, family = binomial(link = "logit"))

# Compute MFX
mfx_raip_yes_unsure <- margins(raip_yes_unsure_model)
stargazer(as.data.frame(summary(mfx_raip_yes_unsure)), type = "html", summary = FALSE,
          out = "MFX_RAIP_Yes_Unsure.html", title = "MFX: RAIP Planning to Age in Place (Yes/Unsure)")

# =========================
# 3) Passing Wealth - Yes
# =========================
dep_var_wealth_yes <- "anticipate_passwealth_yes_code"
predictors_wealth <- c(
  "importance_passwealth_binary", "Female", "Black_binary", "Retired", "Widowed_widower", 
  "Only_adult", "veteran_status_Yes", "overall_life_quality_Good", "overall_life_quality_Very_good"
)
neigh_vars <- c("median_incomeE", "college_gradE")
all_vars_wealth <- c(predictors_wealth, neigh_vars)
all_vars_wealth <- all_vars_wealth[all_vars_wealth %in% colnames(data_AIP)]

data_wealth_yes <- data_AIP %>% select(all_of(dep_var_wealth_yes), all_of(all_vars_wealth)) %>% na.omit()
formula_wealth_yes <- as.formula(paste(dep_var_wealth_yes, "~", paste(all_vars_wealth, collapse = " + ")))
wealth_yes_model <- glm(formula_wealth_yes, data = data_wealth_yes, family = binomial(link = "logit"))

# Compute MFX
mfx_wealth_yes <- margins(wealth_yes_model)
stargazer(as.data.frame(summary(mfx_wealth_yes)), type = "html", summary = FALSE,
          out = "MFX_Wealth_Yes.html", title = "MFX: Passing Wealth (Yes)")

# =========================
# 4) Passing Wealth - Yes/Unsure
# =========================
dep_var_wealth_yes_unsure <- "anticipate_passwealth_yes_unsure"
data_wealth_yes_unsure <- data_AIP %>% select(all_of(dep_var_wealth_yes_unsure), all_of(all_vars_wealth)) %>% na.omit()
formula_wealth_yes_unsure <- as.formula(paste(dep_var_wealth_yes_unsure, "~", paste(all_vars_wealth, collapse = " + ")))
wealth_yes_unsure_model <- glm(formula_wealth_yes_unsure, data = data_wealth_yes_unsure, family = binomial(link = "logit"))

# Compute MFX
mfx_wealth_yes_unsure <- margins(wealth_yes_unsure_model)
stargazer(as.data.frame(summary(mfx_wealth_yes_unsure)), type = "html", summary = FALSE,
          out = "MFX_Wealth_Yes_Unsure.html", title = "MFX: Passing Wealth (Yes/Unsure)")

# =========================
# Optional: open all HTML files
# =========================
browseURL("MFX_RAIP_Yes.html")
browseURL("MFX_RAIP_Yes_Unsure.html")
browseURL("MFX_Wealth_Yes.html")
browseURL("MFX_Wealth_Yes_Unsure.html")
