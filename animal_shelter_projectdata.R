install.packages("tidyverse")
install.packages("readxl")
install.packages("writexl")
install.packages("knitr")

library(tidyverse)
library(readxl)
library(writexl)
library(knitr)

spin(file_path , knit = False)

file_path <- file.choose()


file_path

excel_sheets(file_path)

read_excel(file_path, range = "B4:AM8", col_names = TRUE)

### Import data 

shelter_raw_data <- read_excel(
  file_path,
  range = "B4:AM11018",
  col_names = TRUE
)


#View Data
head(shelter_raw_data)

# check dimensions
dim(shelter_raw_data)

#Check names
names(shelter_raw_data)

# Missing values check
colSums(is.na(shelter_raw_data))




# Data cleaning

# Remove columns that contain only missing values

shelter_clean <- shelter_raw_data %>%
  select(where(~ !all(is.na(.))))

# Check dimensions after removing empty columns

dim(shelter_clean)
names(shelter_clean)
glimpse(shelter_clean)



######## Check date variables

# Check date variable classes
class(shelter_clean$`Report Period Start`)
class(shelter_clean$`Report Period End`)

# View first six dates
head(shelter_clean$`Report Period Start`)
head(shelter_clean$`Report Period End`)

# Check date ranges
range(shelter_clean$`Report Period Start`)
range(shelter_clean$`Report Period End`)


##### Convert date variables

# Convert date-time variables to regular Date format
shelter_clean <- shelter_clean %>%
  mutate(
    `Report Period Start` = as.Date(`Report Period Start`),
    `Report Period End` = as.Date(`Report Period End`)
  )

# Check the date classes after conversion
class(shelter_clean$`Report Period Start`)
class(shelter_clean$`Report Period End`)

# Check the date ranges after conversion
range(shelter_clean$`Report Period Start`)
range(shelter_clean$`Report Period End`)

# View the first six reporting dates
head(shelter_clean$`Report Period Start`)
head(shelter_clean$`Report Period End`)






# Rename variable 

shelter_clean <- shelter_clean %>%
  rename(
    `Feline lost in care` = `Feline list in care`
  )

# Check updated column names

names(shelter_clean)

# Check the number of rows and columns
dim(shelter_clean)

# Check the structure of the cleaned dataset
str(shelter_clean)

# Check for any remaining completely empty columns
colSums(is.na(shelter_clean))




# Check for duplicates

duplicate_records <- shelter_clean %>%
  count(`License Number`, `Report Period Start`, `Report Period End`) %>%
  filter(n > 1)

# View duplicate records
duplicate_records

# No duplicates found



# Check reporting dates

# Earliest and latest reporting dates
min(shelter_clean$`Report Period Start`)
max(shelter_clean$`Report Period Start`)

# Check the unique reporting periods
shelter_clean %>%
  count(`Report Period Start`) %>%
  arrange(`Report Period Start`)


# Check for missing reporting months
# Create a complete sequence of monthly dates
all_months <- seq(
  from = min(shelter_clean$`Report Period Start`),
  to = max(shelter_clean$`Report Period Start`),
  by = "month"
)

# Identify months that are missing from the dataset
missing_months <- setdiff(
  all_months,
  unique(shelter_clean$`Report Period Start`)
)

missing_months



# Display all variable names
names(shelter_clean)


### Identify Shelters

shelter_directory <- shelter_clean %>%
  distinct(`License Number`, `Shelter Name`) %>%
  arrange(`Shelter Name`)

# Count the number of unique shelters
nrow(shelter_directory)

# View the shelter directory
View(shelter_directory)



# Check Shelter Identification 

# Check whether any license numbers have multiple shelter names
shelter_directory %>%
  group_by(`License Number`) %>%
  filter(n_distinct(`Shelter Name`) > 1)

# Check whether any shelter names have multiple license numbers
shelter_directory %>%
  group_by(`Shelter Name`) %>%
  filter(n_distinct(`License Number`) > 1)



#Investigate Shelter Name Differences

# License numbers associated with multiple shelter names
multiple_names <- shelter_directory %>%
  group_by(`License Number`) %>%
  filter(n_distinct(`Shelter Name`) > 1) %>%
  arrange(`License Number`, `Shelter Name`)

# Display all results
print(multiple_names, n = Inf)

# Shelter names associated with multiple license numbers
multiple_licenses <- shelter_directory %>%
  group_by(`Shelter Name`) %>%
  filter(n_distinct(`License Number`) > 1) %>%
  arrange(`Shelter Name`, `License Number`)



# Display Complete Shelter Names

# Show all names without shortening the columns
print(multiple_names, n = Inf, width = Inf)

# Show all license numbers associated with the same shelter name
print(multiple_licenses, n = Inf, width = Inf)



## In order to narrow down to 11 counties we have to filter data using county data from atlanta regional commision page info


# Import GDA Licensing Data
#Get officiial shelter list


gda_file_path <- file.choose()

gda_file_path



library(readxl)

gda_license_data <- read_excel(gda_file_path)
dim(gda_license_data)
names(gda_license_data)
head(gda_license_data)



# check official county information
gda_license_data %>%
  count(County, sort = TRUE) %>%
  print(n = Inf)

# Identify 11 counties and Fulton variations
metro_counties <- c(
  "CHEROKEE",
  "CLAYTON",
  "COBB",
  "DEKALB",
  "DOUGLAS",
  "FAYETTE",
  "FORSYTH",
  "FULTON",
  "GWINNETT",
  "HENRY",
  "ROCKDALE"
)

#  See which counties appeared in GDA File

gda_metro_counties <- gda_license_data %>%
  filter(County %in% metro_counties) %>%
  count(County, sort = TRUE)

print(gda_metro_counties, n = Inf)

# Include Fulton subdivisions (Fulton North and Fulton South)
gda_license_data %>%
  filter(County %in% c("FULTON NORTH", "FULTON SOUTH")) %>%
  select(License, Company, Address, City, County) %>%
  arrange(County, Company)

## Create a standardized county variable

gda_license_data <- gda_license_data %>%
  mutate(
    County_Standardized = case_when(
      County %in% c("FULTON", "FULTON NORTH", "FULTON SOUTH") ~ "FULTON",
      TRUE ~ County
    )
  )


# Check Fulton Records
gda_license_data %>%
  filter(County_Standardized == "FULTON") %>%
  count(County, County_Standardized)

# Create the Metro Atlanta license data set
gda_metro_licenses <- gda_license_data %>%
  filter(County_Standardized %in% metro_counties)

#Check how many records we have
dim(gda_metro_licenses)

# Check the counties again with corrected Fulton Numbers
gda_metro_licenses %>%
  count(County_Standardized, sort = TRUE)


# Match License data to original raw data
shelter_license_check <- shelter_clean %>%
  distinct(`License Number`, `Shelter Name`) %>%
  left_join(
    gda_metro_licenses %>%
      distinct(License, County_Standardized),
    by = c("License Number" = "License")
  )

View(shelter_license_check)


#Get a summary of the matches

shelter_license_check %>%
  summarise(
    Total_Shelters = n(),
    Matched = sum(!is.na(County_Standardized)),
    Not_Matched = sum(is.na(County_Standardized))
  )

#View unmatched only

unmatched_shelters <- shelter_license_check %>%
  filter(is.na(County_Standardized))

View(unmatched_shelters)


# only 10 matched so im going to look at the license numbers side by side

shelter_clean %>%
  distinct(`License Number`, `Shelter Name`) %>%
  arrange(`License Number`) %>%
  print(n = 20, width = Inf)
#then  inspect GDA license numbers
gda_metro_licenses %>%
  select(License, Company, County_Standardized) %>%
  arrange(License) %>%
  print(n = 20, width = Inf)
#Check data type
class(shelter_clean$`License Number`)
class(gda_metro_licenses$License)



## Match against the entire GDA licensing file

shelter_gda_check <- shelter_clean %>%
  distinct(`License Number`, `Shelter Name`) %>%
  left_join(
    gda_license_data %>%
      distinct(License, County_Standardized),
    by = c("License Number" = "License")
  )

# Count the matches against all GDA records

shelter_gda_check %>%
  summarise(
    Total_Shelters = n(),
    Matched_GDA = sum(!is.na(County_Standardized)),
    Not_Matched_GDA = sum(is.na(County_Standardized))
  )
# See which counties the matched shelters belong to
shelter_gda_check %>%
  filter(!is.na(County_Standardized)) %>%
  count(County_Standardized, sort = TRUE) %>%
  print(n = Inf)


## Now lets isolate the Metro Atlanta matches
metro_shelter_matches <- shelter_gda_check %>%
  filter(County_Standardized %in% metro_counties) %>%
  select(
    `License Number`,
    `Shelter Name`,
    County_Standardized
  ) %>%
  arrange(County_Standardized, `Shelter Name`)

print(metro_shelter_matches, n = Inf, width = Inf)


# Check the 28 matches that did not match anywhere
unmatched_gda <- shelter_gda_check %>%
  filter(is.na(County_Standardized)) %>%
  select(`License Number`, `Shelter Name`)

print(unmatched_gda, n = Inf, width = Inf)

# Investigate the missing counties
#Search the GDA licensing file by their name

gda_license_data %>%
  filter(
    str_detect(
      Company,
      regex("FAYETTE|ROCKDALE|FULTON COUNTY|BURKE COUNTY",
            ignore_case = TRUE)
    )
  ) %>%
  select(
    License,
    Company,
    Address,
    City,
    County,
    County_Standardized
  ) %>%
  arrange(County_Standardized)

#Inspect full GDA listing again
gda_license_data %>%
  filter(
    str_detect(
      Company,
      regex("Burke|Fayette|Fulton|Rockdale", ignore_case = TRUE)
    )
  ) %>%
  select(
    Type,
    License,
    Company,
    Address,
    City,
    State,
    ZIP,
    County,
    County_Standardized
  ) %>%
  arrange(County_Standardized, Company) %>%
  print(n = Inf, width = Inf)

# Create small verification table
#Possible matches to pair the names up
possible_license_matches <- tibble(
  `Original License` = c(
    "33103876",
    "3389739",
    "33113476"
  ),
  `Original Shelter Name` = c(
    "FAYETTE COUNTY ANIMAL SHELTER",
    "FULTON COUNTY ANIMAL SERVICES",
    "Rockdale County Animal Control"
  ),
  `Current GDA License` = c(
    "33121212",
    "33120777",
    "3389"
  ),
  `Current GDA Company` = c(
    "FAYETTE COUNTY ANIMAL SHELTER",
    "Fulton County Government",
    "ROCKDALE COUNTY ANIMAL SERVICES"
  ),
  County = c(
    "FAYETTE",
    "FULTON",
    "ROCKDALE"
  )
)

print(possible_license_matches, n = Inf)


### I manually verified the missing counties by entering the GDA codes into the website to confirm they belong to certain counties
# Update Verification table
possible_license_matches <- possible_license_matches %>%
  mutate(
    Verification_Status = c(
      "Name and county correspond; current license verified",
      "Government organization and county correspond; facility needs confirmation",
      "Name and county correspond; current license verified"
    )
  )

print(possible_license_matches, n = Inf, width = Inf)


##### Reference Info
#shelter_clean: your original cleaned monthly reporting dataset.
#gda_license_data: the statewide GDA licensing reference dataset.
#gda_metro_licenses: the GDA licensing records for the 11 Metro Atlanta counties.
#shelter_gda_check: the statewide exact license-number comparison.
#metro_shelter_matches: the exact matches identified in the Metro Atlanta counties.
#possible_license_matches: the three potential matches we manually investigated.


## Before filtering combine exact matches and the potential matches into one working reference table
metro_shelter_reference <- bind_rows(
  metro_shelter_matches %>%
    transmute(
      `License Number`,
      `Shelter Name`,
      County = County_Standardized,
      Match_Status = "Exact license match"
    ),
  
  possible_license_matches %>%
    transmute(
      `License Number` = `Original License`,
      `Shelter Name` = `Original Shelter Name`,
      County,
      Match_Status = "Potential match - manually reviewed"
    )
)

print(metro_shelter_reference, n = Inf, width = Inf)


#Check for duplicate shelter records

metro_shelter_reference %>%
  count(`License Number`) %>%
  filter(n > 1)
#filter monthly data set after verification
metro_shelter_data <- shelter_clean %>%
  semi_join(
    metro_shelter_reference,
    by = c("License Number", "Shelter Name")
  )


#### College Park has a duplicate so we have to understand tht before completely filtering
## Manually verified by entering it into the system
##Correct the duplicate in  reference table
metro_shelter_reference <- metro_shelter_reference %>%
  distinct(`License Number`, .keep_all = TRUE)
print(metro_shelter_reference, n = Inf, width = Inf)


## Complete filtering 
#Total number of monthly records
metro_shelter_data <- shelter_clean %>%
  semi_join(
    metro_shelter_reference,
    by = "License Number"
  )
nrow(metro_shelter_data)

# Number of unique shelters
metro_shelter_data %>%
  distinct(`License Number`) %>%
  count()

# retained shelters
metro_shelter_data %>%
  distinct(`License Number`, `Shelter Name`) %>%
  arrange(`Shelter Name`) %>%
  print(n = Inf, width = Inf)

### Add county information to retained shelters

metro_shelter_data <- metro_shelter_data %>%
  left_join(
    metro_shelter_reference %>%
      select(`License Number`, County) %>%
      distinct(`License Number`, .keep_all = TRUE),
    by = "License Number"
  )

# Check that county was added
names(metro_shelter_data)

# Check the number of records
dim(metro_shelter_data)

# Check the counties
metro_shelter_data %>%
  count(County, sort = TRUE)

# Check for missing counties
sum(is.na(metro_shelter_data$County))



###Dates

# Check the original date range
min(metro_shelter_data$`Report Period Start`)
max(metro_shelter_data$`Report Period End`)

# Filter to November 2024 through October 2026
metro_shelter_24mo <- metro_shelter_data %>%
  filter(
    `Report Period Start` >= as.Date("2024-11-01"),
    `Report Period Start` <= as.Date("2026-10-01")
  )

# Check the new date range
min(metro_shelter_24mo$`Report Period Start`)
max(metro_shelter_24mo$`Report Period End`)

# Check the dimensions
dim(metro_shelter_24mo)

# Count the distinct reporting months
metro_shelter_24mo %>%
  distinct(`Report Period Start`) %>%
  nrow()



### Check monthly reporting completeness

# Count how many months each shelter reported
shelter_month_counts <- metro_shelter_24mo %>%
  count(`License Number`, `Shelter Name`, name = "Months_Reported") %>%
  arrange(Months_Reported)

# Display the number of months reported by each shelter
print(shelter_month_counts, n = Inf)

# Identify shelters that did not report all 24 months
shelter_month_counts %>%
  filter(Months_Reported < 24)
#This confirms that our 24-month filter is working


#identify the missing months
### Identify missing shelter-month records

all_months <- seq(
  from = as.Date("2024-11-01"),
  to = as.Date("2026-10-01"),
  by = "month"
)

expected_shelter_months <- metro_shelter_24mo %>%
  distinct(`License Number`, `Shelter Name`) %>%
  tidyr::crossing(Month = all_months)

reported_shelter_months <- metro_shelter_24mo %>%
  mutate(
    Month = as.Date(`Report Period Start`)
  ) %>%
  distinct(`License Number`, `Shelter Name`, Month)

missing_shelter_months <- expected_shelter_months %>%
  anti_join(
    reported_shelter_months,
    by = c("License Number", "Shelter Name", "Month")
  )

print(missing_shelter_months, n = Inf, width = Inf)

### rockdale and douglas are missing 2 months each 
###this causes us to have 284 expected shelter month observations





########EDA########
str(metro_shelter_24mo)

#We have 2 date variables and the rest are characters.
summary(metro_shelter_24mo)

#converting some char into numeric

metro_shelter_final <- metro_shelter_24mo %>%
  mutate(across(
    `Canine starting animal count`:`Feline owner intended euthanasia`,
    as.numeric
  ))



# Convert numeric measurement variables from character to numeric
metro_shelter_final <- metro_shelter_final %>%
  mutate(across(
    -c(`Report Period Start`,
       `Report Period End`,
       `Shelter Name`,
       `License Number`,
       County,
       Shelter_Label),
    as.numeric
  ))

#metro_shelter_filtered is character while final has some numeric
View(metro_shelter_final)
str(metro_shelter_final)
names(metro_shelter_final)



# Check the shelter label values
table(metro_shelter_final$Shelter_Label, useNA = "always")



### Graph colors and labels

# Create a clearer label using county and shelter name
metro_shelter_final <- metro_shelter_final %>%
  mutate(
    Shelter_Label = paste(County, `Shelter Name`, sep = " - ")
  )

# Create 12 distinct colors, one for each shelter
shelter_colors <- setNames(
  c(
    "#0072B2",  # Blue
    "#E69F00",  # Orange
    "#009E73",  # Green
    "#CC79A7",  # Pink/Purple
    "#D55E00",  # Vermilion
    "#56B4E9",  # Sky Blue
    "#8A5FBF",  # Purple
    "#A6761D",  # Brown
    "#E7298A",  # Magenta
    "#66A61E",  # Olive Green
    "#7570B3",  # Violet
    "#666666"   # Gray
  ),
  sort(unique(metro_shelter_final$Shelter_Label))
)

# Check the shelter labels and assigned colors
shelter_colors



### Graphs theme
# to make graphs more polished
shelter_theme <- theme_minimal() +
  theme(
    plot.title = element_text(
      size = 14,
      face = "bold",
      hjust = 0.5
    ),
    axis.title = element_text(size = 11, face = "bold"),
    axis.text = element_text(size = 9),
    legend.title = element_text(size = 10, face = "bold"),
    legend.text = element_text(size = 8),
    legend.position = "bottom",
    legend.box = "vertical",
    panel.grid.minor = element_blank()
  )





#thinking about using only the reporting end date for time line purposes or 
#or possibly just making a variable named month/year
####Starting Numbers######
##Canine starting animal count

ggplot(
  metro_shelter_final,
  aes(
    x = `Report Period End`,
    y = `Canine starting animal count`,
    color = Shelter_Label,
    group = Shelter_Label
  )
) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 1.8) +
  scale_color_manual(
    values = shelter_colors,
    drop = FALSE
  ) +
  labs(
    title = "Monthly Canine Population by Shelter",
    x = "Reporting Month",
    y = "Number of Canines in Care",
    color = "County and Shelter"
  ) +
  shelter_theme +
  guides(
    color = guide_legend(ncol = 3, byrow = TRUE)
  )



#Dekalb and fulton have higher starting off numbers for canines each month.
#the other shelters have less than 250
##Feline##
# Starting Animal count

ggplot(
  metro_shelter_final,
  aes(
    x = `Report Period End`,
    y = `Feline starting animal count`,
    color = Shelter_Label,
    group = Shelter_Label
  )
) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 1.8) +
  scale_color_manual(values = shelter_colors, drop = FALSE) +
  labs(
    title = "Monthly Feline Population by Shelter",
    x = "Reporting Month",
    y = "Number of Felines in Care",
    color = "County and Shelter"
  ) +
  shelter_theme +
  guides(color = guide_legend(ncol = 3, byrow = TRUE))




#starting amount varies significantly dekalb and fulton still have the highest 
#numbers

###Positive Outcomes###
##Adoption##
ggplot(metro_shelter_final,
       aes(x = `Report Period End`,
           y = `Canine adoption`,
           color = `Shelter Name`,
           group = `Shelter Name`)) +
  geom_line() +
  geom_point() +
  theme_minimal()
#Crazy! both fulton and dekalb are above 200 whil Gwinnett and Cobb county show 
#an increase in canine adoptions.
ggplot(metro_shelter_final,
       aes(x = `Report Period End`,
           y = `Feline adoption`,
           color = `Shelter Name`,
           group = `Shelter Name`)) +
  geom_line() +
  geom_point() +
  theme_minimal()
#Again crazy looking graph. There looks to be a drop in adoptions btwn jan 
# to then picks up again in may/june. Increase in adoptions from july to jan then it falls again.
#dekalb, cobb, forsyth (?), and gwinnet were among the highest.

##Returned to Owner##
ggplot(metro_shelter_final,
       aes(x = `Report Period End`,
           y = `Canine returned to owner`,
           color = `Shelter Name`,
           group = `Shelter Name`)) +
  geom_line() +
  geom_point() +
  theme_minimal()

ggplot(metro_shelter_final,
       aes(x = `Report Period End`,
           y = `Feline returned to owner`,
           color = `Shelter Name`,
           group = `Shelter Name`)) +
  geom_line() +
  geom_point() +
  theme_minimal()

##Transferred to another agency##
ggplot(metro_shelter_final,
       aes(x = `Report Period End`,
           y = `Canine transferred to another agency`,
           color = `Shelter Name`,
           group = `Shelter Name`)) +
  geom_line() +
  geom_point() +
  theme_minimal()


ggplot(metro_shelter_final,
       aes(x = `Report Period End`,
           y = `Feline transferred to another agency`,
           color = `Shelter Name`,
           group = `Shelter Name`)) +
  geom_line() +
  geom_point() +
  theme_minimal()

##Returned to field## Check this one##
ggplot(metro_shelter_final,
       aes(x = `Report Period End`,
           y = `Canine returned to field`,
           color = `Shelter Name`,
           group = `Shelter Name`)) +
  geom_line() +
  geom_point() +
  theme_minimal() 

ggplot(metro_shelter_final,
       aes(x = `Report Period End`,
           y = `Feline returned to field`,
           color = `Shelter Name`,
           group = `Shelter Name`)) +
  geom_line() +
  geom_point() +
  theme_minimal()

##Other live outcome##
ggplot(metro_shelter_final,
       aes(x = `Report Period End`,
           y = `Canine other live outcome`,
           color = `Shelter Name`,
           group = `Shelter Name`)) +
  geom_line() +
  geom_point() +
  theme_minimal()

ggplot(metro_shelter_final,
       aes(x = `Report Period End`,
           y = `Feline other live outcome`,
           color = `Shelter Name`,
           group = `Shelter Name`)) +
  geom_line() +
  geom_point() +
  theme_minimal()


###Negative Outcomes###
##Died in care##
ggplot(metro_shelter_final,
       aes(x = `Report Period End`,
           y = `Canine died in care`,
           color = `Shelter Name`,
           group = `Shelter Name`)) +
  geom_line() +
  geom_point() +
  theme_minimal()

ggplot(metro_shelter_final,
       aes(x = `Report Period End`,
           y = `Feline died in care`,
           color = `Shelter Name`,
           group = `Shelter Name`)) +
  geom_line() +
  geom_point() +
  theme_minimal()

##Lost in care##
ggplot(metro_shelter_final,
       aes(x = `Report Period End`,
           y = `Canine lost in care`,
           color = `Shelter Name`,
           group = `Shelter Name`)) +
  geom_line() +
  geom_point() +
  theme_minimal()

ggplot(metro_shelter_final,
       aes(x = `Report Period End`,
           y = `Feline lost in care`,
           color = `Shelter Name`,
           group = `Shelter Name`)) +
  geom_line() +
  geom_point() +
  theme_minimal()


##Shelter euthanasia##
ggplot(metro_shelter_final,
       aes(x = `Report Period End`,
           y = `Canine shelter euthanasia`,
           color = `Shelter Name`,
           group = `Shelter Name`)) +
  geom_line() +
  geom_point() +
  theme_minimal()

ggplot(metro_shelter_final,
       aes(x = `Report Period End`,
           y = `Feline shelter euthanasia`,
           color = `Shelter Name`,
           group = `Shelter Name`)) +
  geom_line() +
  geom_point() +
  theme_minimal()

##Owner intended euthanasia##
ggplot(metro_shelter_final,
       aes(x = `Report Period End`,
           y = `Canine owner intended euthanasia`,
           color = `Shelter Name`,
           group = `Shelter Name`)) +
  geom_line() +
  geom_point() +
  theme_minimal()

ggplot(metro_shelter_final,
       aes(x = `Report Period End`,
           y = `Feline owner intended euthanasia`,
           color = `Shelter Name`,
           group = `Shelter Name`)) +
  geom_line() +
  geom_point() +
  theme_minimal()

####Histograms####
###Starting Numbers###
hist(metro_shelter_final$`Canine starting animal count`)
hist(metro_shelter_final$`Feline starting animal count`)
###Positive###
hist(metro_shelter_final$`Canine adoption`)
hist(metro_shelter_final$`Feline adoption`)
hist(metro_shelter_final$`Canine returned to owner`)
hist(metro_shelter_final$`Feline returned to owner`)
hist(metro_shelter_final$`Canine transferred to another agency`)
hist(metro_shelter_final$`Feline transferred to another agency`)
hist(metro_shelter_final$`Canine returned to field`)
hist(metro_shelter_final$`Feline returned to field`)
hist(metro_shelter_final$`Canine other live outcome`)
hist(metro_shelter_final$`Feline other live outcome`)
###Negative###
hist(metro_shelter_final$`Canine died in care`)
hist(metro_shelter_final$`Feline died in care`)
hist(metro_shelter_final$`Canine lost in care`)
hist(metro_shelter_final$`Feline lost in care`)
hist(metro_shelter_final$`Canine shelter euthanasia`)
hist(metro_shelter_final$`Feline shelter euthanasia`)
hist(metro_shelter_final$`Canine owner intended euthanasia`)
hist(metro_shelter_final$`Canine owner intended euthanasia`)
hist(metro_shelter_final$`Feline owner intended euthanasia`)

###Intake###
hist(metro_shelter_final$`Canine stray at large`)
hist(metro_shelter_final$`Feline stray at large`)
hist(metro_shelter_final$`Canine relinquished by owner`)
hist(metro_shelter_final$`Feline relinquished by owner`)
hist(metro_shelter_final$`Canine intake owner intended euthanasia`)
hist(metro_shelter_final$`Feline intake owner intended euthanasia`)
hist(metro_shelter_final$`Canine transferred in from agency`)
hist(metro_shelter_final$`Feline transferred in from agency`)
hist(metro_shelter_final$`Canine other intakes`)
hist(metro_shelter_final$`Feline other intakes`)





#### Correlations 

library(corrplot)

# Identify variables with zero standard deviation
metro_shelter_final %>%
  select(where(is.numeric)) %>%
  summarise(across(everything(), ~ sd(.x, na.rm = TRUE))) %>%
  select(where(~ any(.x == 0, na.rm = TRUE)))

# Create correlation dataset
corr_data <- metro_shelter_final %>%
  select(where(is.numeric)) %>%
  select(-Shelter_Label) %>%
  select(where(~ isTRUE(sd(.x, na.rm = TRUE) > 0)))

# Calculate correlation matrix
corr_matrix <- cor(
  corr_data,
  use = "pairwise.complete.obs"
)

# Display correlation plot
corrplot(
  corr_matrix,
  method = "color",
  type = "upper",
  tl.cex = 0.6
)

# View correlation values
View(round(corr_matrix, 3))

# Review dataset summary
summary(metro_shelter_final)



###Comparing between dogs and cats###
##Species Counts- starting animal count##
species_counts <- metro_shelter_final %>%
  summarise(
    Canine = sum(`Canine starting animal count`, na.rm = TRUE),
    Feline = sum(`Feline starting animal count`, na.rm = TRUE)
  )

View(species_counts)

##Intake types between species##
library(tidyr)

intake_counts <- metro_shelter_final %>%
  select(
    `Canine stray at large`,
    `Feline stray at large`,
    `Canine relinquished by owner`,
    `Feline relinquished by owner`,
    `Canine transferred in from agency`,
    `Feline transferred in from agency`,
    `Canine other intakes`,
    `Feline other intakes`
  ) %>%
  pivot_longer(
    cols = everything(),
    names_to = c("Species", "Intake_Type"),
    names_pattern = "(Canine|Feline) (.*)",
    values_to = "Count"
  )

intake_summary <- intake_counts %>%
  group_by(Species, Intake_Type) %>%
  summarise(
    Total = sum(Count, na.rm = TRUE),
    .groups = "drop"
  )

View(intake_summary)

ggplot(intake_summary,
       aes(x = Intake_Type, y = Total, fill = Species)) +
  geom_col(position = "dodge") +
  coord_flip() +
  theme_minimal() +
  labs(title = "Intake Types by Species",
       x = "Intake Type",
       y = "Total Intake Count")

##Outcomes by Species##
outcome_counts <- metro_shelter_final %>%
  select(matches("^(Canine|Feline).*adoption|^(Canine|Feline).*returned|^(Canine|Feline).*transferred|^(Canine|Feline).*died|^(Canine|Feline).*lost|^(Canine|Feline).*euthanasia|^(Canine|Feline).*outcome|^(Canine|Feline)")) %>%
  select(-contains(c("intake", "transferred in from agency", "starting animal count", "relinquished by owner", "stray at large")))%>%
  pivot_longer(
    cols = everything(),
    names_to = c("Species", "Outcome_Type"),
    names_pattern = "(Canine|Feline) (.*)",
    values_to = "Count"
  )

outcome_summary <- outcome_counts %>%
  group_by(Species, Outcome_Type) %>%
  summarise(
    Total = sum(Count, na.rm = TRUE),
    .groups = "drop"
  )

View(outcome_summary)

ggplot(outcome_summary,
       aes(x = Outcome_Type, y = Total, fill = Species)) +
  geom_col(position = "dodge") +
  coord_flip() +
  theme_minimal() +
  labs(title = "Outcome Types by Species",
       x = "Outcome Type",
       y = "Total Outcome Count")





# Create positive and negative outcome dataset
shelter_outcomes <- metro_shelter_final %>%
  select(
    `Report Period Start`,
    `Shelter Name`,
    County,
    `Canine adoption`,
    `Feline adoption`,
    `Canine returned to owner`,
    `Feline returned to owner`,
    `Canine transferred to another agency`,
    `Feline transferred to another agency`,
    `Canine returned to field`,
    `Feline returned to field`,
    `Canine other live outcome`,
    `Feline other live outcome`,
    `Canine died in care`,
    `Feline died in care`,
    `Canine lost in care`,
    `Feline lost in care`,
    `Canine shelter euthanasia`,
    `Feline shelter euthanasia`,
    `Canine owner intended euthanasia`,
    `Feline owner intended euthanasia`
  ) %>%
  pivot_longer(
    cols = -c(`Report Period Start`, `Shelter Name`, County),
    names_to = c("Species", "Outcome_Type"),
    names_pattern = "(Canine|Feline) (.*)",
    values_to = "Count"
  )




#Outcome by Positive and Negative, shelter and species
shelter_outcomes <- shelter_outcomes %>%
  mutate(
    Outcome_Category = case_when(
      Outcome_Type %in% c(
        "returned to owner",
        "adoption",
        "transferred to another agency",
        "returned to field",
        "other live outcome"
      ) ~ "Positive",
      
      Outcome_Type %in% c(
        "died in care",
        "lost in care",
        "owner intended euthanasia",
        "shelter euthanasia"
      ) ~ "Negative",
      
      TRUE ~ NA_character_
    )
  )

unique(shelter_outcomes$Outcome_Type)



shelter_outcome_category <- shelter_outcomes %>%
  group_by(`Shelter Name`, Species, Outcome_Category) %>%
  summarise(
    Total = sum(Count, na.rm = TRUE),
    .groups = "drop"
  )

View(shelter_outcome_category)

ggplot(shelter_outcome_category,
       aes(x = `Shelter Name`, y = Total,
           fill = Outcome_Category)) +
  geom_col(position = "dodge") +
  facet_wrap(~ Species) +
  coord_flip() +
  theme_minimal() +
  labs(title = "Positive and Negative Outcomes by Shelter",
       x = "Shelter",
       y = "Total Outcomes",
       fill = "Outcome Category")

ggplot(shelter_outcome_category,
       aes(x = `Shelter Name`, y = Total,
           fill = Outcome_Category)) +
  geom_col(position = "fill") +
  facet_wrap(~ Species) +
  coord_flip() +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_manual(values = c("Positive" = "seagreen3",
                               "Negative" = "red2")) +
  theme_minimal() +
  labs(title = "Outcome Proportions by Shelter and Species",
       x = "Shelter",
       y = "Percentage of Outcomes",
       fill = "Outcome Category")

species_outcomes <- shelter_outcome_category %>%
  group_by(Species, Outcome_Category) %>%
  summarise(
    Total = sum(Total),
    .groups = "drop"
  ) %>%
  group_by(Species) %>%
  mutate(Percentage = 100 * Total / sum(Total)) %>%
  ungroup()

View(species_outcomes)


##################################Models######################################
###PCA###
# Check for missing values
which(is.na(metro_shelter_final)) #no missing

# Prepare Data for pca (only numerical values)
pca_data <- metro_shelter_final %>%
  select(where(is.numeric))


# Check the dimensions and variable names
dim(pca_data)
names(pca_data)

# Check standard deviations to identify constant variables
sapply(pca_data, sd, na.rm = TRUE)

# Remove variables with zero or undefined standard deviation
pca_data <- pca_data %>%
  select(where(~ {
    variable_sd <- sd(.x, na.rm = TRUE)
    !is.na(variable_sd) && variable_sd > 0
  }))


# Check updated dimensions
dim(pca_data)
# Check number of variables remaining
ncol(pca_data)

# Check for any remaining missing values
colSums(is.na(pca_data))

# Run PCA
my.pca = prcomp(pca_data, center = T, scale = T)

# Examine PCA results
str(my.pca)

# sdev --> square-root of eigenvalues
# rotation --> eigenvectors (directions of principal components)
# x --> scores (projections of observations onto principal components)

# Examine centering and scaling
my.pca$center
my.pca$scale



# SCREE PLOT
  
plot(my.pca) # 2 main components (1st explains 37.1% variance and the 2nd explains 12%)
#elbows at the 2nd component.
factoextra::fviz_eig(my.pca, addlabels = TRUE) #nice ggplot based shortcut 
summary(my.pca) 

## How this relates to eigenvalues 
eigenvalues = my.pca$sdev^2 
eigenvalues # eigenvalues tell you how important each component is 
#In this case, first component is 10.375 while the second is 3.371. Component 1 
#is the most in important of the group followed by the 2nd.
var.explained = eigenvalues / sum(eigenvalues)
var.explained #first two components explains roughly 37% + 12% = 49% data 


# Calculate cumulative variance explained
cumulative_variance <- cumsum(var.explained)
cumulative_variance

# View the first 10 components
data.frame(
  PC = paste0("PC", 1:10),
  Variance_Explained = var.explained[1:10],
  Cumulative_Variance = cumulative_variance[1:10]
)






# Interpreting PCs  
factoextra::fviz_pca_var(my.pca, repel = T, labelsize = 2.5, ) # correlation circle
factoextra::fviz_pca_var(
  my.pca,
  repel = TRUE,
  labelsize = 3,
  col.var = "contrib",
  gradient.cols = c("steelblue", "orange", "red")
)
# Note: this plot depicts the correlation of your variables with the principal coordinates
#Canine Adoption
cor(metro_shelter_final$`Canine adoption`, my.pca$x[,1]) 
cor(metro_shelter_final$`Canine adoption`, my.pca$x[,2]) 



# Second Principal Component
factoextra::fviz_pca_var(my.pca, repel = T) #y-axis on correlation circle 



# Correlations between variables and PC2
pc2_correlations <- my.pca$rotation[,2]

# Sort from strongest positive to strongest negative
sort(pc2_correlations, decreasing = TRUE)




# Scores and Bi-plot  

scores = my.pca$x # scores (projections of data onto principal components)
dim(scores) #same dimensions as as original data
head(scores)

# Scores of first two PCs
df.pca = data.frame(scores) %>%
  dplyr::select(PC1, PC2, PC3, PC4, PC5, PC6, PC7, PC8, PC9)%>%
  mutate(Shelter = metro_shelter_final$`Shelter Name`)# you could train a model on these 
head(df.pca) 
# Scores for the first 9 principal components,
# with shelter names retained for identification


# BI-PLOT 
# Bi-plots simply depict PCA scores (usually the first TWO PCs)
bi.data = data.frame(my.pca$x, Shelter = metro_shelter_final$`Shelter Name`) #scores and Species labels


# Basic bi-plot
bi.plot0 = ggplot() +
  geom_point(data = bi.data, aes(x = PC1, y = PC2)) +
  geom_vline(aes(xintercept = 0), lty = "dashed") +
  geom_hline(aes(yintercept = 0), lty = "dashed") +
  ggtitle("Bi-Plot of Metro Atlanta Animal Shelter Data")
bi.plot0 # a lot of people use cluster analysis on bi-plots

# Color by shelter 
bi.plot = ggplot() +
  geom_point(data = bi.data, aes(x = PC1, y = PC2, color = Shelter)) +
  geom_vline(aes(xintercept = 0), lty = "dashed") +
  geom_hline(aes(yintercept = 0), lty = "dashed") +
  ggtitle("Bi-Plot of Metro Atlanta Animal Shelter Data") 
bi.plot 

# Better axis labels
bi.plot.pretty = bi.plot +
  xlab(paste("PC1 (", round(var.explained[1],3) * 100, "%)", sep = "")) +
  ylab(paste("PC2 (", round(var.explained[2],3) * 100, "%)", sep = ""))
bi.plot.pretty


# Bi-plots by default have the first PCs as x and y axis (can use other PCs)
# Points are data in these coordinates (Scores)
# Scores can help reveal patterns in data 
# e.g.) PC1 (i.e., size) separates species (inter-species variation)
# e.g.) PC2 looks like variation within species (intra-species) ... may indicate maturity of flower? 
# A lot of people do clustering analysis on Bi-Plots/PCA scores instead of original data 


# Add Loading vectors to bi-plot 
# Loadings = square-root of eigenvalue * PC --> association & "importance"
eigenvectors = my.pca$rotation

pc1 = eigenvectors[,1] 
loadings1 = my.pca$sdev[1] * pc1
loadings1

pc2 = eigenvectors[,2] 
loadings2 = my.pca$sdev[2] * pc2
loadings2



bi.plot.loadings = bi.plot.pretty +
  geom_segment(aes(x = 0, y = 0, xend = loadings1, yend = loadings2),
               arrow = arrow(length = unit(0.2, "cm"), type = "closed"),
               color = "black")
bi.plot.loadings


library(ggrepel)
# scale the loadings and label them to make look cleaner
multiplier <- max(abs(my.pca$x))

loadings1.scaled <- loadings1 * multiplier
loadings2.scaled <- loadings2 * multiplier

loadings.labels <- rownames(my.pca$rotation)

# Add loading arrows and labels
bi.plot.loadings.scaled <- bi.plot.pretty +
  geom_segment(
    aes(x = 0, y = 0,
        xend = loadings1.scaled,
        yend = loadings2.scaled),
    arrow = arrow(length = unit(0.2, "cm")),
    color = "black"
  ) +
  geom_text(
    aes(x = loadings1.scaled,
        y = loadings2.scaled,
        label = loadings.labels),
    size = 2.5,
    check_overlap = TRUE
  )

print(bi.plot.loadings.scaled)






# PCA-based clustering
# Prepare PCA Scores

# Extract PCA scores
scores <- my.pca$x

# Create data frame using first two principal components
df.pca <- data.frame(
  PC1 = scores[,1],
  PC2 = scores[,2],
  Shelter = metro_shelter_final$`Shelter Name`,
  Report_Month = metro_shelter_final$`Report Period Start`
)

# View the first six observations
head(df.pca)

# Check dimensions
dim(df.pca)

# Check for missing values
colSums(is.na(df.pca))

# Check number of observations per shelter
table(df.pca$Shelter)



# K-Means Clustering 

# Use scores from first two principal components
df.pca.cluster <- df.pca %>%
  select(PC1, PC2)

# View the data
head(df.pca.cluster)

# Check for missing values
colSums(is.na(df.pca.cluster))

# Perform K-means clustering
set.seed(2)

km5 <- kmeans(
  x = df.pca.cluster,
  centers = 5,
  nstart = 10
)

# Examine clustering results
str(km5)

# View the number of observations in each cluster
table(km5$cluster)



# Add cluster assignments to PCA data

# Add the cluster number to each observation
df.pca$Cluster <- as.factor(km5$cluster)

# View the first six observations
head(df.pca)

# Count observations in each cluster
table(df.pca$Cluster)


### Plot PCA-based clusters

ggplot(df.pca, aes(x = PC1, y = PC2, color = Cluster)) +
  geom_point(size = 2, alpha = 0.7) +
  labs(
    title = "K-Means Clustering Based on PCA Scores",
    subtitle = "Five clusters using the first two principal components",
    x = "Principal Component 1",
    y = "Principal Component 2",
    color = "Cluster"
  ) +
  theme_minimal()




### Examine K-means cluster centers

# View the center of each cluster
km5$centers


library(factoextra)
# Plot the cluster centers
fviz_cluster(km5, data = df.pca.cluster,
             geom = "point",
             ellipse.type = "convex",
             ggtheme = theme_minimal())


### Examine observations in Cluster 4

df.pca %>%
  filter(Cluster == 4) %>%
  arrange(Shelter, Report_Month)




### Elbow Method
#help us determine whether five clusters is reasonable or whether a smaller number would work better

# Calculate total within-cluster sum of squares
wss <- numeric(20)

for (k in 1:20) {
  set.seed(2)
  
  km <- kmeans(
    df.pca.cluster,
    centers = k,
    nstart = 10
  )
  
  wss[k] <- km$tot.withinss
}

# Plot the elbow graph
plot(
  1:20,
  wss,
  type = "b",
  pch = 19,
  xaxt = "n",
  xlab = "Number of Clusters (K)",
  ylab = "Total Within-Cluster Sum of Squares",
  main = "Elbow Method for PCA-Based Clustering"
)

# Show every integer from 1 to 20 on the x-axis
axis(1, at = 1:20, labels = 1:20)




# Average Silhouette Width Method 

library(cluster)

asw <- numeric(19)

for (k in 2:20) {
  set.seed(2)
  
  km <- kmeans(
    df.pca.cluster,
    centers = k,
    nstart = 10
  )
  
  sil <- silhouette(km$cluster, dist(df.pca.cluster))
  
  asw[k - 1] <- mean(sil[, 3])
}

# Plot average silhouette width
plot(
  2:20,
  asw,
  type = "b",
  pch = 19,
  xaxt = "n",
  xlab = "Number of Clusters (K)",
  ylab = "Average Silhouette Width",
  main = "Average Silhouette Width for PCA-Based Clustering"
)

axis(1, at = 2:20, labels = 2:20)



# Elbow method: The improvement in WSS starts slowing down around three clusters.
#Silhouette method: Three clusters appear to provide the strongest separation and grouping among the solutions you tested.



#verify the actual numerical silhouette values before writing that K = 3 is definitively best

data.frame(
  Clusters = 2:20,
  Average_Silhouette_Width = asw
)


# Final PCA-Based K-Means Clustering (3 Clusters)
set.seed(2)

km3 <- kmeans(
  df.pca.cluster,
  centers = 3,
  nstart = 10
)

# View cluster sizes
table(km3$cluster)

# View cluster centers
km3$centers


# Add the 3-cluster assignments to the PCA data
df.pca$Cluster3 <- as.factor(km3$cluster)

# View the first six observations
head(df.pca)

##Plot 3 clusters
fviz_cluster(km3, data = df.pca.cluster,
             geom = "point",
             ellipse.type = "convex",
             ggtheme = theme_minimal())



#Identify which shelters fall into each cluster
### Examine cluster membership by shelter
#whether the clusters represent particular shelters, particular reporting months, or a mixture

df.pca %>%
  count(Shelter, Cluster3) %>%
  arrange(Cluster3, Shelter)


#DeKalb and Fulton are assigned to Cluster 1 for all 24 months.
#College Park, Clayton, Douglas, Fayette, Forsyth, and Rockdale are assigned to Cluster 3 for all available months.
#Cherokee and Henry are primarily in Cluster 2.
#Cobb is almost entirely in Cluster 1.
#Gwinnett is split between Clusters 1 and 3.
#This suggests that the PCA clustering is identifying recurring differences in the numeric reporting patterns among shelters.
#These clusters describe similarity in the original activity variables represented by PC1 and PC2. They do not necessarily indicate better or worse animal outcomes.



# Examine the monthly pattern
### Examine cluster membership by reporting month

df.pca %>%
  count(Report_Month, Cluster3) %>%
  arrange(Report_Month, Cluster3)

#What the monthly results tell us
#Cluster 1: Usually contains 3–4 monthly shelter reports
#Cluster 2: Usually contains 1–2 monthly shelter reports.
#Cluster 3: Usually contains 6–9 monthly shelter reports
#There is no obvious month where the entire dataset shifts dramatically from one cluster to another.
#This suggests the PCA clustering is primarily capturing persistent differences among shelters rather than a single time-related change.




# Species and Outcome-based clustering  

# Create outcome totals for each species

metro_shelter_outcomes <- metro_shelter_final %>%
  mutate(
    # Canine outcomes
    Canine_Positive = `Canine adoption` +
      `Canine returned to owner` +
      `Canine transferred to another agency` +
      `Canine returned to field` +
      `Canine other live outcome`,
    
    Canine_Negative = `Canine died in care` +
      `Canine shelter euthanasia` +
      `Canine owner intended euthanasia`,
    
    Canine_Unknown = `Canine lost in care`,
    
    # Feline outcomes
    Feline_Positive = `Feline adoption` +
      `Feline returned to owner` +
      `Feline transferred to another agency` +
      `Feline returned to field` +
      `Feline other live outcome`,
    
    Feline_Negative = `Feline died in care` +
      `Feline shelter euthanasia` +
      `Feline owner intended euthanasia`,
    
    Feline_Unknown = `Feline lost in care`
  )


# View the new outcome variables
metro_shelter_outcomes %>%
  select(
    `Shelter Name`,
    County,
    Canine_Positive,
    Canine_Negative,
    Canine_Unknown,
    Feline_Positive,
    Feline_Negative,
    Feline_Unknown
  ) %>%
  head(10)



# Check outcome totals for missing values
metro_shelter_outcomes %>%
  summarise(
    across(
      c(Canine_Positive, Canine_Negative, Canine_Unknown,
        Feline_Positive, Feline_Negative, Feline_Unknown),
      ~ sum(is.na(.))
    )
  )


# confirm all 6 outcome totals

metro_shelter_outcomes %>%
  summarise(
    across(
      c(Canine_Positive, Canine_Negative, Canine_Unknown,
        Feline_Positive, Feline_Negative, Feline_Unknown),
      ~ sum(is.na(.))
    )
  ) %>%
  print(width = Inf)

#Check the actual outcome totals
metro_shelter_outcomes %>%
  summarise(
    across(
      c(Canine_Positive, Canine_Negative, Canine_Unknown,
        Feline_Positive, Feline_Negative, Feline_Unknown),
      sum
    )
  ) %>%
  print(width = Inf)


# Both species have substantially more positive live outcomes than negative outcomes.
# Lost-in-care counts are very small compared with the other categories.
# These are totals across all reporting months and shelters, not the number of unique animals.



#calculate the outcome proportions
metro_shelter_proportions <- metro_shelter_outcomes %>%
  mutate(
    # Total recorded outcomes by species
    Canine_Total = Canine_Positive +
      Canine_Negative + Canine_Unknown,
    
    Feline_Total = Feline_Positive +
      Feline_Negative + Feline_Unknown,
    
    # Canine outcome proportions
    Canine_Positive_Prop = Canine_Positive / Canine_Total,
    Canine_Negative_Prop = Canine_Negative / Canine_Total,
    Canine_Unknown_Prop = Canine_Unknown / Canine_Total,
    
    # Feline outcome proportions
    Feline_Positive_Prop = ifelse(Feline_Total > 0,
                                  Feline_Positive / Feline_Total, NA),
    Feline_Negative_Prop = ifelse(Feline_Total > 0,
                                  Feline_Negative / Feline_Total, NA),
    Feline_Unknown_Prop = ifelse(Feline_Total > 0,
                                 Feline_Unknown / Feline_Total, NA)
)

metro_shelter_proportions %>%
  summarise(
    Canine_Zero_Total = sum(Canine_Total == 0),
    Feline_Zero_Total = sum(Feline_Total == 0)
  )


metro_shelter_proportions %>%
  summarise(
    Canine_Missing = sum(is.na(Canine_Positive_Prop)),
    Feline_Missing = sum(is.na(Feline_Positive_Prop))
  )


# Inspect 11 feline reports
metro_shelter_proportions %>%
  filter(Feline_Total == 0) %>%
  select(
    `Shelter Name`,
    County,
    `Report Period Start`,
    Feline_Positive,
    Feline_Negative,
    Feline_Unknown,
    Feline_Total
  )




# Aggregate Canine Outcomes by Shelter 
canine_shelter_summary <- metro_shelter_proportions %>%
  group_by(`Shelter Name`, County) %>%
  summarise(
    Canine_Positive = sum(Canine_Positive),
    Canine_Negative = sum(Canine_Negative),
    Canine_Unknown = sum(Canine_Unknown),
    Canine_Total = sum(Canine_Total),
    .groups = "drop"
  ) %>%
  mutate(
    Canine_Positive_Prop = Canine_Positive / Canine_Total,
    Canine_Negative_Prop = Canine_Negative / Canine_Total,
    Canine_Unknown_Prop = Canine_Unknown / Canine_Total
  )
canine_shelter_summary


# Inspect actual proportions
canine_shelter_summary %>%
  select(
    `Shelter Name`,
    County,
    Canine_Total,
    Canine_Positive_Prop,
    Canine_Negative_Prop,
    Canine_Unknown_Prop
  ) %>%
  print(width = Inf)


#A few important patterns are already visible
#Henry County: 56.1% positive outcomes and 43.9% negative outcomes. This is the highest negative-outcome proportion among the 12 shelters.
#College Park: 99.7% positive and 0.34% negative. However, it has only 292 recorded canine outcomes, much fewer than most other shelters.
#Cherokee and Douglas: Both have relatively high negative proportions, around 23.5% and 23.8%.
#Fayette and Forsyth: Both have approximately 96% positive outcomes.



# Aggregate Feline outcomes by shelter  

feline_shelter_summary <- metro_shelter_proportions %>%
  group_by(`Shelter Name`, County) %>%
  summarise(
    Feline_Positive = sum(Feline_Positive),
    Feline_Negative = sum(Feline_Negative),
    Feline_Unknown = sum(Feline_Unknown),
    Feline_Total = sum(Feline_Total),
    .groups = "drop"
  ) %>%
  mutate(
    Feline_Positive_Prop = Feline_Positive / Feline_Total,
    Feline_Negative_Prop = Feline_Negative / Feline_Total,
    Feline_Unknown_Prop = Feline_Unknown / Feline_Total
  )


# Check the results
feline_shelter_summary %>%
  select(
    `Shelter Name`,
    County,
    Feline_Total,
    Feline_Positive_Prop,
    Feline_Negative_Prop,
    Feline_Unknown_Prop
  ) %>%
  print(width = Inf)


#A few observations
#Henry County again has the highest negative proportion: 47.4%.
#Fayette County has the highest positive proportion: 95.4%.
#Cherokee County also has a relatively high negative proportion: 24.6%.
#College Park has only 28 recorded feline outcomes. Its percentages should be interpreted very cautiously.
#Rockdale has 157 feline outcomes, also considerably fewer than most shelters.


# Check that outcome proportions add to 1

canine_shelter_summary %>%
  mutate(
    Prop_Sum = Canine_Positive_Prop +
      Canine_Negative_Prop +
      Canine_Unknown_Prop
  ) %>%
  select(`Shelter Name`, Prop_Sum)

feline_shelter_summary %>%
  mutate(
    Prop_Sum = Feline_Positive_Prop +
      Feline_Negative_Prop +
      Feline_Unknown_Prop
  ) %>%
  select(`Shelter Name`, Prop_Sum)




#Canine Clustering

canine_cluster_data <- canine_shelter_summary %>%
  select(
    `Shelter Name`,
    County,
    Canine_Positive_Prop,
    Canine_Negative_Prop
  )
canine_cluster_data


# Since negative proportions are almost mirror images of each other.
#clustering on the negative outcome proportion alone
#Prepare the numeric clustering data
# Keep the negative outcome proportion for clustering

canine_cluster_numeric <- canine_cluster_data %>%
  select(Canine_Negative_Prop)

# Standardize the variable

canine_cluster_scaled <- scale(canine_cluster_numeric)

# Check scaled data

summary(canine_cluster_scaled)



# Elbow Method Canone Clustering 
wss_canine <- numeric(6)

set.seed(2)

for (k in 1:6) {
  km <- kmeans(
    canine_cluster_scaled,
    centers = k,
    nstart = 10
  )
  
  wss_canine[k] <- km$tot.withinss
}

# Plot the elbow method

plot(
  1:6,
  wss_canine,
  type = "b",
  pch = 19,
  xlab = "Number of Clusters (K)",
  ylab = "Total Within-Cluster Sum of Squares",
  main = "Elbow Method - Canine Outcomes",
  xaxt = "n"
)

axis(1, at = 1:6, labels = 1:6)


# Silhouette method Canine Clustering
library(cluster)

asw_canine <- numeric(5)

for (k in 2:6) {
  set.seed(2)
  
  km <- kmeans(
    canine_cluster_scaled,
    centers = k,
    nstart = 10
  )
  
  sil <- silhouette(
    km$cluster,
    dist(canine_cluster_scaled)
  )
  
  asw_canine[k - 1] <- mean(sil[, 3])
}

# View silhouette results

data.frame(
  Clusters = 2:6,
  Average_Silhouette = asw_canine
)




#Final Canine Clustering

set.seed(2)

km_canine <- kmeans(
  canine_cluster_scaled,
  centers = 3,
  nstart = 10
)

# View the number of shelters in each cluster
km_canine$size


# Add cluster assignments to the shelter information
canine_cluster_results <- canine_cluster_data %>%
  mutate(
    Cluster = as.factor(km_canine$cluster)
  )

# View which shelters belong to each cluster
canine_cluster_results %>%
  arrange(Cluster, Canine_Negative_Prop)


# Display shelter cluster assignments and outcome proportions
canine_cluster_results %>%
  select(
    `Shelter Name`,
    County,
    Cluster,
    Canine_Positive_Prop,
    Canine_Negative_Prop
  ) %>%
  arrange(Cluster, Canine_Negative_Prop) %>%
  print(n = 12, width = Inf)


#Cluster 1: Eight shelters with relatively low canine negative-outcome proportions.
#Cluster 2: Cobb, Cherokee, and Douglas, with moderately higher negative-outcome proportions.
#Cluster 3: Henry County Animal Control/Shelter, with the highest negative-outcome proportion at 43.9%.


# Calculate the average proportions within each cluster
# Canine Cluster Summary 
canine_cluster_results %>%
  group_by(Cluster) %>%
  summarise(
    Number_of_Shelters = n(),
    Mean_Positive_Prop = mean(Canine_Positive_Prop),
    Mean_Negative_Prop = mean(Canine_Negative_Prop),
    .groups = "drop"
  )

canine_cluster_results %>%
  group_by(Cluster) %>%
  summarise(
    Number_of_Shelters = n(),
    Mean_Positive_Prop = mean(Canine_Positive_Prop),
    Mean_Negative_Prop = mean(Canine_Negative_Prop),
    .groups = "drop"
  ) %>%
  print(n = Inf, width = Inf)



# Feline Clustering

feline_cluster_data <- feline_shelter_summary %>%
  select(
    `Shelter Name`,
    County,
    Feline_Positive_Prop,
    Feline_Negative_Prop
  )

dim(feline_cluster_data)



# Scale Feline Clustering Data 

feline_cluster_numeric <- feline_cluster_data %>%
  select(Feline_Negative_Prop)

feline_cluster_scaled <- scale(feline_cluster_numeric)

summary(feline_cluster_scaled)



# Elbow Method Feline Clustering 
wss_feline <- numeric(6)

set.seed(2)

for (k in 1:6) {
  km <- kmeans(
    feline_cluster_scaled,
    centers = k,
    nstart = 10
  )
  
  wss_feline[k] <- km$tot.withinss
}

plot(
  1:6,
  wss_feline,
  type = "b",
  pch = 19,
  xlab = "Number of Clusters (K)",
  ylab = "Total Within-Cluster Sum of Squares",
  main = "Elbow Method - Feline Outcomes",
  xaxt = "n"
)

axis(1, at = 1:6, labels = 1:6)


# Silhouette Method for Feline Clustering 
library(cluster)

asw_feline <- numeric(5)

for (k in 2:6) {
  set.seed(2)
  
  km <- kmeans(
    feline_cluster_scaled,
    centers = k,
    nstart = 10
  )
  
  sil <- silhouette(
    km$cluster,
    dist(feline_cluster_scaled)
  )
  
  asw_feline[k - 1] <- mean(sil[, 3])
}

# View silhouette results

data.frame(
  Clusters = 2:6,
  Average_Silhouette = asw_feline
)


# Final Feline Clustering 
set.seed(2)

km_feline <- kmeans(
  feline_cluster_scaled,
  centers = 2,
  nstart = 10
)

# View the number of shelters in each cluster
km_feline$size


# Feline Cluster Results 

feline_cluster_results <- feline_cluster_data %>%
  mutate(
    Cluster = as.factor(km_feline$cluster)
  )

# View shelter assignments and outcome proportions
feline_cluster_results %>%
  select(
    `Shelter Name`,
    County,
    Cluster,
    Feline_Positive_Prop,
    Feline_Negative_Prop
  ) %>%
  arrange(Cluster, Feline_Negative_Prop) %>%
  print(n = 12, width = Inf)


#Cluster 1: Eleven shelters with lower feline negative-outcome proportions.
#Cluster 2: Henry County Animal Control/Shelter, with a 47.4% negative-outcome proportion.
#Henry County is distinctly separated from the other shelters for both species:
#Canine negative outcomes: 43.9%
# Feline negative outcomes: 47.4%


# Feline Cluster Summary 

feline_cluster_results %>%
  group_by(Cluster) %>%
  summarise(
    Number_of_Shelters = n(),
    Mean_Positive_Prop = mean(Feline_Positive_Prop),
    Mean_Negative_Prop = mean(Feline_Negative_Prop),
    .groups = "drop"
  ) %>%
  print(n = Inf, width = Inf)




# Combine Canine and Feline Clusters
shelter_cluster_comparison <- canine_cluster_results %>%
  select(
    `Shelter Name`,
    County,
    Canine_Cluster = Cluster
  ) %>%
  left_join(
    feline_cluster_results %>%
      select(
        `Shelter Name`,
        Feline_Cluster = Cluster
      ),
    by = "Shelter Name"
  )

# View both species' cluster assignments
shelter_cluster_comparison %>%
  arrange(Canine_Cluster, Feline_Cluster) %>%
  print(n = 12, width = Inf)

#Eight shelters fall into Cluster 1 for both species. These shelters generally have lower negative-outcome proportions for both dogs and cats.
#Cherokee, Cobb, and Douglas have higher canine negative-outcome proportions, but remain in the lower-negative feline cluster.
#Henry is separated into its own cluster for both species, with the highest negative-outcome proportions in each analysis.
#This is an interesting species difference: Cherokee, Cobb, and Douglas have a more concerning outcome pattern for dogs than for cats, relative to the other shelters.


#Final Canine vs Feline visualization 

library(tidyverse)

shelter_outcome_comparison <- canine_shelter_summary %>%
  select(
    `Shelter Name`,
    County,
    Canine_Negative_Prop
  ) %>%
  left_join(
    feline_shelter_summary %>%
      select(
        `Shelter Name`,
        Feline_Negative_Prop
      ),
    by = "Shelter Name"
  )

#reshape the data for graphing
shelter_outcome_long <- shelter_outcome_comparison %>%
  pivot_longer(
    cols = c(Canine_Negative_Prop, Feline_Negative_Prop),
    names_to = "Species",
    values_to = "Negative_Prop"
  ) %>%
  mutate(
    Species = recode(
      Species,
      Canine_Negative_Prop = "Canine",
      Feline_Negative_Prop = "Feline"
    )
  )


#Final outcome comparison graphs

ggplot(
  shelter_outcome_long,
  aes(
    x = Negative_Prop,
    y = reorder(`Shelter Name`, Negative_Prop),
    fill = Species
  )
) +
  geom_col(
    position = "dodge"
  ) +
  scale_x_continuous(
    labels = scales::percent_format(),
    limits = c(0, 0.55),
    breaks = seq(0, 0.5, by = 0.1)
  ) +
  labs(
    title = "Canine and Feline Negative Outcome Proportions by Shelter",
    x = "Negative Outcome Proportion",
    y = "Shelter",
    fill = "Species"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(
      hjust = 0.5,
      face = "bold"
    ),
    legend.position = "bottom"
  )
