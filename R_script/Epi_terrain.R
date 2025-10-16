pacman::p_load(here,
               rio,
               tidyverse,
               janitor,
               ggplot2,
               RColorBrewer,
               viridis,
               cowplot,
               ggpubr,
               gghighlight,
               rcartocolor,
               DT,
               skimr,
               viridis,
               kable,
               kableExtra,
               webshot2,
               forcats,
               readxl
) # load essential packages
temp_data <- import(here("Epi terrain", "Dataset_Cohort_52_temp_EN.xlsx"))
mob_data <- import(here("Epi terrain", "Dataset_Cohort_52_ED_EN.xlsx"))

# check structure of variables 
str(temp_data)
str(mob_data)
skim(mob_data)

temp_data <- temp_data %>%
  as.numeric(Max_Temp, Min_Temp, Mean_Temp)
temp_data$Max_Temp <- as.numeric(temp_data$Max_Temp)
temp_data$Min_Temp <- as.numeric(temp_data$Min_Temp)
temp_data$Mean_Temp <- as.numeric(temp_data$Mean_Temp)

# Round off temp values to 1 dp
temp_data <- temp_data %>%
  select(Min_Temp, Max_Temp, Mean_Temp) %>%
  round( , 1)

# rename some columns
mob_data <-  mob_data %>%
  rename(Complaint_cat = Complaint_classification,
         Complaint = ED.Presenting.Complaint.Name.CEDIS,
         age = Age.at.Admission,
         gender = Patient.Gender
         )
temp_data <-  temp_data %>%
  rename(unique_id = Station_ID
  ) %>%
  clean_names() # standardise column names

# reorder columns
temp_data <- temp_data %>%
  select(unique_id, date, community_name, min_temp, mean_temp, max_temp)
  temp

clean_names(mob_data)
names(mob_data)
mob_data <- mob_data %>%
  clean_names()
names(mob_data)

# redefine gender
mob_data <- mob_data %>%
  mutate(gender = 
           recode(gender, 'M' = "Male", 'F' = "Female")
  )

# drop missing values
mob_data <- mob_data %>%
  filter(!is.na(age),
         !is.na(gender),
         !is.na(complaint),
         !is.na(hosp_name),
         !is.na(complaint_cat),
         !is.na(unique_id)
  ) 

temp_data <- temp_data %>%
  filter(!is.na(min_temp),
         !is.na(mean_temp),
         !is.na(max_temp)
  ) 
# filter out age where invalid (eg. negative values)
mob_data <- mob_data[mob_data$age >= 0, ]

# inspecting and removing duplicate rows in a data set
nrow(unique(mob_data)) == nrow(mob_data) # returned False

nrow(unique(temp_data)) == nrow(temp_data) # returned False

# check and remove duplicated rows
nrow(mob_data) # first check number of rows
mob_data <- mob_data %>%
  distinct() # remove duplicates
nrow(mob_data) # crosscheck number of rows for deleted duplicated rows
nrow(temp_data) # first check number of rows
temp_data <- temp_data %>%
  distinct() # remove duplicates
nrow(temp_data) # crosscheck number of rows for deleted duplicated rows

# get age categories
mob_data <- mob_data %>% 
  mutate(
    age_cat = cut(age, 
                    breaks = c(-Inf, 4, 20, 35, 50, 65, Inf), # define breakpoints
                    labels = c("<5", "5-20", "21-35", "36-50", "51-65",
                               "65+") # define labels
    )) 
    mob_data <- mob_data %>%
      select(unique_id, date, hosp_name, complaint, complaint_cat,
             gender, age, age_cat)
    mob_data$date <- as.Date(mob_data$date)
    temp_data$date <- as.Date(temp_data$date)
    
# export clean data sets
export(mob_data, here("Epi terrain", "mob_data.xlsx"))
export(temp_data, here("Epi terrain", "temp_data.xlsx"))

# import cleaned datasets
temp_data <- import(here("Epi terrain", "temp_data.xlsx"))
mob_data <- import(here("Epi terrain", "mob_data.xlsx"))

# combine the two datasets
combined_data <- left_join(mob_data, temp_data,
                           by = c("unique_id", "date")
                         )
# inspect combined dataset
skim(combined_data)
names(combined_data)
str(combined_data)

# filter out rows where temperature data are missing
combined_data <- combined_data %>%
  filter(!is.na(min_temp),
         !is.na(mean_temp),
         !is.na(max_temp)
  ) # recheck with skim

# export combined dataset for future use
export(combined_data, here("Epi terrain", "combined_data.xlsx"))

# filter only heat related complaint
filtered_heat <- combined_data %>%
  filter(complaint_cat == "Effect of heat")

# export filtered heat dataset
export(filtered_heat, here("Epi terrain", "filtered_heat.xlsx"))

# visualize the distribution of age and mean temperature variables
ggplot(filtered_heat, aes(x= age)) +
  geom_histogram()

# remove extraneous age value
filtered_heat <- filtered_heat[filtered_heat$age <= 150, ] # verify dist

# generate summary statistics for gender
gen_filtered <- filtered_heat %>%
  rename(Hospital = hosp_name) %>%
  group_by(Hospital) %>%
  summarise(
    `Female, n (%)` = paste0(sum(gender == "Female"), 
                             " (", round(sum(gender == "Female") / n() * 100, 1), ")"),
    `Male, n (%)` = paste0(sum(gender == "Male"), 
                           " (", round(sum(gender == "Male") / n() * 100, 1), ")")
  )

# generate summary statistics for age categories
age_filtered <- filtered_heat %>%
  rename(Hospital = hosp_name) %>%
  group_by(Hospital) %>%
  summarise(
    `<5 years, n (%)` = paste0(sum(age_cat == "<5"), 
                             " (", round(sum(age_cat == "<5") / n() * 100, 1), ")"),
    `5-20 years, n (%)` = paste0(sum(age_cat == "5-20"), 
                           " (", round(sum(age_cat == "5-20") / n() * 100, 1), ")"),
    `21-35 years, n (%)` = paste0(sum(age_cat == "21-35"), 
                               " (", round(sum(age_cat == "21-35") / n() * 100, 1), ")"),
    `36-50 years, n (%)` = paste0(sum(age_cat == "36-50"), 
                               " (", round(sum(age_cat == "36-50") / n() * 100, 1), ")"),
    `51-65 years, n (%)` = paste0(sum(age_cat == "51-65"), 
                               " (", round(sum(age_cat == "51-65") / n() * 100, 1), ")"),
    `65+ years, n (%)` = paste0(sum(age_cat == "65+"), 
                               " (", round(sum(age_cat == "65+") / n() * 100, 1), ")")
  )

# create another table for gender
gen_hosp <- table(filtered_heat$hosp_name, filtered_heat$gender)
# get proportions by row, out of 100, 1 dp
pcnt_gen_hosp <- round(prop.table(gen_hosp, margin = 1) * 100, 1)
# combine to a full table
full_gen_hosp <- as.data.frame(cbind(
  n = rowSums(gen_hosp), 		# Sample size
  Female = round(pcnt_gen_hosp[, 1], 1), 	# No
  Male = round(pcnt_gen_hosp[, 2], 1), 	# Yes
  Hospital = c("Hospital A", "Hospital C", "Hospital D")
))

# full join the 2 tables gender tables and remove duplicate columns
join_gen <- full_join(gen_filtered, full_gen_hosp,
                      by = "Hospital"
)
join_gen <- join_gen %>%
  select(-Male, -Female) %>% # remove duplicate columns
  rename(Total = n)

# generate summary statistics for mean temperature
temp_hosp <- filtered_heat %>%
  rename(Hospital = hosp_name) %>%
  group_by(Hospital) %>%
  summarise(
    `Mean (SD)` = paste0(round(mean(mean_temp, na.rm = TRUE), 1), 
                         " (", round(sd(mean_temp, na.rm = TRUE), 1), ")"),
    Median = round(median(mean_temp, na.rm = TRUE), 1),
    `Min - Max` = paste(round(min(mean_temp, na.rm = TRUE), 1), 
                        round(max(mean_temp, na.rm = TRUE), 1), sep = " - ")
  )

# get admissions summary
admissions <- filtered_heat %>%
  group_by(hosp_name, gender, age_cat, date) %>%
  summarise(n_admissions = n(),
            mean_temp = mean(mean_temp, na.rm = TRUE)
            ) %>%
  select(date, hosp_name, n_admissions, gender, age_cat, mean_temp) %>%
  mutate(month = month(date, label = TRUE, abbr = FALSE)) %>%
  mutate(week = isoweek(date)) # weeks

# export admissions
export(admissions, here("Epi terrain", "admissions.xlsx"))


# do trend analysis

# box plot of temperature per hospital
boxplot <- ggplot(admissions, aes(x = hosp_name, y = mean_temp)) +
  geom_boxplot(fill = "turquoise", color = "black") +
  labs(x = "Hospital",
       y = "Mean temperature (deg. Celcius)",
       title = "Fig. 1: Boxplot showing the mean temperature under hospital admissions") +
  theme(plot.title = element_text(size = 11),
        axis.title = element_text(size = 10),
        legend.text = element_text(size = 10)
  )
ggsave("boxplot.png", path = here("Epi terrain"))

# scatter plot number of admissions and the impact of temperatur
scatter <- ggplot(admissions, aes(x = n_admissions, y = mean_temp, color = mean_temp)) +
  geom_point() +
  scale_color_gradient(low = "blue", high = "red") +
  labs(
    title = "Fig. 2: Scatter plot of temperature versus admissions",
    y = "Temperature (deg. Celcius)",
    x = "Number of admissions",
    color = "Temperature",
  ) +
  theme(plot.title = element_text(size = 11),
        axis.title = element_text(size = 10),
        legend.text = element_text(size = 10)
  )
scatter
ggsave("scatter.png", path = here("Epi terrain"))

# scatter plot: period when admissions were high and the influence of temp
scatter_2 <- ggplot(admissions, aes(x = week, y = n_admissions, color = mean_temp)) +
  geom_point() +
  scale_color_gradient(low = "blue", high = "red") +
  labs(
    title = "Fig. 3: Scatter plot of admissions versus week on sequential temperature scale",
    y = "Number of admissions",
    x = "Week",
    color = "Temperature",
  ) +
  theme(plot.title = element_text(size = 11),
        axis.title = element_text(size = 10),
        legend.text = element_text(size = 10)
  )
scatter_2

ggsave("scatter_2.png", path = here("Epi terrain"))


