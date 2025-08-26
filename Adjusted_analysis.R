library(ggplot2)
library(lubridate)
library(stringr)
library(purrr)
library(knitr)
library(patchwork)
library(dplyr)
library(readr)
library(scales)
library(rjags)
library(coda)

### loading the dataset #####
#----------------------------
data <- read.csv("C:/Users/Agnes/Documents/Stata training/Gestational diabetes data/0.raw_data/GDM_data.csv")
str(data)
dim(data)
View(data)

#-----------------------------------------------
################### DATA CLEANING ##############
################################################
#-----------------------------------------------
# 1. Trim whitespace from all character columns
data <- data %>%
  mutate(across(where(is.character), str_trim))

# 2. Replace empty strings "" with NA in character columns
data <- data %>%
  mutate(across(where(is.character), ~na_if(., "")))

# 3. Convert date columns to Date type (adjust format if needed)
date_cols <- c("birthdate", "dateoffirstancconsultation", "todaysdate",
               "dateoflastmenstrualperiod", "estimateddateofdeliveryedd", "bz")
data <- data %>%
  mutate(across(all_of(date_cols), ~mdy(.)))

# 4. Convert numeric-like character columns to numeric
num_char_cols <- c("gestationalagegabasedonlm", "uterineheightuhincm", "muacincm",
                   "fundalheightincm", "heartrateinbeatsmin", "temperatureinoc",
                   "respiratoryratebreathspermi", "fetalheartbeatsbeatpermin")

data <- data %>%
  mutate(across(all_of(num_char_cols), ~as.numeric(.)))

# 5. Convert character numeric variables to numeric
char_num_vars <- c("numberofstillbirth", "numberoflivechildrenlc", "numberofcsectioncs")
data <- data %>%
  mutate(across(all_of(char_num_vars), ~as.numeric(.)))

# 6. Convert categorical character variables to factors (add more if needed)
cat_vars1 <- c("age_cat", "marital_status", "education_level", "occupation_cat",
               "insurance_type", "home_district", "sector", "gestational_age_in_weeks_cat",
               "systolic_bp_cat", "diastolic_bp_cat", "bmi_cat", "number_of_previous_pregnancy_cat")

cat_vars2 <- c("wabawowecyangwauwomwabyaran", "niubuhebwokowakoreshejecho", "aj", "ak", "al",
               "am","an","ao","ap","umuvudukowamarasohypetension","indwarayumuvudukomwinshiwam",
               "malariyaigiheutwite","gucikagukomerekamumyanyayib","indwarayokujojobainkaricg",
               "infectionyahobakubazeubyara","ifumbiyigisyocyohasipelvic","diyabeteigiheutwitegestation",
               "indwarayokubyimbaumutimamugi", "indwarayokubyimbaumutimanyum","kubyaraumwanauvukanyeubunini",
               "igicuri", "umuvudukomwinshiwamaraso","diyabete", "asima","epatiteiterwanavirus","uburwayibwimpyiko","wigezeubagwautarikubyara",
               "indwarayumutima","wabawarigezeukorerwaihohoterw","nibawarahohoteweniirihehoho","bl","bm")

cat_vars3 <- c("niubuhebufashacyangwaubutaba","bp","bq", "br", "bs", "wabahariimitiyokwamugangaw","wabaunywaitabidoyousmoke",
               "wabaunywainzogadoyoudrink", "ukundagukoreshaimitiyakinyar","fetalmovements","varicoseveins",
               "lowerlimbedema","doyouhaveanycomplaintstoday","ifyeswhichonechoicefever", "ifyeswhichonechoicesever",
               "ifyeswhichonechoiceabnor", "ifyeswhichonechoicelombo","ifyeswhichonechoiceepiga",
               "ifyeswhichonechoicevomit", "ifyeswhichonechoicereduc", "ifyeswhichonechoicevagin", 
               "ifyeswhichonechoicedysur", "ifyeswhichonechoiceincre", "dd", "ifyeswhichonechoiceexces",
               "ifyeswhichonechoicelower", "ifyeswhichonechoiceshort","ifyeswhichonechoicechest",
               "ifyeswhichonechoiceheada", "ifyeswhichonechoiceblurr", "ifyeswhichonechoicehemat",
               "ifyeswhichonechoiceother")

cat_vars4 <- c("basedonrandomorfastingblood","indicatewhichinterventionwas", "dt", "du",
               "findingschoicediabetesmelli", "findingschoicegestationaldi", "findingschoicegestationalhy", 
               "findingschoicepreeclampsia", "findingschoicechronichtn", "findingschoiceprepartumcmp", 
               "findingschoicerheumatichear", "findingschoiceother", "ifotherfindingspleasespecif" )

data <- data %>%
  mutate(across(all_of(cat_vars1), as.factor))

data <- data %>%
  mutate(across(all_of(cat_vars2), as.factor))

data <- data %>%
  mutate(across(all_of(cat_vars3), as.factor))

data <- data %>%
  mutate(across(all_of(cat_vars4), as.factor))

# 7. Check suspicious numeric values (example for uterine height > 50cm)
# You can decide how to treat these (set to NA, flag, or exclude)
data <- data %>%
  mutate(uterineheightuhincm_flag = ifelse(uterineheightuhincm > 50, TRUE, FALSE))

# Summary of changes made
summary(data)
str(data)
class(data$age_cat)

#-----------------------------------------------
################### SECTION A ##################
################################################
#-----------------------------------------------
# I. description of demographic and clinical characteristics : Summary tables
#----------------------------------------------------------------------------
# keep only the first "Visit # 1" per recordid
data_first_visit <- data %>%
  filter(eventname == "Visit # 1") %>%
  group_by(recordid) %>%
  slice(1) %>%
  ungroup()

# emographic variables
demographic_vars <- c(
  "age_cat", "marital_status", "education_level",
  "occupation_cat", "insurance_type", "home_district"
)

#clinical categorical variables
clinical_cat_vars <- c(
  "gestational_age_in_weeks_cat", "number_of_previous_pregnancy_cat",
  "bmi_cat", "systolic_bp_cat", "diastolic_bp_cat", 
  "fasting_blood_glucose_level_cat", "diyabete", 
  "diyabeteigiheutwitegestation","numberofpreviouspregnancyg", "fastingbloodglucoseinmgdl",
  "randombloodglucosemgdl", "hemoglobin"
)

# generic function to get frequency + percentage
get_summary_table <- function(var, df) {
  df %>%
    count(!!sym(var)) %>%
    mutate(
      value = as.character(!!sym(var)),
      percentage = round(100 * n / sum(n), 1),
      variable = var
    ) %>%
    select(variable, value, n, percentage)
}

# reate demographic summary table
summary_demo <- map_dfr(demographic_vars, ~get_summary_table(.x, data_first_visit))
kable(summary_demo, caption = "Frequency and Percentage for Demographic Variables")

# reate clinical categorical summary table
summary_clinical_cat <- map_dfr(clinical_cat_vars, ~get_summary_table(.x, data_first_visit))
kable(summary_clinical_cat, caption = "Frequency and Percentage for Clinical Categorical Variables")


# Plot socio demographic and clinical characteristics
#----------------------------------------------------
# Filter for "Visit # 1"
data_first_visit <- data %>%
  filter(eventname == "Visit # 1") %>%
  group_by(recordid) %>%
  slice(1) %>%
  ungroup()

# Define socio-demographic variables
demographic_vars <- c(
  "age_cat", "marital_status", "education_level",
  "occupation_cat", "insurance_type", "home_district"
)

# Clinical categorical variables
clinical_cat_vars <- c(
  "gestational_age_in_weeks_cat", "number_of_previous_pregnancy_cat",
  "bmi_cat", "systolic_bp_cat", "diastolic_bp_cat", 
  "fasting_blood_glucose_level_cat", "diyabete", 
  "diyabeteigiheutwitegestation", "numberofpreviouspregnancyg",
  "fastingbloodglucoseinmgdl", "randombloodglucosemgdl", "hemoglobin"
)


plot_bar <- function(var_name, df, plot_title = NULL, x_label = NULL, y_label = "Count") {
  summary_df <- df %>%
    count(!!sym(var_name)) %>%
    mutate(
      value = as.character(!!sym(var_name)),
      percentage = round(100 * n / sum(n), 1),
      label_text = paste0(n, " (", percentage, "%)")
    )
  
  ggplot(summary_df, aes(x = reorder(value, -n), y = n, fill = value)) +
    geom_bar(stat = "identity", show.legend = FALSE) +
    geom_text(aes(label = label_text), vjust = -0.5, size = 3.5) +
    labs(
      title = ifelse(is.null(plot_title), paste("Distribution of", var_name), plot_title),
      x = ifelse(is.null(x_label), var_name, x_label),
      y = y_label
    ) +
    theme_minimal(base_size = 14) +
    theme(
      plot.title = element_text(size = 16, face = "bold"),
      axis.text.x = element_text(angle = 45, hjust = 1),
      axis.title = element_text(size = 14)
    )
}

# Plot for age category
b1<-plot_bar("age_cat", data_first_visit,
             plot_title = "Age Category of Participants",
             x_label = "Age Group",
             y_label = "Number of Women")

# Plot for marital status
b2<-plot_bar("marital_status", data_first_visit,
             plot_title = "Marital Status of Participants",
             x_label = "Marital Status",
             y_label = "Count")

# Plot for education level
b3<-plot_bar("education_level", data_first_visit,
             plot_title = "Education Level",
             x_label = "Level of Education",
             y_label = "Frequency")

# Plot for occupation
b4<-plot_bar("occupation_cat", data_first_visit,
             plot_title = "Occupation Category",
             x_label = "Occupation",
             y_label = "Number of Respondents")

# Plot for insurance type
b5<-plot_bar("insurance_type", data_first_visit,
             plot_title = "Health Insurance Type",
             x_label = "Insurance Type",
             y_label = "Number of Women")

# Plot for home district
b6<-plot_bar("home_district", data_first_visit,
             plot_title = "Participants' Home Districts",
             x_label = "District",
             y_label = "Frequency")

# SOCIO-DEMOGRAPHIC combined plots
b1 
b2  
b3
b4 
b5 
b6 

# Plot for gestational age
c1<-plot_bar("gestational_age_in_weeks_cat", data_first_visit,
             plot_title = "Gestational Age (Weeks)",
             x_label = "Gestational Age Category",
             y_label = "Number of Women")

# Plot for number of previous pregnancies
c2<-plot_bar("number_of_previous_pregnancy_cat", data_first_visit,
             plot_title = "Number of Previous Pregnancies",
             x_label = "Pregnancy Category",
             y_label = "Count")

# Plot for BMI
c3<-plot_bar("bmi_cat", data_first_visit,
             plot_title = "BMI Categories",
             x_label = "BMI Range",
             y_label = "Frequency")

# Plot for systolic blood pressure
c4<-plot_bar("systolic_bp_cat", data_first_visit,
             plot_title = "Systolic Blood Pressure Categories",
             x_label = "Systolic BP",
             y_label = "Number of Women")

# Plot for diastolic blood pressure
c5<-plot_bar("diastolic_bp_cat", data_first_visit,
             plot_title = "Diastolic Blood Pressure Categories",
             x_label = "Diastolic BP",
             y_label = "Number of Women")

# Plot for fasting blood glucose
c6<-plot_bar("fasting_blood_glucose_level_cat", data_first_visit,
             plot_title = "Fasting Blood Glucose Levels",
             x_label = "Glucose Category",
             y_label = "Count")

# Plot for diabetes status
c7<-plot_bar("diyabete", data_first_visit,
             plot_title = "Diabetes Diagnosis",
             x_label = "Has Diabetes?",
             y_label = "Number of Women")

# Plot for diabetes during pregnancy
c8<-plot_bar("diyabeteigiheutwitegestation", data_first_visit,
             plot_title = "Diabetes During Pregnancy",
             x_label = "Diagnosed During Pregnancy?",
             y_label = "Count")

# Combine plots for clinical charactersitics
c1
c2  
c3 
c4  
c5 
c6  
c7
c8 


#################################################################
#########objective 2: Estimate the prevalence####################
#################################################################
# Step 1: Handle duplicates by selecting one record per recordid
# Prioritize 24-28 weeks for GDM screening, otherwise take earliest visit
data <- data %>%
  mutate(visit_priority = case_when(
    gestational_age_in_weeks_cat == "24-28 weeks" ~ 1,
    TRUE ~ 2
  )) %>%
  arrange(recordid, visit_priority, todaysdate) %>%
  group_by(recordid) %>%
  slice_head(n = 1) %>%
  ungroup()

# Step 2: Apply IADPSG criteria with modified NA definition
# - Overt Diabetes: fasting glucose >= 126 mg/dL or HbA1c >= 6.5%
# - GDM: at 24-28 weeks, fasting glucose >= 92 mg/dL, 1-hour >= 180 mg/dL, or 2-hour >= 153 mg/dL
# - Non-GDM: not GDM and not Overt Diabetes (any gestational age)
# - NA: missing fasting glucose
data <- data %>%
  mutate(diagnosis = case_when(
    # NA for missing fasting glucose
    is.na(fastingbloodglucoseinmgdl) ~ "NA",
    # Overt Diabetes check (any gestational age)
    fastingbloodglucoseinmgdl >= 126 | hba1cifeligible >= 6.5 ~ "Overt Diabetes",
    # GDM check for 24-28 weeks
    gestational_age_in_weeks_cat == "24-28 weeks" & 
      (fastingbloodglucoseinmgdl >= 92 | 
         bloodglucoseafter1hourof75 >= 180 | 
         bloodglucoseafter2hourof7 >= 153) ~ "GDM",
    # Non-GDM: everything else (not GDM, not Overt Diabetes)
    TRUE ~ "Non-GDM"
  ))

# Step 3: Summarize counts and percentages
summary_table <- data %>%
  group_by(diagnosis) %>%
  summarise(count = n()) %>%
  mutate(percentage = (count / sum(count)) * 100)

# For prevalence, exclude NA cases
valid_cases <- summary_table %>%
  filter(diagnosis != "NA") %>%
  summarise(total = sum(count)) %>%
  pull(total)

prevalence_table <- summary_table %>%
  mutate(percentage_valid = if_else(diagnosis != "NA", (count / valid_cases) * 100, percentage))

# Print summary
print("Summary of Diagnosis Categories:")
print(summary_table)
print("Prevalence (Excluding NA):")
print(prevalence_table)

# Step 4: Create bar plot with counts and percentages in labels
# Order x-axis as GDM, Non-GDM, Overt Diabetes, NA
summary_table <- summary_table %>%
  mutate(diagnosis = factor(diagnosis, levels = c("GDM", "Non-GDM", "Overt Diabetes", "NA")))

ggplot(summary_table, aes(x = diagnosis, y = count, fill = diagnosis)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = sprintf("%d (%.2f%%)", count, percentage)), vjust = -0.5, size = 4) +
  labs(
    title = "Prevalence of GDM",
    x = "Diagnosis Category",
    y = "Number of Cases",
    #caption = "Based on IADPSG criteria; Non-GDM includes all non-GDM, non-overt diabetes cases; NA for missing glucose only"
  ) +
  scale_fill_manual(values = c("GDM" = "#3B82F6", "Non-GDM" = "#10B981", 
                               "Overt Diabetes" = "#EF4444", "NA" = "#6B7280")) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5, size = 16, face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "top"
  )

#@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
##################Distribution of Pregnacy risk factors variables#####
#@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
#@@@@@@@@@@@@@@@@@

# Function for bar plot with custom labels and one record per recordid
plot_bar_count_pct <- function(data, var, id_col = "recordid", 
                               title_label = NULL, x_label = NULL, y_label = NULL) {
  
  # Skip if variable is missing in the dataset
  if (!(var %in% colnames(data))) {
    message(paste("Skipping:", var, "- column not found"))
    return(NULL)
  }
  
  # Keep one record per recordid for this variable
  collapsed_data <- data %>%
    select(all_of(c(id_col, var))) %>%
    distinct(!!sym(id_col), .keep_all = TRUE) %>%
    filter(!is.na(.data[[var]]))
  
  # ount categories and compute percentages
  summary_data <- collapsed_data %>%
    count(.data[[var]]) %>%
    mutate(
      percent = round(n / sum(n) * 100, 1),
      label_text = paste0(n, " (", percent, "%)")
    )
  
  # Default labels if none provided
  if (is.null(title_label)) title_label <- paste("Distribution of", var)
  if (is.null(x_label)) x_label <- var
  if (is.null(y_label)) y_label <- "Count"
  
  # Plot
  ggplot(summary_data, aes(x = .data[[var]], y = n, fill = as.factor(.data[[var]]))) +
    geom_bar(stat = "identity") +
    geom_text(aes(label = label_text), vjust = -0.5, size = 4) +
    labs(title = title_label, x = x_label, y = y_label) +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1),
          legend.position = "none")
}


#Variables to plot
vars <- c(
  "number_of_previous_pregnancy_cat", "numberoflivebirthparity", 
  "umuvudukowamarasohypetension", "indwarayumuvudukomwinshiwam",
  "indwarayokujojobainkaricg", "infectionyahobakubazeubyara",
  "ifumbiyigisyocyohasipelvic", "diyabeteigiheutwitegestation",
  "indwarayokubyimbaumutimamugi", "indwarayokubyimbaumutimanyum",
  "kubyaraumwanauvukanyeubunini", "umuvudukomwinshiwamaraso", 
  "diyabete", "asima", "wabahariimitiyokwamugangaw",
  "ukundagukoreshaimitiyakinyar", "gestational_age_in_weeks_cat", 
  "systolic_bp_cat", "diastolic_bp_cat", "age_cat", 
  "syphilistest", "findingschoicediabetesmelli", 
  "findingschoicegestationaldi", "findingschoicegestationalhy", 
  "findingschoicepreeclampsia", "findingschoicechronichtn", 
  "findingschoiceprepartumcmp", "findingschoicerheumatichear", 
  "bmi_cat", "wabawarigezeukorerwaihohoterw", 
  "wabaunywaitabidoyousmoke", "wabaunywainzogadoyoudrink", 
  "glucosuria", "proteuniria","malariyaigiheutwite"
)

# ✅ Custom Titles, X-axis, and Y-axis for each variable
titles <- c(
  "Previous Pregnancy Category", "Number of Live Births",
  "Signs of Blood Pressure", "History of High BP",
  "History of UTI", "Delivery-Related Infections",
  "Pelvic Inflammatory Disease", "History of Gestational Diabetes",
  "Heart Disease During Pregnancy", "Heart Disease Before Pregnancy",
  "History of Macrosomic Baby", "History-Hypertension",
  "Diabetes", "Asthma", "Use of Clinical Medicine",
  "Use of Traditional Medicine", "Gestational Age Category",
  "Systolic BP Category", "Diastolic BP Category", "Age Category",
  "Syphilis Test Result", "Diabetes Mellitus in Pregnancy (Chronic)",
  "Gestational Diabetes Diagnosis", "Gestational Hypertension",
  "Pre-eclampsia/Eclampsia", "Chronic Hypertension",
  "Prepartum Cardiomyopathy", "Rheumatic Heart Disease",
  "BMI Categories", "Violence Experienced",
  "Smoking Status", "Alcohol Consumption",
  "Glucosuria", "Proteinuria", "Malaria During Pregnancy"
)

x_labels <- c(
  "Previous Pregnancy", "Live Births",
  "BP Signs", "High BP History",
  "UTI History", "Delivery Infections",
  "Pelvic Disease", "Gestational Diabetes",
  "Heart Disease (During)", "Heart Disease (Before)",
  "Macrosomic Baby", "Current BP",
  "Diabetes Status", "Asthma Status", "Use of Medecine",
  "Traditional Medicine Use", "Gestational Age",
  "Systolic BP", "Diastolic BP", "Age Group",
  "Syphilis Test", "Chronic DM",
  "Gestational DM", "Gestational HTN",
  "Pre-eclampsia", "Chronic HTN",
  "Prepartum CMP", "Rheumatic Heart Disease",
  "BMI", "Violence Experience",
  "Smoking", "Alcohol",
  "Glucosuria", "Proteinuria", "Malaria Status"
)

y_labels <- rep("Number of Participants", length(vars))

# ✅ Loop through variables and generate plots with custom labels
for (i in seq_along(vars)) {
  p <- plot_bar_count_pct(
    data,
    var = vars[i],
    id_col = "recordid",
    title_label = titles[i],
    x_label = x_labels[i],
    y_label = y_labels[i]
  )
  if (!is.null(p)) print(p)
}

# Filter values between 1 and 5
miscarriage_filtered <- data %>%
  filter(!is.na(numberofmiscarriage) & numberofmiscarriage >= 1 & numberofmiscarriage <= 5)

# Create count and percentage summary
summary_data <- miscarriage_filtered %>%
  count(numberofmiscarriage) %>%
  mutate(percentage = round((n / sum(n)) * 100, 1))

# Plot using ggplot2
ggplot(summary_data, aes(x = factor(numberofmiscarriage), y = n, fill = factor(numberofmiscarriage))) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = paste0(n, " (", percentage, "%)")), 
            vjust = -0.5, size = 4) +
  scale_fill_brewer(palette = "Blues") +  # Color palette
  labs(
    title = "Distribution of Number of Miscarriages",
    x = "Number of Miscarriages",
    y = "Frequency"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(size = 12),
    axis.title = element_text(size = 13),
    plot.title = element_text(size = 14, face = "bold"),
    legend.position = "none"
  )


# Filter values between 1 and 5 (adjust range if needed)
csection_filtered <- data %>%
  filter(!is.na(numberofcsectioncs) & numberofcsectioncs >= 1 & numberofcsectioncs <= 5)

# Create count and percentage summary
summary_csection <- csection_filtered %>%
  count(numberofcsectioncs) %>%
  mutate(percentage = round((n / sum(n)) * 100, 1))

# Plot using ggplot2
ggplot(summary_csection, aes(x = factor(numberofcsectioncs), y = n, fill = factor(numberofcsectioncs))) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = paste0(n, " (", percentage, "%)")), 
            vjust = -0.5, size = 4) +
  scale_fill_brewer(palette = "Greens") +  # Different color palette for distinction
  labs(
    title = "Distribution of Number of C-Sections",
    x = "Number of C-Sections",
    y = "Frequency"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(size = 12),
    axis.title = element_text(size = 13),
    plot.title = element_text(size = 14, face = "bold"),
    legend.position = "none"
  )

# First, create a new numeric variable based on nameofhc
data$nameofhc_num <- with(data, ifelse(nameofhc == "Kirehe", 1,
                                       ifelse(nameofhc == "Rusumo", 2, 3)))

# Optional: Convert to factor with labels for plotting or tables
data$nameofhc_factor <- factor(data$nameofhc_num,
                               levels = c(1, 2, 3),
                               labels = c("Kirehe", "Rusumo", "Other"))


# Convert nameofhc to numeric codes and factor with labels
data$nameofhc_num <- with(data, ifelse(nameofhc == "Kirehe", 1,
                                       ifelse(nameofhc == "Rusumo", 2, 3)))

data$nameofhc_factor <- factor(data$nameofhc_num,
                               levels = c(1, 2, 3),
                               labels = c("Kirehe", "Rusumo", "Other"))

# Prepare summary data with counts and percentages
summary_data <- data %>%
  filter(!is.na(nameofhc_factor)) %>%
  count(nameofhc_factor) %>%
  mutate(percent = n / sum(n) * 100,
         label_text = paste0(n, " (", round(percent, 1), "%)"))

# Plot bar chart with count and percentage labels
ggplot(summary_data, aes(x = nameofhc_factor, y = n, fill = nameofhc_factor)) +
  geom_bar(stat = "identity", show.legend = FALSE) +
  geom_text(aes(label = label_text), vjust = -0.5, size = 5) +
  labs(title = "Distribution of Health Centers",
       x = "Health Center",
       y = "Count") +
  theme_minimal()

###### Visualizing Impact of Different Sensitivity & Specificity#######
#######################################################################

# Apparent prevalence
app_prev <- 63 / 1011

# Create grid of Se and Sp
se_values <- seq(0.7, 0.99, by = 0.01)
sp_values <- seq(0.95, 1, by = 0.005)

# Grid of values
grid <- expand.grid(Se = se_values, Sp = sp_values)

# Calculate true prevalence for each
grid$TP <- (app_prev + grid$Sp - 1) / (grid$Se + grid$Sp - 1)

# Remove invalid values
grid <- subset(grid, TP >= 0 & TP <= 1)

# Plot
ggplot(grid, aes(x = Se, y = Sp, fill = TP)) +
  geom_tile() +
  scale_fill_gradient(name = "True Prevalence", low = "white", high = "darkblue", limits = c(0, max(grid$TP))) +
  labs(title = "Impact of Sensitivity and Specificity on True Prevalence",
       x = "Sensitivity", y = "Specificity") +
  theme_minimal()

########## Diagnostic Performance Evaluation ##############
###########################################################

# Load necessary package
library(epiR)

# Input known values
Se <- 0.872     # Sensitivity
Sp <- 1.00      # Specificity
N  <- 1011      # Total sample size
AppPrev <- 63 / N  # Apparent prevalence from FBG

# Estimate true prevalence
TruePrev <- (AppPrev + Sp - 1) / (Se + Sp - 1)

# Create confusion matrix
TP <- round(TruePrev * Se * N)
FN <- round(TruePrev * (1 - Se) * N)
TN <- round((1 - TruePrev) * Sp * N)
FP <- round((1 - TruePrev) * (1 - Sp) * N)

conf_matrix <- matrix(c(TP, FN, FP, TN), nrow = 2,
                      dimnames = list("Predicted" = c("Positive", "Negative"),
                                      "Actual" = c("Positive", "Negative")))
print(conf_matrix)


###################Bayesian Model in R##############################
####################################################################

install.packages("rjags")  # run this if you don't have rjags installed
library(rjags)

# Your data
N <- 1011       # total women tested
y <- 63          # women positive by FBG
Se <- 0.872      # sensitivity of FBG
Sp <- 1.00       # specificity of FBG

# JAGS model code as a string
model_string <- "
model {
  # Likelihood: number of positives follows binomial
  y ~ dbin(p_obs, N)

  # Apparent prevalence depends on true prevalence and test characteristics
  p_obs <- p * Se + (1 - p) * (1 - Sp)

  # Prior for true prevalence p (uniform 0-1)
  p ~ dunif(0, 1)
}
"
# Load data into a list for JAGS
data_list <- list(y = y, N = N, Se = Se, Sp = Sp)

# Initialize the model
model <- jags.model(textConnection(model_string), data = data_list, n.chains = 3)

# Burn-in to allow model to stabilize
update(model, 1000)

# Sample from the posterior (estimate true prevalence)
samples <- coda.samples(model, variable.names = c("p"), n.iter = 5000)

# View summary of the results
summary(samples)

plot(samples)




####################################################################
####################################################################
####################################################################

################### Adjusted Bayesian Model in R ##############################

# Data
N <- 1011        # total women tested
y <- 63          # women positive by FBG
Se <- 0.872      # sensitivity of FBG
Sp <- 1.00       # specificity of FBG

# JAGS model
model_string <- "
model {
  y ~ dbin(p_obs, N)
  p_obs <- p * Se + (1 - p) * (1 - Sp)
  p ~ dunif(0, 1)
}
"

# Data list for JAGS
data_list <- list(y = y, N = N, Se = Se, Sp = Sp)

# Initialize model
model <- jags.model(textConnection(model_string), data = data_list, n.chains = 3)

# Burn-in
update(model, 1000)

# Posterior samples
samples <- coda.samples(model, variable.names = c("p"), n.iter = 5000)

# Combine chains
combined_samples <- as.mcmc(do.call(rbind, samples))

################### Convergence Diagnostics ###################
cat("\nConvergence check (R-hat):\n")
print(gelman.diag(samples))

cat("\nAutocorrelation check:\n")
acf(combined_samples[, "p"], main = "Autocorrelation of p")

################### Posterior Summary ###################
posterior_summary <- data.frame(
  Mean = mean(combined_samples[, "p"]),
  Median = median(combined_samples[, "p"]),
  Lower95 = quantile(combined_samples[, "p"], 0.025),
  Upper95 = quantile(combined_samples[, "p"], 0.975)
)

print(posterior_summary)

################### Better Plot ###################
posterior_df <- data.frame(
  Iteration = 1:nrow(combined_samples),
  p = as.numeric(combined_samples[, "p"])  # Convert mcmc object column to numeric vector
)

# Density plot
p_density <- ggplot(posterior_df, aes(x = p)) +
  geom_density(fill = "skyblue", alpha = 0.5) +
  geom_vline(xintercept = posterior_summary$Mean, color = "red", linetype = "dashed") +
  geom_vline(xintercept = c(posterior_summary$Lower95, posterior_summary$Upper95), 
             color = "black", linetype = "dotted") +
  labs(title = "Posterior Density of p",
       x = "True prevalence (p)",
       y = "Density") +
  theme_minimal(base_size = 14)

# Trace plot
p_trace <- ggplot(posterior_df, aes(x = Iteration, y = p)) +
  geom_line(alpha = 0.5) +
  labs(title = "Trace Plot of p",
       x = "Iteration",
       y = "True prevalence (p)") +
  theme_minimal(base_size = 14)

print(p_trace)
print(p_density)


