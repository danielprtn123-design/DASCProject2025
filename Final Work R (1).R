# I. ENVIRONMENT SETUP
# -------------------------------------------------------------
# COMMANDS BELOW ARE FOR INSTALLING PACKAGES
install.packages("dplyr")
install.packages("tidyr")
install.packages("readr")
install.packages("ggplot2")

# Load necessary libraries (assuming they are already installed)
library(dplyr)
library(tidyr)
library(readr)
library(ggplot2)

# Load the data frame (Assuming the file is in the working directory)
Student_data <- read.csv("Student_performance_data _.csv", stringsAsFactors = FALSE)


# II. DESCRIPTIVE STATISTICS AND EXTRACTION
# -------------------------------------------------------------

# Calculate means
Avgerage_ST_Study <- mean(Student_data$StudyTimeWeekly, na.rm = TRUE)
Average_ST_Absences <- mean(Student_data$Absences, na.rm = TRUE)
Average_ST_pSupport <- mean(Student_data$ParentalSupport, na.rm = TRUE)
Average_ST_pEducation <- mean(Student_data$ParentalEducation, na.rm = TRUE)
Average_ST_GPA <- mean(Student_data$GPA, na.rm = TRUE)

# Calculate Min/Max/SD
TopStudent_GPA_Only <- max(Student_data$GPA, na.rm = TRUE)
standardDev_GPA_Only <- sd(Student_data$GPA, na.rm = TRUE)

# Correctly extract the row for the student with the lowest GPA
min_gpa_row_index <- which.min(Student_data$GPA)
lowest_gpa_student_base_r <- Student_data[min_gpa_row_index, ]


# III. DATA SUBSETTING AND TYPE CASTING
# -------------------------------------------------------------

# 1. Filter: Create subset for GPA >= 2.5
Gpa2.5andaove <- Student_data %>%
  filter(GPA >= 2.5)

# 2. Filter: Create subset for Parental Education <= 2
# Fix: Converts to numeric temporarily for filtering to avoid 'Ops.factor' error
pEdlessthan2 <- Student_data %>%
  filter(as.numeric(as.character(ParentalEducation)) <= 2)

# 3. Type Casting: Convert key columns to factor for all three data frames

# Full Data
Student_data$ParentalEducation <- as.factor(Student_data$ParentalEducation)
Student_data$Extracurricular <- as.factor(Student_data$Extracurricular)

# High GPA Subset
Gpa2.5andaove$ParentalEducation <- as.factor(Gpa2.5andaove$ParentalEducation)
Gpa2.5andaove$Extracurricular <- as.factor(Gpa2.5andaove$Extracurricular)

# Low Parental Ed Subset
pEdlessthan2$ParentalEducation <- as.factor(pEdlessthan2$ParentalEducation)
pEdlessthan2$Extracurricular <- as.factor(pEdlessthan2$Extracurricular)


# IV. VISUALIZATIONS (Customized Scatter Plots)
# -------------------------------------------------------------

# Define the full 5-level color and label scales for Parental Education
parental_edu_colors <- c("0" = "red", "1" = "green", "2" = "blue", "3" = "purple", "4" = "orange")
parental_edu_labels <- c("None", "High School", "Some College", "Bachelor's", "Higher")

# Define the 2-level color and label scales for Extracurricular
extra_colors <- c("0" = "orange", "1" = "blue")
extra_labels <- c("None", "Involved in Activities")


# Plot 1: Full Data - GPA vs. Study Time, colored by Parental Education
ggplot(data = Student_data, aes(x = GPA, y = StudyTimeWeekly, color = ParentalEducation)) +
  geom_point()+
  scale_color_manual( 
    name = "Parental Education",
    values = parental_edu_colors,
    labels = parental_edu_labels
  )+
  labs(title = "GPA vs. Weekly Study Time, Colored by Parental Education")


# Plot 2: High GPA Subset - GPA vs. Study Time, colored by Parental Education
ggplot(data = Gpa2.5andaove, aes(x = GPA, y = StudyTimeWeekly, color = ParentalEducation))+
  geom_point()+
  scale_color_manual( 
    name = "Parental Education",
    values = parental_edu_colors,
    labels = parental_edu_labels)+
  labs(title = "GPA vs. Weekly Study Time, Colored by Parental Education of Students with a GPA 2.5 or Higher")


# Plot 3: Low Parental Ed Subset - GPA vs. Study Time, colored by Parental Education (3 levels)
# Note: Using only the first 3 colors/labels from the main scales
ggplot(data = pEdlessthan2, aes(x = GPA, y = StudyTimeWeekly, color = ParentalEducation))+
  geom_point()+
  scale_color_manual( 
    name = "Parental Education",
    values = parental_edu_colors[1:3],
    labels = parental_edu_labels[1:3]
  )+
  labs(title = "GPA vs. Weekly Study Time, Colored by Parental Education where Parental Education is at or below Some College")


# Plot 4: Low Parental Ed Subset - GPA vs. Study Time, colored by Extracurricular status
ggplot(data = pEdlessthan2, aes(x = GPA, y = StudyTimeWeekly, color = Extracurricular))+
  geom_point()+
  scale_color_manual( 
    name = "Extracurriculars",
    values = extra_colors,
    labels = extra_labels
  )+
  labs(title = "GPA vs. Weekly Study Time, Involved in Extracurriculars where Parental Education is at or below Some College")


# Plot 5: High GPA Subset - GPA vs. Study Time, colored by Extracurricular status
ggplot(data = Gpa2.5andaove, aes(x = GPA, y = StudyTimeWeekly, color = Extracurricular))+
  geom_point()+
  scale_color_manual( 
    name = "Extracurriculars",
    values = extra_colors,
    labels = extra_labels
  )+
  labs(title = "GPA vs. Weekly Study Time, Involved in Extracurriculars where GPA is at or Above 2.5")


# Plot 6: Full Data - GPA vs. Study Time, colored by Extracurricular status
ggplot(data = Student_data, aes(x = GPA, y = StudyTimeWeekly, color = Extracurricular)) +
  geom_point()+
  scale_color_manual( 
    name = "Extracurriculars",
    values = extra_colors,
    labels = extra_labels
  )+
  labs(title = "GPA vs. Weekly Study Time, Involved in Extracurriculars")