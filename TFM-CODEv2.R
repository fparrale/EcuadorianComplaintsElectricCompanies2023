#Descriptive and Diagnostic Analysis of customer complaints for different electric companies of Ecuador using Neutrosophic Logic
#--------------------

setwd("C:/Users/fparr/Documents/SOFT/UBE-Mineria y Gestión de Datos/TFM-Marco Antonio Arguello")


# Load required libraries
library(readxl)     # For reading Excel files
library(dplyr)      # For data manipulation
library(ggplot2)    # For visualization
library(tidyr)      # For data tidying
library(scales)     # For percentage formatting

# Step 1: Loading and Preparing the Data ----------------------------------

# Read the Excel file
complaints_data <- read_excel("Dataset_Reclamos_Real_EstructuradoNLv2.xlsx", sheet = "Reclamos")

# Clean column names (remove spaces and special characters)
colnames(complaints_data) <- make.names(colnames(complaints_data))

# Calculate derived columns (recreating Excel formulas)
complaints_data <- complaints_data %>%
  mutate(
    Total.General = Procedentes + No.Procedentes + En.Proceso + Invalidado,
    Tasa.Resolucion = (Procedentes + No.Procedentes + Invalidado) / Total.General,
    Riesgo.Insatisfaccion = En.Proceso / Total.General,
    Riesgo.Insatisfaccion.binario = ifelse(
      Tasa.Resolucion < 0.9 | Riesgo.Insatisfaccion > 0.01 | No.Procedentes/Total.General > 0.1, 
      1, 
      0
    )
  )

# Convert categorical variables to factors
complaints_data <- complaints_data %>%
  mutate(
    Zona = factor(Zona),
    Tipo.Empresa = factor(Tipo.Empresa)
  )

# Step 2: Descriptive Analysis --------------------------------------------

# Summary statistics for numerical variables
summary_stats <- complaints_data %>%
  select(Procedentes, No.Procedentes, En.Proceso, Invalidado, Total.General, 
         Tasa.Resolucion, Riesgo.Insatisfaccion) %>%
  summary()

print("Summary Statistics:")
print(summary_stats)

# Visualization 1: Boxplot of Resolution Rate by Zone
ggplot(complaints_data, aes(x = Zona, y = Tasa.Resolucion, fill = Zona)) +
  geom_boxplot() +
  geom_jitter(width = 0.1, alpha = 0.5) +
  scale_y_continuous(labels = percent) +
  labs(title = "Resolution Rate by Geographic Zone",
       y = "Resolution Rate",
       x = "Zone") +
  theme_minimal()

# Visualization 2: Boxplot of Dissatisfaction Risk by Company Type
ggplot(complaints_data, aes(x = Tipo.Empresa, y = Riesgo.Insatisfaccion, fill = Tipo.Empresa)) +
  geom_boxplot() +
  geom_jitter(width = 0.1, alpha = 0.5) +
  scale_y_continuous(labels = percent) +
  labs(title = "Dissatisfaction Risk by Company Type",
       y = "Dissatisfaction Risk",
       x = "Company Type") +
  theme_minimal()

# Visualization 3: Scatter plot of Resolution Rate vs. Dissatisfaction Risk
ggplot(complaints_data, aes(x = Tasa.Resolucion, y = Riesgo.Insatisfaccion, 
                            color = Zona, shape = Tipo.Empresa, size = Total.General)) +
  geom_point(alpha = 0.7) +
  geom_vline(xintercept = 0.9, linetype = "dashed", color = "red") +
  geom_hline(yintercept = 0.01, linetype = "dashed", color = "blue") +
  scale_x_continuous(labels = percent, limits = c(0.5, 1)) +
  scale_y_continuous(labels = percent) +
  labs(title = "Resolution Rate vs. Dissatisfaction Risk",
       x = "Resolution Rate",
       y = "Dissatisfaction Risk",
       size = "Total Complaints") +
  theme_minimal()

# Step 3: Neutrosophic Analysis -------------------------------------------

# Define neutrosophic components
complaints_data <- complaints_data %>%
  mutate(
    # Truth component (T): How strongly the company meets the ideal resolution threshold (≥90%)
    Truth = pmax(0, pmin(1, (Tasa.Resolucion - 0.8) / 0.2)), # Linear scaling from 80% to 100%
    
    # Falsity component (F): How strongly the company fails due to high dissatisfaction risk (≥1%)
    Falsity = pmax(0, pmin(1, (Riesgo.Insatisfaccion - 0.005) / 0.015)), # Linear scaling from 0.5% to 2%
    
    # Indeterminacy component (I): The "gray area" where performance is neither clearly acceptable nor unacceptable
    Indeterminacy = 1 - abs(Truth - Falsity)
  )

# Visualization: Neutrosophic Scatter Plot
ggplot(complaints_data, aes(x = Truth, y = Falsity, size = Indeterminacy, 
                            color = Zona, label = Empresa)) +
  geom_point(alpha = 0.7) +
  geom_text(vjust = 1.5, hjust = 0.5, size = 3, check_overlap = TRUE) +
  scale_size_continuous(range = c(3, 10)) +
  labs(title = "Neutrosophic Analysis of Company Performance",
       x = "Truth Component (T)",
       y = "Falsity Component (F)",
       size = "Indeterminacy (I)",
       color = "Zone") +
  theme_minimal() +
  theme(legend.position = "bottom")

# Step 4: Diagnostic Analysis ---------------------------------------------

# Classify companies based on neutrosophic components
complaints_data <- complaints_data %>%
  mutate(
    Performance.Category = case_when(
      Truth >= 0.8 & Falsity <= 0.2 ~ "Excellent",
      Truth >= 0.6 & Falsity <= 0.4 ~ "Good",
      Truth >= 0.4 & Falsity <= 0.6 ~ "Average",
      TRUE ~ "Needs Improvement"
    ),
    Performance.Category = factor(Performance.Category, 
                                  levels = c("Excellent", "Good", "Average", "Needs Improvement"))
  )

# Summary of performance categories
performance_summary <- complaints_data %>%
  count(Performance.Category) %>%
  mutate(Percentage = n / sum(n) * 100)

print("Performance Category Summary:")
print(performance_summary)

# Performance by company type
performance_by_type <- complaints_data %>%
  group_by(Tipo.Empresa, Performance.Category) %>%
  summarise(Count = n(), .groups = "drop") %>%
  mutate(Percentage = Count / sum(Count) * 100)

print("Performance by Company Type:")
print(performance_by_type)

# Performance by zone
performance_by_zone <- complaints_data %>%
  group_by(Zona, Performance.Category) %>%
  summarise(Count = n(), .groups = "drop") %>%
  mutate(Percentage = Count / sum(Count) * 100)

print("Performance by Zone:")
print(performance_by_zone)

# Visualization: Performance Categories
ggplot(complaints_data, aes(x = Performance.Category, fill = Tipo.Empresa)) +
  geom_bar(position = "dodge") +
  labs(title = "Performance Categories by Company Type",
       x = "Performance Category",
       y = "Number of Companies",
       fill = "Company Type") +
  theme_minimal()

# Step 5: Key Findings and Interpretation ---------------------------------

# The interpretation would be based on the outputs from the previous steps
# Here we'll create some summary tables and visualizations to highlight key findings

# Top and bottom performers
top_performers <- complaints_data %>%
  arrange(desc(Truth), Falsity, desc(Indeterminacy)) %>%
  select(Empresa, Tipo.Empresa, Zona, Tasa.Resolucion, Riesgo.Insatisfaccion, Performance.Category) %>%
  head(5)

bottom_performers <- complaints_data %>%
  arrange(Truth, desc(Falsity), desc(Indeterminacy)) %>%
  select(Empresa, Tipo.Empresa, Zona, Tasa.Resolucion, Riesgo.Insatisfaccion, Performance.Category) %>%
  head(5)

print("Top Performers:")
print(top_performers)

print("Bottom Performers:")
print(bottom_performers)

# Final visualization: Neutrosophic components by company
ggplot(complaints_data, aes(x = reorder(Empresa, Truth))) +
  geom_point(aes(y = Truth, color = "Truth"), size = 3) +
  geom_point(aes(y = Falsity, color = "Falsity"), size = 3) +
  geom_point(aes(y = Indeterminacy, color = "Indeterminacy"), size = 3) +
  scale_color_manual(values = c("Truth" = "green", "Falsity" = "red", "Indeterminacy" = "blue")) +
  labs(title = "Neutrosophic Components by Company",
       x = "Company",
       y = "Component Value",
       color = "Component") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
