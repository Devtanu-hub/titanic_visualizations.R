############################################################
# Week 2 Task: Data Visualization & Insight Communication in R
# Dataset : Titanic Passenger Data (cleaned, from Week 1)
# Author  : Data Analytics Intern
############################################################

## 0. SETUP -------------------------------------------------
required_pkgs <- c("dplyr", "ggplot2", "scales", "RColorBrewer")
new_pkgs <- required_pkgs[!(required_pkgs %in% installed.packages()[,"Package"])]
if(length(new_pkgs)) install.packages(new_pkgs)

library(dplyr)
library(ggplot2)
library(scales)
library(RColorBrewer)

titanic <- read.csv("titanic_cleaned.csv", stringsAsFactors = FALSE)
titanic$Pclass <- factor(titanic$Pclass, levels = c(1,2,3), ordered = TRUE)
titanic$Survived_label <- factor(ifelse(titanic$Survived == 1, "Survived", "Did not survive"),
                                  levels = c("Did not survive", "Survived"))

theme_report <- theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 14),
        panel.grid.minor = element_blank())
theme_set(theme_report)

pal2 <- c("Did not survive" = "#C44E52", "Survived" = "#55A868")
pal3 <- c("#4C72B0", "#DD8452", "#55A868")

## 1. BAR CHART: passenger count by class, split by survival ----
ggplot(titanic, aes(x = Pclass, fill = Survived_label)) +
  geom_bar(position = "stack", color = "white") +
  scale_fill_manual(values = pal2, name = "") +
  labs(title = "Passenger Count by Class, Split by Survival",
       x = "Passenger Class", y = "Number of Passengers")
ggsave("plots/01_bar_class_survival.png", width = 7, height = 4.8)

## 2. HISTOGRAM: age distribution by survival outcome -----------
ggplot(titanic, aes(x = Age, fill = Survived_label)) +
  geom_histogram(aes(y = after_stat(density)), bins = 25, alpha = 0.55,
                  position = "identity", color = NA) +
  geom_density(aes(color = Survived_label), linewidth = 0.8, fill = NA) +
  scale_fill_manual(values = pal2, name = "") +
  scale_color_manual(values = pal2, name = "") +
  labs(title = "Age Distribution by Survival Outcome", x = "Age (years)", y = "Density")
ggsave("plots/02_hist_age_survival.png", width = 7, height = 4.8)

## 3. SCATTER PLOT: age vs fare, colored by survival -------------
ggplot(titanic, aes(x = Age, y = Fare_capped, color = Survived_label, shape = Survived_label)) +
  geom_point(alpha = 0.55, size = 2) +
  scale_color_manual(values = pal2, name = "") +
  scale_shape_manual(values = c(4, 16), name = "") +
  labs(title = "Age vs. Fare Paid, Colored by Survival",
       x = "Age (years)", y = "Fare (capped, GBP)")
ggsave("plots/03_scatter_age_fare.png", width = 7, height = 4.8)

## 4. LINE CHART: survival rate trend across age groups -----------
titanic$AgeBin <- cut(titanic$Age,
                       breaks = c(0,10,20,30,40,50,60,70,80),
                       labels = c("0-10","11-20","21-30","31-40","41-50","51-60","61-70","71-80"),
                       include.lowest = TRUE)

trend <- titanic %>%
  group_by(AgeBin) %>%
  summarise(SurvivalRate = mean(Survived), .groups = "drop")

ggplot(trend, aes(x = AgeBin, y = SurvivalRate, group = 1)) +
  geom_line(color = "#4C72B0", linewidth = 1.2) +
  geom_point(color = "#4C72B0", size = 3) +
  geom_area(fill = "#4C72B0", alpha = 0.12) +
  geom_text(aes(label = percent(SurvivalRate, accuracy = 1)), vjust = -1, size = 3.2) +
  scale_y_continuous(labels = percent, limits = c(0,1)) +
  labs(title = "Survival Rate Trend Across Age Groups", x = "Age Group", y = "Survival Rate")
ggsave("plots/04_line_survival_by_age.png", width = 7, height = 4.8)

## 5. VIOLIN PLOT: fare distribution shape by class ----------------
ggplot(titanic, aes(x = Pclass, y = Fare_capped, fill = Pclass)) +
  geom_violin(trim = TRUE) +
  geom_boxplot(width = 0.12, fill = "white", outlier.shape = NA) +
  scale_fill_manual(values = pal3, guide = "none") +
  labs(title = "Fare Distribution Shape by Passenger Class (Violin Plot)",
       x = "Passenger Class", y = "Fare (capped, GBP)")
ggsave("plots/05_violin_fare_class.png", width = 7, height = 4.8)

## 6. HEATMAP: survival rate by class x sex --------------------------
heat_data <- titanic %>%
  group_by(Pclass, Sex) %>%
  summarise(SurvivalRate = mean(Survived), .groups = "drop")

ggplot(heat_data, aes(x = Sex, y = Pclass, fill = SurvivalRate)) +
  geom_tile(color = "white", linewidth = 1) +
  geom_text(aes(label = percent(SurvivalRate, accuracy = 1)), size = 4.5) +
  scale_fill_distiller(palette = "RdYlGn", direction = 1, limits = c(0,1), name = "Survival\nRate") +
  labs(title = "Survival Rate Heatmap: Class x Sex", x = "Sex", y = "Passenger Class")
ggsave("plots/06_heatmap_class_sex.png", width = 5.5, height = 4.8)

## 7. 100% STACKED BAR: class composition by embarkation port -------
ggplot(titanic, aes(x = Embarked, fill = Pclass)) +
  geom_bar(position = "fill", color = "white") +
  scale_fill_manual(values = pal3, name = "Class") +
  scale_y_continuous(labels = percent) +
  labs(title = "Passenger Class Composition by Port of Embarkation",
       x = "Port (S=Southampton, C=Cherbourg, Q=Queenstown)", y = "% of Passengers")
ggsave("plots/07_stackedbar_embarked_class.png", width = 7, height = 4.8)

## 8. FACETED HISTOGRAM: age distribution by class -------------------
ggplot(titanic, aes(x = Age)) +
  geom_histogram(bins = 20, fill = "#4C72B0", color = "white") +
  facet_wrap(~ Pclass, labeller = label_both) +
  labs(title = "Age Distribution Faceted by Passenger Class", x = "Age (years)", y = "Count")
ggsave("plots/08_facet_age_by_class.png", width = 9, height = 4)

## 9. KEY NUMBERS FOR NARRATIVE ---------------------------------------
cat("Class 1 passengers:", sum(titanic$Pclass==1), " | survivors:", sum(titanic$Survived[titanic$Pclass==1]), "\n")
cat("Class 3 passengers:", sum(titanic$Pclass==3), " | survivors:", sum(titanic$Survived[titanic$Pclass==3]), "\n")
cat("Child (<=10) survival rate:", round(mean(titanic$Survived[titanic$Age<=10])*100,1), "%\n")
cat("Correlation Age vs Fare:", round(cor(titanic$Age, titanic$Fare_capped),3), "\n")

############################################################
# END OF SCRIPT
############################################################
