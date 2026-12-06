# Install any missing packages used in this script, then continue
pkgs <- c("dplyr", "tidyr", "ggplot2", "moments", "patchwork", "Hmisc", "here")
missing <- pkgs[!pkgs %in% rownames(installed.packages())]
if (length(missing) > 0) install.packages(missing, repos = "https://cloud.r-project.org")

library(dplyr)
library(tidyr)
library(ggplot2)
library(moments)
library(patchwork)
library(Hmisc)
library(here)

pd <- readRDS(here("data", "ProjectData_2324.rds"))

# Filter only relevant columns
var <- c("Demqol_staff", "visit", "agecat", "marital3cat", "npi_symptoms_0", "chc_04")
pd_select <- pd[var]

# Convert to factors
pd_select$visit <- as.factor(pd_select$visit)
pd_select$agecat <- as.factor(pd_select$agecat)
pd_select$marital3cat <- as.factor(pd_select$marital3cat)
pd_select$chc_04 <- as.factor(pd_select$chc_04)

nrow(pd_select)

sum(duplicated(pd_select))
pd_dup <- pd_select[duplicated(pd_select), ]

# Univariate analysis of unfiltered data - continuous
## Demqol
summary(pd_select$Demqol_staff)
boxplot(pd_select$Demqol_staff)
ggplot(data.frame(x = pd_select$Demqol_staff), aes(x)) +
  geom_histogram(aes(y = after_stat(density)), bins = 15,
                 fill = "grey85", colour = "white") +
  geom_density(bw = 1, colour = "steelblue", linewidth = 1)

## NPI
summary(pd_select$npi_symptoms_0)
boxplot(pd_select$npi_symptoms_0)
ggplot(data.frame(x = pd_select$npi_symptoms_0), aes(x)) +
  geom_histogram(aes(y = after_stat(density)), bins = 12,
                 fill = "grey85", colour = "white") +
  geom_density(bw = 1, colour = "steelblue", linewidth = 1)

# Univariate analysis of unfiltered data - categorical
## Visits
summary(pd_select$visit)
ggplot(pd_select, aes(x = visit)) +
  geom_bar(aes(y = after_stat(prop), group = 1),
           fill = "steelblue") +
  labs(x = "Visit", y = "Proportion")

## Age category
summary(pd_select$agecat)
ggplot(pd_select, aes(x = agecat)) +
  geom_bar(aes(y = after_stat(prop), group = 1),
           fill = "steelblue") +
  labs(x = "Visit", y = "Proportion")

## Marital status
summary(pd_select$marital3cat)
ggplot(pd_select, aes(x = marital3cat)) +
  geom_bar(aes(y = after_stat(prop), group = 1),
           fill = "steelblue") +
  labs(x = "Visit", y = "Proportion")

## Dementia specialist
summary(pd_select$chc_04)
ggplot(pd_select, aes(x = chc_04)) +
  geom_bar(aes(y = after_stat(prop), group = 1),
           fill = "steelblue") +
  labs(x = "Visit", y = "Proportion")

# Filter for complete cases
pd_cc <-pd_select[complete.cases(pd_select), ]
nrow(pd_cc)

sum(duplicated(pd_cc))
pd_dup <- pd_cc[duplicated(pd_cc), ]

# Univariate analysis of complete case data - continuous
## Demqol
summary(pd_cc$Demqol_staff)
boxplot(pd_cc$Demqol_staff)
ggplot(data.frame(x = pd_cc$Demqol_staff), aes(x)) +
  geom_histogram(aes(y = after_stat(density)), bins = 15,
                 fill = "grey85", colour = "white") +
  geom_density(bw = 1, colour = "steelblue", linewidth = 1)
boxplot(pd_cc$Demqol_staff)

skewness(pd_cc$Demqol_staff)

var_demqol <- var(pd_cc$Demqol_staff)
sqrt(var_demqol)

q1_demqol <- quantile(pd_cc$Demqol_staff, 0.25)
iqr_demqol <- IQR(pd_cc$Demqol_staff)
length(pd_cc$Demqol_staff[pd_cc$Demqol_staff < (q1_demqol - 1.5*iqr_demqol)])

## NPI
summary(pd_cc$npi_symptoms_0)
boxplot(pd_cc$npi_symptoms_0)
ggplot(data.frame(x = pd_cc$npi_symptoms_0), aes(x)) +
  geom_histogram(aes(y = after_stat(density)), bins = 12,
                 fill = "grey85", colour = "white") +
  geom_density(bw = 1, colour = "steelblue", linewidth = 1)
boxplot(pd_cc$npi_symptoms_0)

skewness(pd_cc$npi_symptoms_0)

var_npi <- var(pd_cc$npi_symptoms_0)
sqrt(var_npi)

q3_npi <- quantile(pd_cc$npi_symptoms_0, 0.75)
iqr_npi <- IQR(pd_cc$npi_symptoms_0)
length(pd_cc$npi_symptoms_0[pd_cc$npi_symptoms_0 > (q3_npi + 1.5*iqr_npi)])

# Univariate analysis of complete case data - categorical
## Visits
summary(pd_cc$visit)
ggplot(pd_cc, aes(x = visit)) +
  geom_bar(aes(y = after_stat(prop), group = 1),
           fill = "steelblue") +
  labs(x = "Visit", y = "Proportion")

p <- prop.table(table(pd_cc$visit))
p[which.max(p)] 

## Age category
summary(pd_cc$agecat)
ggplot(pd_cc, aes(x = agecat)) +
  geom_bar(aes(y = after_stat(prop), group = 1),
           fill = "steelblue") +
  labs(x = "Visit", y = "Proportion")

p <- prop.table(table(pd_cc$agecat))
p[which.max(p)] 

## Marital status
summary(pd_cc$marital3cat)
ggplot(pd_cc, aes(x = marital3cat)) +
  geom_bar(aes(y = after_stat(prop), group = 1),
           fill = "steelblue") +
  labs(x = "Visit", y = "Proportion")

p <- prop.table(table(pd_cc$marital3cat))
p[which.max(p)] 

## Dementia specialist
summary(pd_cc$chc_04)
ggplot(pd_cc, aes(x = chc_04)) +
  geom_bar(aes(y = after_stat(prop), group = 1),
           fill = "steelblue") +
  labs(x = "Visit", y = "Proportion")

p <- prop.table(table(pd_cc$chc_04))
p[which.max(p)] 

# Raw vs complete cases

summary(pd_select)
summary(pd_cc)

p1 <- ggplot(mapping = aes(x = Demqol_staff)) +
  # Raw
  geom_histogram(data = pd_select,
                 aes(y = after_stat(density), fill = "Raw"),
                 binwidth = 5, boundary = 0, color = "white",
                 alpha = 0.3, position = "identity") +
  geom_density(data = pd_select, aes(color = "Raw"), linewidth = 0.7) +
  # Complete cases
  geom_histogram(data = pd_cc,
                 aes(y = after_stat(density), fill = "Complete cases"),
                 binwidth = 5, boundary = 0, color = "white",
                 alpha = 0.3, position = "identity") +
  geom_density(data = pd_cc, aes(color = "Complete cases"), linewidth = 0.7) +
  scale_fill_manual(values  = c("Raw" = "blue", "Complete cases" = "orange"),
                    name = NULL, guide = "none") +
  scale_color_manual(values = c("Raw" = "blue", "Complete cases" = "orange"),
                     name = NULL, guide = "none") +
  labs(title = "Quality of life", x = "DEMQOL (staff)", y = "Density") +
  theme_minimal(base_size = 10) +
  theme(panel.grid.minor = element_blank())


p2 <- ggplot(mapping = aes(y = ifelse(is.na(visit), "NA", as.character(visit)))) +
  geom_bar(data = pd_select,
           aes(x = after_stat(prop), group = 1, fill = "Raw"),
           width = 0.4, just = 0, color = "white") +
  geom_bar(data = pd_cc,
           aes(x = after_stat(prop), group = 1, fill = "Complete cases"),
           width = 0.4, just = 1, color = "white") +
  scale_y_discrete(
    limits = rev(c("0", "1", "2", "3", "4", "NA")),
    labels = rev(c("No visits", "≤4.5", "<8.8", "<13.5", "13.5+", "NA"))
  ) +
  scale_x_continuous(labels = scales::percent_format(accuracy = 1)) +
  scale_fill_manual(values = c("Raw" = "blue", "Complete cases" = "orange"),
                    breaks = c("Raw", "Complete cases"),
                    name = NULL) +
  labs(title = "Family carer visits per month", x = "Proportion", y = NULL) +
  theme_minimal(base_size = 10) +
  theme(panel.grid.minor = element_blank(),
        panel.grid.major.y = element_blank())

p3 <- ggplot(mapping = aes(x = npi_symptoms_0)) +
  # Raw
  geom_histogram(data = pd_select,
                 aes(y = after_stat(density), fill = "Raw"),
                 binwidth = 1, boundary = -0.5, color = "white",
                 alpha = 0.3, position = "identity") +
  geom_density(data = pd_select, aes(color = "Raw"), linewidth = 0.7) +
  # Complete cases
  geom_histogram(data = pd_cc,
                 aes(y = after_stat(density), fill = "Complete cases"),
                 binwidth = 1, boundary = -0.5, color = "white",
                 alpha = 0.3, position = "identity") +
  geom_density(data = pd_cc, aes(color = "Complete cases"), linewidth = 0.7) +
  scale_fill_manual(values  = c("Raw" = "blue", "Complete cases" = "orange"),
                    name = NULL, guide = "none") +
  scale_color_manual(values = c("Raw" = "blue", "Complete cases" = "orange"),
                     name = NULL, guide = "none") +
  labs(title = "Neuropsychiatric symptoms", x = "NPI symptoms (baseline)",
       y = "Density") +
  theme_minimal(base_size = 10) +
  theme(panel.grid.minor = element_blank())

p4 <- ggplot(mapping = aes(y = ifelse(is.na(agecat), "NA", as.character(agecat)))) +
  geom_bar(data = pd_select,
           aes(x = after_stat(prop), group = 1, fill = "Raw"),
           width = 0.4, just = 0, color = "white") +
  geom_bar(data = pd_cc,
           aes(x = after_stat(prop), group = 1, fill = "Complete cases"),
           width = 0.4, just = 1, color = "white") +
  scale_y_discrete(
    limits = rev(c("0", "1", "2", "3", "4", "NA")),
    labels = rev(c("< 75", "75-79", "80-84", "85-89", "90+", "NA"))
  ) +
  scale_x_continuous(labels = scales::percent_format(accuracy = 1)) +
  scale_fill_manual(values = c("Raw" = "blue", "Complete cases" = "orange"),
                    breaks = c("Raw", "Complete cases"),
                    name = NULL) +
  labs(title = "Age category", x = "Proportion", y = NULL) +
  theme_minimal(base_size = 10) +
  theme(panel.grid.minor = element_blank(),
        panel.grid.major.y = element_blank())

p5 <- ggplot(mapping = aes(y = ifelse(is.na(marital3cat), "NA", as.character(marital3cat)))) +
  geom_bar(data = pd_select,
           aes(x = after_stat(prop), group = 1, fill = "Raw"),
           width = 0.4, just = 0, color = "white") +
  geom_bar(data = pd_cc,
           aes(x = after_stat(prop), group = 1, fill = "Complete cases"),
           width = 0.4, just = 1, color = "white") +
  scale_y_discrete(
    limits = rev(c("0", "1", "2", "NA")),
    labels = rev(c("Married/comm. law", "Single/sep./div.", "Widowed", "NA"))
  ) +
  scale_x_continuous(labels = scales::percent_format(accuracy = 1)) +
  scale_fill_manual(values = c("Raw" = "blue", "Complete cases" = "orange"),
                    breaks = c("Raw", "Complete cases"),
                    name = NULL) +
  labs(title = "Marital status", x = "Proportion", y = NULL) +
  theme_minimal(base_size = 10) +
  theme(panel.grid.minor = element_blank(),
        panel.grid.major.y = element_blank())

p6 <- ggplot(mapping = aes(y = ifelse(is.na(chc_04), "NA", as.character(chc_04)))) +
  geom_bar(data = pd_select,
           aes(x = after_stat(prop), group = 1, fill = "Raw"),
           width = 0.4, just = 0, color = "white") +
  geom_bar(data = pd_cc,
           aes(x = after_stat(prop), group = 1, fill = "Complete cases"),
           width = 0.4, just = 1, color = "white") +
  scale_y_discrete(
    limits = rev(c("0", "1", "NA")),
    labels = rev(c("No", "Yes", "NA"))
  ) +
  scale_x_continuous(labels = scales::percent_format(accuracy = 1)) +
  scale_fill_manual(values = c("Raw" = "blue", "Complete cases" = "orange"),
                    breaks = c("Raw", "Complete cases"),
                    name = NULL) +
  labs(title = "Dementia specialist", x = "Proportion", y = NULL) +
  theme_minimal(base_size = 10) +
  theme(panel.grid.minor = element_blank(),
        panel.grid.major.y = element_blank())

(p1 | p2) / (p3 | p4) / (p5 | p6) +
  plot_layout(guides = "collect") &
  theme(legend.position = "top")

# Q-Q plot of the outcome variable
qqnorm(pd_cc$Demqol_staff, pch = 1, frame = FALSE)
qqline(pd_cc$Demqol_staff, col = "blue", lwd = 2)

# correlation test on predictor
correlation_test <-rcorr(as.matrix(pd_cc[, -1]), type = "spearman")
correlation_test

# bivariate plots - outcome variable vs predictor
b1 <- ggplot(pd_cc, aes(x = visit, y = Demqol_staff)) +
  geom_boxplot() + labs(x = "Family carer Visits", y = "Dementia Patients' QOL")

b2 <- ggplot(pd_cc, aes(x = agecat, y = Demqol_staff)) +
  geom_boxplot() + labs(x = "Age category", y = "Dementia Patients' QOL")

b3 <- ggplot(pd_cc, aes(x = marital3cat, y = Demqol_staff)) +
  geom_boxplot() + labs(x = "Marital Status", y = "Dementia Patients' QOL")

b4 <- ggplot(pd_cc, aes(x = npi_symptoms_0, y = Demqol_staff)) +
  geom_point() + labs(x = "Neuropsychiatric Symptoms", y = "Dementia Patients' QOL")

b5 <- ggplot(pd_cc, aes(x = chc_04, y = Demqol_staff)) +
  geom_boxplot()  + labs(x = "Dementia Specialist (Y/N)", y = "Dementia Patients' QOL")

(b1 | b2 | b3) / ( b4 | b5)
