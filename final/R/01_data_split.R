# Install any missing packages used in this script, then continue
pkgs <- c("here")
missing <- pkgs[!pkgs %in% rownames(installed.packages())]
if (length(missing) > 0) install.packages(missing, repos = "https://cloud.r-project.org")

library(here)  # here() builds paths from the project root (where the .Rproj lives)

data <- readRDS(here("data", "ProjectData_2324.rds"))

# Factor (our) categorical variables
data$visit <- factor(data$visit, levels = c(0, 1, 2, 3, 4), labels = c("none", "<=4.5", "<8.8", "<13.5", ">=13.5"))

data$agecat <- factor(data$agecat, levels = c(0, 1, 2, 3, 4), labels = c("<75", "75-79", "80-84", "85-89", "90+"))

# widowed first = reference category (largest group); codes: 2 = widowed, 0 = married, 1 = single/sep/div
data$marital3cat <- factor(data$marital3cat, levels = c(2, 0, 1), labels = c("widowed", "married", "single/sep/div"))

# 0/1 dummies for marital status, used in the interaction model (widowed = both 0)
data$married <- as.numeric(data$marital3cat == "married")
data$single  <- as.numeric(data$marital3cat == "single/sep/div")

data$chc_04 <- factor(data$chc_04, levels = c(0, 1), labels = c("no", "yes"))

# If needed, this is also a categorical var
# data$spd_02 <- factor(data$spd_02, levels = c(1, 2), labels = c("male", "female")) 

# Ensures we use the same split
set.seed(2026)

n <- nrow(data)
# Perform 80/20 split randomly, would have been grouped if we needed for prediction
train_rows <- sample(1:n, size = round(0.8 * n))

train <- data[train_rows, ]    
test  <- data[-train_rows, ]  

# Check sizes and that no resident ends up in both sets
nrow(train); nrow(test)
length(intersect(train$r_id, test$r_id))  

# Note: incomplete cases are not removed yet (done in 02_model_training.R); all columns are still included
saveRDS(train, here("data", "train.rds"))
saveRDS(test,  here("data", "test.rds"))
