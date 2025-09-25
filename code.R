Loading required packages
library(tidyverse)    # For data manipulation & visualization
library(ggplot2)      # For plotting
library(psych)        # For descriptive stats
library(car)          # For regression diagnostics
library(corrplot)     # For correlation visualization

# -------------------------------
# 1. Loading Data
# -------------------------------
library(readr)
nba <- read_csv("C:/Users/Admin/Desktop/R/NBA_Player_Stats.csv")
View(nba)

# Quick view of the data
head(nba)
str(nba)
summary(nba)

# -------------------------------
# Data Quality Checks
# -------------------------------

# Checking total missing values per column
colSums(is.na(nba))

# Percentage of missing values
round(colSums(is.na(nba)) / nrow(nba) * 100, 2)

# Check duplicates
dup_count <- sum(duplicated(nba))
dup_count

# Show duplicate rows
nba[duplicated(nba), ]

# Remove duplicates
nba <- nba %>% distinct()

# After cleaning, recheck dimensions
dim(nba)


# -------------------------------
# Data Preparation
# -------------------------------

# Keep only variables relevant to hypotheses
nba_clean <- nba %>%
  select(Player, Pos, MP, `FG%`, PTS, Year) %>%
  filter(!is.na(`FG%`), !is.na(MP), !is.na(PTS))

# Create a Position group: Guard vs Forward vs Others
nba_clean <- nba_clean %>%
  mutate(PosGroup = case_when(
    Pos %in% c("PG", "SG") ~ "Guard",
    Pos %in% c("SF", "PF") ~ "Forward",
    TRUE ~ "Center/Other"
  ))

# Quick check
summary(nba_clean)
table(nba_clean$PosGroup)

# -------------------------------
# Descriptive Statistics
# -------------------------------

# Loading helper package
library(psych)

# Basic summary
summary(nba_clean)

# More detailed descriptive stats
describe(nba_clean %>% select(MP, `FG%`, PTS))

# Grouped stats: mean PTS by position group
nba_clean %>%
  group_by(PosGroup) %>%
  summarise(
    mean_pts = mean(PTS, na.rm = TRUE),
    sd_pts   = sd(PTS, na.rm = TRUE),
    median_pts = median(PTS, na.rm = TRUE),
    n = n()
  )

# Distribution visualization
ggplot(nba_clean, aes(x = PTS)) +
  geom_histogram(bins = 30, fill = "blue", alpha = 0.6) +
  labs(title = "Distribution of Points per Game", x = "Points per Game", y = "Count") +
  theme_minimal()

ggplot(nba_clean, aes(x = MP)) +
  geom_histogram(bins = 30, fill = "green", alpha = 0.6) +
  labs(title = "Distribution of Minutes per Game", x = "Minutes per Game", y = "Count") +
  theme_minimal()

ggplot(nba_clean, aes(x = `FG%`)) +
  geom_histogram(bins = 30, fill = "orange", alpha = 0.6) +
  labs(title = "Distribution of Field Goal %", x = "Field Goal %", y = "Count") +
  theme_minimal()


# -------------------------------
# Hypothesis Testing & Analysis
# -------------------------------

# H1: Minutes per game and FG% are significant predictors of PTS
# --------------------------------------------------------------
model1 <- lm(PTS ~ MP + `FG%`, data = nba_clean)
summary(model1)

# Checking multicollinearity (VIF)
car::vif(model1)

# Residual diagnostics plot
par(mfrow = c(2,2))
plot(model1)
par(mfrow = c(1,1))


# H2: Guards score more on average than Forwards
# --------------------------------------------------------------
# First, filter only Guards and Forwards
nba_guard_forward <- nba_clean %>%
  filter(PosGroup %in% c("Guard", "Forward"))

# Compare means with t-test
t_test_result <- t.test(PTS ~ PosGroup, data = nba_guard_forward)
t_test_result

# Boxplot visualization
ggplot(nba_guard_forward, aes(x = PosGroup, y = PTS, fill = PosGroup)) +
  geom_boxplot(alpha = 0.7) +
  labs(title = "Points per Game by Position Group (Guards vs Forwards)",
       x = "Position Group", y = "Points per Game") +
  theme_minimal()


# H3: Correlation between Minutes per Game and Points per Game
# --------------------------------------------------------------
cor_test <- cor.test(nba_clean$MP, nba_clean$PTS)
cor_test

# Scatterplot with regression line
ggplot(nba_clean, aes(x = MP, y = PTS)) +
  geom_point(alpha = 0.3, color = "blue") +
  geom_smooth(method = "lm", color = "red", se = TRUE) +
  labs(title = "Correlation between Minutes per Game and Points per Game",
       x = "Minutes per Game (MP)", y = "Points per Game (PTS)") +
  theme_minimal()


# -------------------------------
# Correlation Matrix
# -------------------------------
# Only numeric columns relevant for scoring
nba_corr <- nba_clean %>%
  select(MP, `FG%`, PTS)

cor_matrix <- cor(nba_corr)
corrplot::corrplot(cor_matrix, method = "circle", type = "upper", 
                   addCoef.col = "black", tl.cex = 0.9)

