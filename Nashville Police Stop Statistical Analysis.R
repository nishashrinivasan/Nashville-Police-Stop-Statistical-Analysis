# Set working directory and load data
setwd("~/Downloads/STATISTICS") # Modify path based on your system
policedata <- read.csv("tn_nashville_2020_04_01.csv") # Load dataset

# Explore the dataset
dim(policedata)         # Dimensions of the dataset
ls(policedata)          # List of variables
str(policedata)         # Structure of the dataset

# 1) Chi-square test between `search_conducted` and `arrest_made`
searchbyarrest <- chisq.test(policedata$search_conducted, policedata$arrest_made)

# Print results of the chi-square test
print(searchbyarrest)          # Full chi-square test results
searchbyarrest$observed        # Observed counts
searchbyarrest$expected        # Expected counts
searchbyarrest$residuals       # Residuals
searchbyarrest$stdres          # Standardized residuals

# 2) Create categorical variables for further analysis : Racial variable to assess potential bias
policedata$subject_iswhite <- ifelse(policedata$subject_race == "white", "yes", "no")
policedata$subject_ishispanic <- ifelse(policedata$subject_race == "hispanic", "yes", "no")

# Fisher's Exact Test for `frisk_performed` and race (white or not)
fisher_white <- fisher.test(policedata$frisk_performed, policedata$subject_iswhite)
print(fisher_white)

# Fisher's Exact Test for `frisk_performed` and Hispanic variable (instead of Chi-square)
fisher_hispanic <- fisher.test(policedata$frisk_performed, policedata$subject_ishispanic)
print(fisher_hispanic)

# Chi-square test for `frisk_performed` and Hispanic variable
friskbyhispanic <- chisq.test(policedata$frisk_performed, policedata$subject_ishispanic)
print(friskbyhispanic)

# 3) Assess the contingency table for `search_conducted` and `arrest_made`
observed_table <- table(policedata$search_conducted, policedata$arrest_made)
expected_table <- searchbyarrest$expected

# Print observed and expected tables
print(observed_table)   # Observed counts
print(expected_table)   # Expected counts

# Analyze residuals
residuals_table <- searchbyarrest$residuals
std_residuals_table <- searchbyarrest$stdres
print(residuals_table)  # Residuals
print(std_residuals_table)  # Standardized residuals

# 4) Calculate Odds Ratios for frisking and race
# Fisher's test provides odds ratio and confidence intervals
print(fisher_white)  # Fisher's test results for whites
print(friskbyhispanic)  # Fisher's test results for Hispanics

# Odds ratio interpretation
cat("Odds Ratio for frisking whites:", fisher_white$estimate, "\n")
cat("Odds Ratio for frisking Hispanics:", friskbyhispanic$estimate, "\n")

table_hispanic <- table(policedata$frisk_performed, policedata$subject_ishispanic)
print(table_hispanic)

# Proportions of frisking
prop_hispanic <- prop.table(table_hispanic, 2) # Normalize by Hispanic/non-Hispanic
print(prop_hispanic)

# End of code

