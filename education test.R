# 1. Clean environment and load library
if(!require(clinfun)) install.packages("clinfun")
library(clinfun)
library(janitor)
library(dplyr)



# 2. Load Data
path <- "C:/Users/nta2311072299/Desktop/Personal/Index Images/paper/education test.csv"
df <- read.csv(path) %>% clean_names()

# 3. Define Education Order - EXACTLY as they appear in your CSV
edu_order <- c(
  'Primary/no formal education', 
  'Secondary education', 
  'Tertiary education'
)

# 4. Prepare Score Columns (Ensure they are numeric)
questions <- c(
  "simple_interest_score",
  "compound_interest_awareness_score",
  "compound_interest_calculation_score",
  "inflation_score",
  "investment_score"
)

# Force numeric and remove any rows where Education is missing or not in our list
df <- df %>%
  mutate(across(all_of(questions), ~as.numeric(as.character(.)))) %>%
  filter(what_is_your_highest_level_of_education %in% edu_order) %>%
  mutate(edu_factor = factor(what_is_your_highest_level_of_education, 
                             levels = edu_order, 
                             ordered = TRUE))

# 5. Run Test
results <- lapply(questions, function(q) {
  # Drop NAs for the specific question
  clean_df <- df[!is.na(df[[q]]), ]
  
  # Run Jonckheere-Terpstra
  # nperm=0 uses the Normal Approximation (Standard for papers)
  # If you have a small sample, change nperm to 1000 for an exact test
  jt <- jonckheere.test(clean_df[[q]], as.numeric(clean_df$edu_factor), 
                        alternative = "increasing")
  
  data.frame(
    Question = gsub("_", " ", q),
    J_Stat = jt$statistic,
    P_Value = jt$p.value,
    Significant = ifelse(jt$p.value < 0.05, "Significant", "Non-Significant")
  )
})

# 6. Final Table
final_output <- do.call(rbind, results)
final_output
