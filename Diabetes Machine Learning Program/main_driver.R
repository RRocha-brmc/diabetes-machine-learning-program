

library(readxl)
library(tidyverse)
library(lubridate)
library(dplyr)
library(scales)
library(ggplot2)
library(tidyr)
library(stringr)
library(writexl)
library(ComplexUpset)
library(haven)
library(purrr)
library(rsample)
library(class)


#==========================================================================================================================================================
#==========================================================================================================================================================

#lab data df created

df_lab <- list.files("./lab_data", 
                     pattern = "\\.xpt$", full.names = TRUE, ignore.case = TRUE) %>%
  map(read_xpt) %>%
  reduce(full_join, by = "SEQN")

df_lab <- df_lab %>%
  select(SEQN, LBXGH, LBXMC, LBXMCHSI, URXUCR, LBXBAPCT, LBDLYMNO, LBXLYPCT, LBXMPSI, 
         LBXRDW, LBDHDD, LBXTC, LBXHSCRP, LBXSATSI, LBXSUA, LBXSCR, LBXWBCSI, LBXSHBG)

#==========================================================================================================================================================
#==========================================================================================================================================================

# demographics data df created
df_demo <- list.files("./demographics_data", 
                     pattern = "\\.xpt$", full.names = TRUE, ignore.case = TRUE) %>%
  map(read_xpt) %>%
  reduce(full_join, by = "SEQN")

df_demo <- df_demo %>%
  select(SEQN, RIAGENDR, DMDEDUC2, INDFMPIR)

#==========================================================================================================================================================
#==========================================================================================================================================================

#examination data df created
df_exam <- list.files("./examination_data", 
                      pattern = "\\.xpt$", full.names = TRUE, ignore.case = TRUE) %>%
  map(read_xpt) %>%
  reduce(full_join, by = "SEQN")

df_exam <- df_exam %>%
  select(SEQN, BMXBMI , BMXWAIST)

#==========================================================================================================================================================
#==========================================================================================================================================================

#alcohol use data df created
df_alc <- list.files("./questionaire_data/alc_data", 
                      pattern = "\\.xpt$", full.names = TRUE, ignore.case = TRUE) %>%
  map(read_xpt) %>%
  reduce(full_join, by = "SEQN")

df_alc <- df_alc %>%
  select(SEQN, ALQ111, ALQ121, ALQ130, ALQ142)

#==========================================================================================================================================================
#==========================================================================================================================================================

# Food Insecurity dataframe
df_foodsec <- list.files("./questionaire_data/food_security_data", 
                     pattern = "\\.xpt$", full.names = TRUE, ignore.case = TRUE) %>%
  map(read_xpt) %>%
  reduce(full_join, by = "SEQN")

df_foodsec <- df_foodsec %>%
  select(SEQN, FSD032C, FSDAD)

#==========================================================================================================================================================
#==========================================================================================================================================================

# Mental health dataframe
df_mentalhealth <- list.files("./questionaire_data/mental_health_data", 
                         pattern = "\\.xpt$", full.names = TRUE, ignore.case = TRUE) %>%
  map(read_xpt) %>%
  reduce(full_join, by = "SEQN")

df_mentalhealth <- df_mentalhealth %>%
  select(SEQN, DPQ010, DPQ020, DPQ030, DPQ040, DPQ050, DPQ060, DPQ070, DPQ080, DPQ090)

# Total Depression Scoring Column 
df_mentalhealth <- df_mentalhealth %>%
  mutate(
    across( c(DPQ010, DPQ020, DPQ030, DPQ040, DPQ050, DPQ060, DPQ070, DPQ080, DPQ090), ~ if_else(.x %in% 0:3,
                                                                                                 as.numeric(.x), NA_real_)),
    total_depression_score = rowSums(
      pick(DPQ010, DPQ020, DPQ030, DPQ040, DPQ050, DPQ060, DPQ070, DPQ080, DPQ090),
      na.rm = FALSE
    )
  )

df_mentalhealth_clean <- df_mentalhealth %>%
  select(SEQN,total_depression_score)

#==========================================================================================================================================================
#==========================================================================================================================================================

# physical health dataframe
df_physicalhealth <- list.files("./questionaire_data/physical_health_data", 
                              pattern = "\\.xpt$", full.names = TRUE, ignore.case = TRUE) %>%
  map(read_xpt) %>%
  reduce(full_join, by = "SEQN")

df_physicalhealth <- df_physicalhealth %>%
  select(SEQN, PAD790Q, PAD790U, PAD800, PAD810Q, PAD810U, PAD820, PAD680)


weekly_minutes <- function(frequency, unit, duration){
  case_when(
    frequency == 0 ~ 0,
    is.na(frequency) | is.na(unit) | is.na(duration) ~ NA_real_,
    frequency %in% c(7777,9999) |
      duration %in% c(7777, 9999) ~ NA_real_,
    unit == "D" ~ frequency * 7 * duration,
    unit == "W" ~ frequency * duration,
    unit =="M" ~ frequency * 12 / 52 * duration,
    unit == "Y" ~ frequency / 52 * duration,
    TRUE ~ NA_real_
  )
}

# Creating new Physical Activity Column (Active Minutes Per Week)
df_physicalhealth <- df_physicalhealth %>%
  mutate(weekly_activity_minutes = weekly_minutes(PAD790Q, PAD790U, PAD800) + weekly_minutes(PAD810Q, PAD810U, PAD820))


df_physicalhealth_clean <- df_physicalhealth %>%
  select(SEQN ,weekly_activity_minutes) %>%
  drop_na()
#==========================================================================================================================================================
#==========================================================================================================================================================

# sleep disorders dataframe
df_sleepdisorders <- list.files("./questionaire_data/sleep_disorders_data", 
                                pattern = "\\.xpt$", full.names = TRUE, ignore.case = TRUE) %>%
  map(read_xpt) %>%
  reduce(full_join, by = "SEQN")

df_sleepdisorders <- df_sleepdisorders %>%
  select(SEQN, SLD012)
#==========================================================================================================================================================
#==========================================================================================================================================================

# smoking habits dataframe
df_smoking <- list.files("./questionaire_data/smoking_data", 
                                pattern = "\\.xpt$", full.names = TRUE, ignore.case = TRUE) %>%
  map(read_xpt) %>%
  reduce(full_join, by = "SEQN")

df_smoking <- df_smoking %>%
  select(SEQN, SMQ020, SMQ040)


df_smoking <- df_smoking %>%
  mutate(
    smoking_status = case_when(
      SMQ020 == 2                       ~ 0,  # Answer "No" to "Smoked at least 100 cigarettes in life" automatically is "never smoked" - 0.
      
      SMQ020 == 1 & SMQ040 == 3         ~ 1,  # Answer "Yes" to "Smoked at least 100 cigarettes in life" and does not smoke cigarettes 
      # anymore is classified as "former smoker" - 1 .
      
      SMQ020 == 1 & SMQ040 %in% c(1, 2) ~ 2,  # Answer "Yes" to "Smoked at least 100 cigarettes in life" and smokes some days or every day 
      # is classified as a "current smoker" - 2. 
      .default                          = NA_real_
    )
  )

df_smoking_clean <- df_smoking %>%
  select(SEQN, smoking_status) %>%
  drop_na()

#==========================================================================================================================================================
#==========================================================================================================================================================

# Final join
tables <- list(
  df_lab,              # your base table
  df_demo,
  df_exam,                # etc.
  df_alc,
  df_foodsec,
  df_mentalhealth_clean,
  df_physicalhealth_clean,
  df_sleepdisorders,
  df_smoking_clean
)


df_all <- reduce(tables, left_join, by = "SEQN")

df_all <- df_all %>%
  drop_na()

summary(df_all)

# for NAs in df_all columns
NA_DF <- df_all %>%
  summarise(across(everything(), ~sum(is.na(.))))


#================================================================================================================================
#================================================================================================================================
# Continuous values

df_cont_vals <- df_all %>%
  select(SEQN, LBXGH, LBXMC, LBXMCHSI, URXUCR, LBXBAPCT, LBDLYMNO, LBXLYPCT, LBXMPSI, 
         LBXRDW, LBDHDD, LBXTC, LBXHSCRP, LBXSATSI, LBXSUA, LBXSCR, LBXWBCSI, 
         LBXSHBG, INDFMPIR, BMXBMI, BMXWAIST, weekly_activity_minutes, SLD012, total_depression_score)

# Reclassify A1c values as three new target columns using 0 (no) or 1 (yes)

col_targets <- df_cont_vals %>%
  transmute(
    SEQN,
    normal = as.integer(LBXGH < 5.7),
    prediabetes = as.integer(LBXGH >= 5.7 & LBXGH < 6.5),
    diabetes = as.integer(LBXGH >= 6.5),
    target = case_when(
      LBXGH < 5.7 ~ "normal",
      LBXGH >= 5.7 & LBXGH < 6.5 ~ "prediabetes",
      LBXGH >= 6.5 ~ "diabetes",
      TRUE ~ NA_character_
    )
  ) %>%
  mutate(
    target = factor(
      target,
      levels = c("normal", "prediabetes", "diabetes")
    )
  )


# Binary recoding
df_binary <- df_all %>%
  select(SEQN, RIAGENDR)
df_binary <- df_binary %>%
  mutate(
    RIAGENDR = case_when(
      RIAGENDR == 1 ~ 0,
      RIAGENDR == 2 ~ 1,
      TRUE ~ NA_real_
    )
  )


# Nominal encoding
df_nominal <- df_all %>%
  select(SEQN, smoking_status)

library(fastDummies)
df_nominal_encoded <- df_nominal %>%
  mutate(smoking_status = factor(
    smoking_status,
    levels = c(0, 1, 2),
    labels = c("Never", "Former", "Current")
  )) %>%
  dummy_cols(
    select_columns = "smoking_status",
    remove_first_dummy = FALSE,
    remove_selected_columns = TRUE
  )


#Ordinal standardization
df_ordinal <- df_all %>%
  select(SEQN, DMDEDUC2, ALQ121, ALQ130, ALQ142, FSD032C, FSDAD)

df_ordinal <- df_ordinal %>%
  mutate(
    ALQ121 = na_if(ALQ121, 77),
    ALQ121 = na_if(ALQ121, 99),
    
    ALQ130 = na_if(ALQ130, 777),
    ALQ130 = na_if(ALQ130, 999),
    
    ALQ142 = na_if(ALQ142, 77),
    ALQ142 = na_if(ALQ142, 99)
  )
df_ordinal <- df_ordinal %>%
  drop_na() %>%
  mutate(across(-SEQN, ~ as.numeric(scale(.x))))
#================================================================================================================================
#================================================================================================================================
#Experiment 1: Standardization of continuous variables
df_E1_CVs <- df_cont_vals %>%
  mutate(across(-SEQN, ~ as.numeric(scale(.x)))) %>%
  full_join(col_targets, by = "SEQN")


#================================================================================================================================
#================================================================================================================================
#Experiment 2: Yeo-Johnson transformation of continuous variables
library(bestNormalize)

df_E2_CVs <- df_cont_vals %>%
  select(-LBXGH) %>%
  mutate(across(
    .cols = -SEQN,
    .fns = ~ predict(yeojohnson(.x, standardize = FALSE))
  ))

#================================================================================================================================
#================================================================================================================================
#Experiment 3: Standardization of Yeo-Johnson transformed continuous variables
df_E3_CVs <- df_E2_CVs %>%
  mutate(across(-SEQN, ~ as.numeric(scale(.x))))
#================================================================================================================================
#================================================================================================================================

 

#================================================================================================================================
# Experiment 1
df_model_E1 <- list(df_nominal_encoded, df_ordinal, df_E1_CVs, df_binary) %>%
  reduce(inner_join, by = "SEQN") %>%
  select(-LBXGH, -normal, -prediabetes, -diabetes)

# Experiment 2
df_model_E2 <- list(df_nominal_encoded, df_ordinal, df_E2_CVs, df_binary, col_targets) %>%
  reduce(inner_join, by = "SEQN") %>%
  select(-normal, -prediabetes, -diabetes)

# Experiment 3
df_model_E3 <- list(df_nominal_encoded, df_ordinal, df_E3_CVs, df_binary, col_targets) %>%
  reduce(inner_join, by = "SEQN") %>%
  select(-normal, -prediabetes, -diabetes)

 
#==============================================================================================

# EXPERIMENT 1
library(dplyr)
library(FNN)
set.seed(67)


target_col <- "target"

id_col     <- "SEQN"

# 1. Split 80/20
train_idx     <- sample(
  seq_len(nrow(df_model_E1)), 
  size = floor(0.8 * nrow(df_model_E1))
)

train_df      <- df_model_E1[train_idx, ]
validation_df <- df_model_E1[-train_idx, ]

# 2. # Separate target and predictors

train_y      <- as.factor(train_df[[target_col]])
validation_y <- as.factor(validation_df[[target_col]])

train_x <- train_df %>%
  select(-any_of(c(id_col, target_col)))

validation_x <- validation_df %>%
  select(-any_of(c(id_col, target_col)))


# 3. Confirm SEQN and target are gone
id_col     %in% names(train_x)        # should be FALSE
target_col %in% names(train_x)        # should be FALSE
id_col     %in% names(validation_x)   # should be FALSE

# 4. Check predictors are ready for kNN
sum(is.na(train_x))                           # should be 0
sum(is.na(validation_x))                      # should be 0
all(sapply(train_x, is.numeric))              # should be TRUE
names(train_x)[sapply(train_x, sd) == 0]      # constant columns (drop if any)

# 5. Regression kNN
library(class)

fit <- knn(
  train = as.matrix(train_x),
  test = as.matrix(validation_x),
  cl = train_y,
  k = 100
)

pred_y <- fit

# 6. Evaluate
library(caret)

# Ensure both factors have identical class levels
pred_y <- factor(
  pred_y,
  levels = levels(validation_y)
)

# Confusion matrix
confusionMatrix(
  data = pred_y,
  reference = validation_y
)


# 7. 
results <- confusionMatrix(
  data = pred_y,
  reference = validation_y
)

# Overall accuracy
results$overall["Accuracy"]

# Sensitivity for each class
results$byClass[, "Sensitivity"]

# Specificity for each class
results$byClass[, "Specificity"]

# Balanced accuracy for each class
results$byClass[, "Balanced Accuracy"]


#========================================================================================


library(class)
library(caret)
library(dplyr)
library(purrr)

set.seed(67)

# Function to calculate multiclass balanced accuracy
get_balanced_accuracy <- function(actual, predicted) {
  
  cm <- confusionMatrix(
    data = factor(predicted, levels = levels(actual)),
    reference = actual
  )
  
  mean(cm$byClass[, "Sensitivity"], na.rm = TRUE)
}


# 1. Calculate baseline performance

baseline_pred <- class::knn(
  train = as.matrix(train_x),
  test = as.matrix(validation_x),
  cl = train_y,
  k = 100
)

baseline_ba <- get_balanced_accuracy(
  validation_y,
  baseline_pred
)


# 2. Calculate permutation importance

set.seed(67)

n_repeats <- 30

importance_results <- map_dfr(names(validation_x), function(variable) {
  
  permuted_scores <- replicate(n_repeats, {
    
    # Copy validation data
    permuted_x <- validation_x
    
    # Randomly shuffle one predictor
    permuted_x[[variable]] <- sample(
      permuted_x[[variable]]
    )
    
    # Predict using shuffled predictor
    permuted_pred <- class::knn(
      train = as.matrix(train_x),
      test = as.matrix(permuted_x),
      cl = train_y,
      k = 100
    )
    
    # Calculate balanced accuracy
    get_balanced_accuracy(
      validation_y,
      permuted_pred
    )
  })
  
  data.frame(
    Variable = variable,
    Importance = baseline_ba - mean(permuted_scores),
    SD = sd(permuted_scores)
  )
})


# 3. Rank variables by importance

importance_results <- importance_results %>%
  arrange(desc(Importance))

print(importance_results)

#==========================================================================
#==========================================================================


# EXPERIMENT 2 - Yeo-Johnson
set.seed(67)

train_df_E2 <- df_model_E2[train_idx, ]
validation_df_E2 <- df_model_E2[-train_idx, ]

train_y_E2 <- as.factor(train_df_E2$target)
validation_y_E2 <- as.factor(validation_df_E2$target)

train_x_E2 <- train_df_E2 %>%
  select(-SEQN, -target)

validation_x_E2 <- validation_df_E2 %>%
  select(-SEQN, -target)

fit_E2 <- knn(
  train = as.matrix(train_x_E2),
  test = as.matrix(validation_x_E2),
  cl = train_y_E2,
  k = 100
)

pred_y_E2 <- factor(
  fit_E2,
  levels = levels(validation_y_E2)
)

results_E2 <- confusionMatrix(
  data = pred_y_E2,
  reference = validation_y_E2
)

print(results_E2)
#==========================================================================
#==========================================================================

# EXPERIMENT 3 - Yeo-Johnson + Standardization
set.seed(67)

train_df_E3 <- df_model_E3[train_idx, ]
validation_df_E3 <- df_model_E3[-train_idx, ]

train_y_E3 <- as.factor(train_df_E3$target)
validation_y_E3 <- as.factor(validation_df_E3$target)

train_x_E3 <- train_df_E3 %>%
  select(-SEQN, -target)

validation_x_E3 <- validation_df_E3 %>%
  select(-SEQN, -target)

fit_E3 <- knn(
  train = as.matrix(train_x_E3),
  test = as.matrix(validation_x_E3),
  cl = train_y_E3,
  k = 100
)

pred_y_E3 <- factor(
  fit_E3,
  levels = levels(validation_y_E3)
)

results_E3 <- confusionMatrix(
  data = pred_y_E3,
  reference = validation_y_E3
)

print(results_E3)

#==========================================================================
#==========================================================================
# PERMUTATION IMPORTANCE FUNCTION

calculate_importance <- function(
    train_x, validation_x, train_y, validation_y,
    n_repeats = 30, k = 100) {

  set.seed(67)

  # Calculate baseline performance
  baseline_pred <- class::knn(
    train = as.matrix(train_x),
    test = as.matrix(validation_x),
    cl = train_y,
    k = k
  )

  baseline_ba <- get_balanced_accuracy(
    validation_y,
    baseline_pred
  )

  set.seed(67)

  # Calculate permutation importance
  importance <- map_dfr(names(validation_x), function(variable) {

    permuted_scores <- replicate(n_repeats, {

      permuted_x <- validation_x

      permuted_x[[variable]] <- sample(
        permuted_x[[variable]]
      )

      permuted_pred <- class::knn(
        train = as.matrix(train_x),
        test = as.matrix(permuted_x),
        cl = train_y,
        k = k
      )

      get_balanced_accuracy(
        validation_y,
        permuted_pred
      )
    })

    data.frame(
      Variable = variable,
      Importance = baseline_ba - mean(permuted_scores),
      SD = sd(permuted_scores)
    )
  })

  importance %>%
    arrange(desc(Importance))
}

#==========================================================================
#=========================================================================
# EXPERIMENT 2 - Predictor Importance

importance_results_E2 <- calculate_importance(
  train_x_E2,
  validation_x_E2,
  train_y_E2,
  validation_y_E2
)

print(importance_results_E2)


# EXPERIMENT 3 - Predictor Importance

importance_results_E3 <- calculate_importance(
  train_x_E3,
  validation_x_E3,
  train_y_E3,
  validation_y_E3
)

print(importance_results_E3)

# PREDICTOR IMPORTANCE PLOT FUNCTION

plot_importance <- function(results, experiment_name) {

  ggplot(
    results,
    aes(
      x = reorder(Variable, Importance),
      y = Importance
    )
  ) +
    geom_col(fill = "steelblue") +
    coord_flip() +
    labs(
      title = "kNN Predictor Importance",
      subtitle = experiment_name,
      x = "Predictor variables",
      y = "Decrease in macro-average recall"
    ) +
    geom_text(
      aes(
        label = sprintf("%.4f", Importance),
        hjust = ifelse(Importance >= 0, -0.2, 1.2)
      ),
      size = 3.5
    ) +
    scale_y_continuous(
    limits = c(-0.006, 0.012),
    breaks = seq(-0.006, 0.012, by = 0.002),
    expand = expansion(mult = c(0.02, 0.02))
) +
    theme_minimal()
}
#==========================================================================
#==========================================================================

# CREATE PREDICTOR IMPORTANCE PLOTS and store them

plot_E1 <- plot_importance(
  importance_results,
  "Experiment 1 - Standardization"
)

plot_E2 <- plot_importance(
  importance_results_E2,
  "Experiment 2 - Yeo-Johnson"
)

plot_E3 <- plot_importance(
  importance_results_E3,
  "Experiment 3 - Yeo-Johnson + Standardization"
)

# Display plots in separate windows

windows(width = 12, height = 8)
print(plot_E1)

windows(width = 12, height = 8)
print(plot_E2)

windows(width = 12, height = 8)
print(plot_E3)

#==========================================================================
#==========================================================================
# Save individual predictor importance plots as PNGs
ggsave("predictor_importance_E1.png",
       plot = plot_E1,
       width = 12, height = 8,
       dpi = 300, bg = "white")

ggsave("predictor_importance_E2.png",
       plot = plot_E2,
       width = 12, height = 8,
       dpi = 300, bg = "white")

ggsave("predictor_importance_E3.png",
       plot = plot_E3,
       width = 12, height = 8,
       dpi = 300, bg = "white")

#==========================================================================
#==========================================================================
 