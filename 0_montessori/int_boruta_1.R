library(dplyr)
library(tidyr)
library(ggplot2)
library(forcats)
library(patchwork)
library(tidymodels)
library(survminer)
library(broom)
library(survival)
library(Boruta)
library(ranger)


#1 Load data

ep_train_id <- readRDS("./output_data/ep_train_id.RDS")
metadata_ep_train <- readRDS("./output_data/metadata_ep_train.RDS")


#2 Remove outcome related data and redundant variables

boruta_df <- metadata_ep_train %>%
  as.data.frame() %>%
  select(-c(
    identificador,
    onset_group,
    edad_inicio,
    tipo_ep,
    tipo_epsimple,
    edad,
    evolucion,
    evolucion_10,
    evolucion_15
    
  ))


#3 Fix any non-standard variable names

colnames(boruta_df) <- make.names(colnames(boruta_df))

boruta_df <- boruta_df %>% 
  mutate(early_event = factor(early_event))


#4 Prepare  X and Y

x_data <- boruta_df[, setdiff(colnames(boruta_df), "early_event")]

y_data <- boruta_df$early_event

x_data <- droplevels(x_data)


#5 Eliminate genes with zero variance (i.e: all = no)
variable_variance <- sapply(x_data, function(x)
{
  length(unique(x[!is.na(x)])) > 1
})

names(variable_variance[variable_variance == FALSE]) # View variables to remove


#6 Filter variables
x_data_filtered <- x_data[, variable_variance, drop = FALSE]

dim(x_data_filtered)


#7 Missing values assessment

na_count <- colSums(is.na(x_data_filtered))

sort(na_count[na_count > 0], decreasing = TRUE)

na_percentage <- colMeans(is.na(x_data_filtered)) * 100

sort(na_percentage[na_percentage > 0], decreasing = TRUE)


# Remove variables with more than 10% missing values

x_data_filtered <- x_data_filtered %>%
  select(where( ~ mean(is.na(.x)) <= 0.10))

# Median imputation for numerical variables

x_data_filtered <- x_data_filtered %>%
  mutate(across(where(is.numeric), ~ replace(.x, is.na(.x), median(.x, na.rm = TRUE))))

dim(x_data_filtered)

# Mode imputation for categorical variables

x_data_filtered <- x_data_filtered %>%
  mutate(across(where(is.factor), ~ replace(.x, is.na(.x), names(which.max(
    table(.x)
  )))))

# Verify imputation

sum(is.na(x_data_filtered))


#8 Parallel Function  ---------------------------------

impRangerClass <- function(x, y, ...) { # For categorical outcome
  
  temp_df <- as.data.frame(x)
  temp_df$target_class <- factor(y)
  
  # Combine X and Y into one dataframe for ranger
  # X corresponds to the clinical variables and Y to the binary outcome
  
  res <- ranger::ranger(
    dependent.variable.name = "target_class",
    data = temp_df,
    importance = "permutation", # Calculate variable importance 
    num.trees = 500,
    num.threads = 4,
    ...
  )
  
  return(res$variable.importance)
}

#8 Run boruta

set.seed(111)

boruta.variables <- Boruta(
  x = x_data_filtered,
  y = y_data,
  getImp = impRangerClass, 
  doTrace = 3,
  maxRuns = 500
)



#9 View Results ------------------

print(boruta.variables)

boruta.variables <- boruta.variables

# Only confirmed variables
confirmed_only <- getSelectedAttributes(boruta.variables, withTentative = FALSE)

# All selected including tentative

all_selected <- getSelectedAttributes(boruta.variables, withTentative = TRUE)
tentative_only <- setdiff(all_selected, confirmed_only)

cat(confirmed_only, sep = ", ")
cat(tentative_only, sep = ", ")


# # Define path
# out_path <- "/datos/home/marh/OSTEOSARCOMA/Final_signatures/Recurrence_bin"
# 
# # 1. Force the decision on those 22 tentative genes
# final_boruta_decided <- TentativeRoughFix(boruta.signature)
# 
# final_boruta_decided <- final_boruta_decided$finalDecision[final_boruta_decided$finalDecision == "Confirmed"]
# 
# saveRDS(boruta.signature, paste0(out_path, "/boruta_rec_bin_20.rds"))
# 
# # 2. Save the final model object
# saveRDS(final_boruta_decided, paste0(out_path, "/final_boruta_decided_rec_bin_20.rds"))
# 
# stats <- attStats(boruta.signature)

# 
# # 3. Get the names of all selected genes (Confirmed + Fixed Tentatives)
# final_gene_names <- names(final_boruta_decided)
# 
# 
# # 4. Save the gene list as a CSV
# write.csv(final_gene_names, paste0(out_path, "/final_gene_rec_bin_20.csv"), row.names = FALSE)
# 
# # 5. Export the importance values (the numbers used in your plot)
# stats <- attStats(boruta.signature)
# write.csv(stats, paste0(out_path, "/gene_importance_full_stats_rec_bin_20.csv"))
# 
# 
# # 9.- Load data ---------------------------
# 
# # Load the final decided Boruta object
# final_boruta <- readRDS(paste0(out_path, "final_boruta_decided.rds"))
# 
# # Verify it loaded correctly
# print(final_boruta)
# 
# final_boruta_decided$finalDecision
# 
# cat(final_gene_names, sep = ", ")
# 
# cat(paste0('"', names(final_boruta_decided) , '"'), sep = ", ")
