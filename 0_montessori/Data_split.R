library(rsample)

#1 Load metadata

metadata <- readRDS("./output_data/metadata.RDS")


#2 Split metadata into training and testing

set.seed(123)

metadata_feno_split <- initial_split(
  metadata,
  prop = 0.8,
  strata = fenotipo)

metadata_feno_train <- training(metadata_feno_split) # training metadata

metadata_feno_test  <- testing(metadata_feno_split) # testing metadata

feno_train_id <- metadata_feno_train$identificador # training IDs
feno_test_id <- metadata_feno_test$identificador # testing IDs


#3 Safety check

table(metadata_feno_train$early_event)
table(metadata_feno_test$early_event) 

length(feno_train_id)
length(feno_test_id)

intersect(feno_train_id, feno_test_id) 


#4 Save results

saveRDS(feno_train_id, "./output_data/feno_train_id.RDS")
saveRDS(feno_test_id, "./output_data/feno_test_id.RDS")
saveRDS(metadata_feno_train, "./output_data/metadata_feno_train.RDS")
saveRDS(metadata_feno_test, "./output_data/metadata_feno_test.RDS")


rm(list = ls())
gc()