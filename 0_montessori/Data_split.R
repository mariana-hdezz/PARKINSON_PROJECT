library(rsample)

#1 Load metadata

metadata <- readRDS("./output_data/metadata.RDS")


#2 Split metadata into training and testing

set.seed(123)

metadata_ep_split <- initial_split(
  metadata,
  prop = 0.8,
  strata = early_event)

metadata_ep_train <- training(metadata_ep_split) # training metadata

metadata_ep_test  <- testing(metadata_ep_split) # testing metadata

ep_train_id <- metadata_ep_train$identificador # training IDs
ep_test_id <- metadata_ep_test$identificador # testing IDs


#3 Safety check

table(metadata_ep_train$early_event)
table(metadata_ep_test$early_event) 

length(ep_train_id)
length(ep_test_id)

intersect(ep_train_id, ep_test_id) 


#4 Save results

saveRDS(ep_train_id, "./output_data/ep_train_id.RDS")
saveRDS(ep_test_id, "./output_data/ep_test_id.RDS")
saveRDS(metadata_ep_train, "./output_data/metadata_ep_train.RDS")
saveRDS(metadata_ep_test, "./output_data/metadata_ep_test.RDS")


rm(list = ls())
gc()