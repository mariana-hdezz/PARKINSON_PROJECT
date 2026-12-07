library(cluster)
library(factoextra)
library(dplyr)


#1 Read pre-saved metadata ---------------------------------------------------

metadata <- readRDS("./output_data/metadata.RDS")


#2 Select cognitive and motor numeric variables ------------------------------

metadata_cog_motor <- metadata %>%
  dplyr::select(
    updrs3,
    dig_dir_est,
    dig_inv_est,
    rec_inm_libre_est,
    rec_inm_claves_est,
    rec_dif_libre_est,
    rec_dif_claves_est,
    apz_promedio_est,
    apz_dif_est,
    rompecabez_est,
    abstraccion_est,
    denominacion_est,
    vocabulario_est,
    fvf_est,
    fvs_est,
    tmt_b_est,
    identificador
    
  ) %>%
  column_to_rownames("identificador")


colSums(is.na(metadata_cog_motor)) # Search for NA's


#3 Normalization ----------------------------------------------------------

metadata_cog_motor_norm <- scale(metadata_cog_motor)
summary(metadata_cog_motor_norm) # Verify normalization


# Boxplot for visual verification of normalization
norm_boxplot <- metadata_cog_motor_norm %>% 
  t() %>% 
  as.data.frame() %>% 
  rownames_to_column("variables") %>% 
  pivot_longer(cols = -variables,
               names_to = "patient",
               values_to = "value") %>% 
  ggplot(aes(x = variables, y = value)) +
  geom_boxplot()


# Exploratory heatmap
metadata_cog_motor_norm %>%
  t() %>%
  as.data.frame() %>%
  rownames_to_column("variables") %>%
  pivot_longer(cols = -variables,
               names_to = "patient",
               values_to = "value") %>%
  left_join(
    metadata %>%
      dplyr::select(onset_group, identificador),
    by = c("patient" = "identificador")
  ) %>%
  ggplot(aes(x = variables, y = onset_group, fill = value)) +
  geom_tile() +
  scale_fill_distiller(palette = "Spectral")




#4 Hierarchical Clustering ---------------------------------------------------


# Select clustering number

fviz_nbclust(metadata_cog_motor_norm, FUN = hcut, method = "silhouette")

# Distance matrix between samples

metadata_cog_motor_dis <- get_dist(metadata_cog_motor_norm, method = "euclidean")


# Clustering

metadata_cog_motor_clus <- hclust(metadata_cog_motor_dis, method = "ward.D2")



#3 Clustering characteristics ------------------------------------------


# Dendrogram

plot(
  metadata_cog_motor_clus,
  labels = FALSE,
  hang = -1,
  main = "CLUSTERING JERÁRQUICO METABRIC"
)

rect.hclust(metadata_cog_motor_clus,
            k = 3,
            border = "purple") # bottom up approach

# 3.2 Tree of clusters

clusters <- cutree(metadata_cog_motor_clus, k = 2)

# 3.2.2 Observe how many patients in each cluster

table(clusters)

# 3.3 Create object as data frame

cluster_df <- 
  data.frame(CLUSTER = clusters) %>% 
  rownames_to_column("identificador")
  
metadata_clusters <- 
  metadata %>% 
  as.data.frame() %>% 
  left_join(cluster_df, by = "identificador")



metadata_clusters %>% 
  count(CLUSTER, onset_group) %>% 
  group_by(CLUSTER) %>% 
  mutate(proportion_by_cluster = n / sum(n)* 100) %>% 
  ungroup() %>% 
  group_by(onset_group) %>% 
  mutate(proportion_by_onset = n / sum(n)) 


table(metadata_clusters$CLUSTER, metadata_clusters$onset_group)


