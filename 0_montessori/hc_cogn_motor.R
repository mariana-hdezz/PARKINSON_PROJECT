library(cluster)
library(factoextra)
library(dplyr)
library(corrplot)
library(ggplot2)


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

# Imputation to asses for NA's

metadata_cog_motor <- metadata_cog_motor %>%
  mutate(across(everything(), ~ replace(.x, is.na(.x), median(.x, na.rm = TRUE))))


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
  main = "CLUSTERING JERÁRQUICO COGNITIVE AND MOTOR VARIABLES"
)

rect.hclust(metadata_cog_motor_clus,
            k = 2,
            border = "purple") # bottom up approach

# Tree of clusters

clusters <- cutree(metadata_cog_motor_clus, k = 2)

# Observe how many patients in each cluster

table(clusters)

# Convert cluster object as data frame

cluster_df <- 
  data.frame(cluster = clusters) %>% 
  rownames_to_column("identificador")

# Join original metadata with clusters
  
metadata_clusters <- 
  metadata %>% 
  as.data.frame() %>% 
  left_join(cluster_df, by = "identificador")


metadata_clusters %>% 
  count(cluster, fenotipo) %>% 
  group_by(cluster) %>% 
  mutate(proportion_by_cluster = n / sum(n)* 100) %>% 
  ungroup() %>% 
  group_by(fenotipo) %>% 
  mutate(proportion_by_onset = n / sum(n)) 


table(metadata_clusters$cluster, metadata_clusters$fenotipo)

#5 Cluster evaluation -----------------------------------------------------

# Silhouette

sil <- silhouette(clusters, metadata_cog_motor_dis)
mean(sil[, "sil_width"]) # Average silhouette width


#6 Principal Component Analysis -------------------------------------------

pca_cog_motor <- prcomp(metadata_cog_motor_norm) # PCA object

summary(pca_cog_motor) # Visualize variance

pca_df <- as.data.frame(pca_cog_motor$x) %>%
  rownames_to_column("identificador") %>%
  left_join(cluster_df, by = "identificador")


pca_cog_motor_plot <- ggplot(pca_df, aes(x = PC1, y = PC2, color = factor(cluster))) +
  geom_point(size = 3) +
  stat_ellipse() +
  ggrepel::geom_text_repel(aes(label = identificador), size = 2.5) +
  labs(
    title = "PCA - Motor and cognitive scores",
    x = "PC1",
    y = "PC2",
    color = "Cluster"
  ) +
  theme_classic()

# Variables that contribute to PC1
sort(abs(pca_cog_motor$rotation[, "PC1"]), decreasing = TRUE)

pca_cog_motor$rotation[, "PC1"] # Contribution direction

fviz_contrib(pca_cog_motor, choice = "var", axes = 1) # Variable contribution plot




#7 Correlation matrix -----------------------------------------------------

cor_matrix <- cor(metadata_cog_motor_norm, method = "pearson")

# Correlation heatmap


cor_matrix %>%
  as.data.frame() %>%
  rownames_to_column("variable1") %>%
  pivot_longer(cols = -variable1,
               names_to = "variable2",
               values_to = "correlation") %>%
  ggplot(aes(x = variable1, y = variable2, fill = correlation)) +
  geom_tile() +
  geom_text(aes(label = round(correlation, 2)), size = 3) +
  scale_fill_distiller(palette = "Spectral") +
  labs(title = "Correlation matrix - Motor and cognitive tests",
       x = NULL,
       y = NULL,
       fill = "Pearson's") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))





