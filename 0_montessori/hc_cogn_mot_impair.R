library(cluster)
library(factoextra)
library(dplyr)
library(corrplot)
library(ggplot2)


#1 Read pre-saved metadata ---------------------------------------------------

metadata <- readRDS("./output_data/metadata.RDS")



#2 Select motor and cognitive impairment variables -------------------------

metadata_impairment <- metadata %>%
  dplyr::select(
    identificador,
    updrs3,
    estadio,
    atencion_mt,
    memoria,
    f_visuoespaciales,
    f_ejecutivas,
    lenguaje
  ) %>%
  column_to_rownames("identificador")


colSums(is.na(metadata_impairment)) # Search for NA's


# Imputation to asses for NA's

metadata_impairment <- metadata_impairment %>%
  mutate(updrs3 = replace(updrs3, is.na(updrs3), median(updrs3, na.rm = TRUE)))

colSums(is.na(metadata_impairment)) # Verify imputation


#4 Hierarchical Clustering ---------------------------------------------------

# Convert ordinal variables to ordered factors

metadata_impairment <- metadata_impairment %>%
  mutate(estadio = ordered(estadio), across(
    c(
      atencion_mt,
      memoria,
      f_visuoespaciales,
      f_ejecutivas,
      lenguaje
    ),
    ~ ordered(.x, levels = c(
      "no afectada", "afectada 1DE", "afectada 2DE"
    ))
  ))


# Distance matrix between samples

metadata_impairment_dis <- daisy(metadata_impairment, metric = "gower")


# Hierarchical clustering

metadata_impairment_clus <- hclust(metadata_impairment_dis, method = "complete")


# Select optimal number of clusters

fviz_nbclust(
  metadata_impairment_dis,
  FUNcluster = hcut,
  method = "silhouette",
  hc_method = "complete"
)


#3 Clustering characteristics ------------------------------------------


# Dendrogram

plot(
  metadata_impairment_clus,
  labels = FALSE,
  hang = -1,
  main = "CLUSTERING JERÁRQUICO - MOTOR AND COGNITIVE IMPAIRMENTS"
)

rect.hclust(metadata_impairment_clus,
            k = 3,
            border = "purple") # bottom up approach

# Tree of clusters

clusters <- cutree(metadata_impairment_clus, k = 3)

# Observe how many patients in each cluster

table(clusters)

# Convert cluster object as data frame

cluster_df_imp <- 
  data.frame(cluster = clusters) %>% 
  rownames_to_column("identificador")

# Join original metadata with clusters

metadata_clusters_imp <- 
  metadata %>% 
  as.data.frame() %>% 
  left_join(cluster_df_imp, by = "identificador")

sum(metadata_clusters_imp$cluster == 2)

names(clusters[clusters == 2])

metadata_clusters_imp[clusters == 2, ]



metadata_impairment[clusters %in% c(2, 3), ]




metadata_clusters_func %>% 
  count(cluster, onset_group) %>% 
  group_by(cluster) %>% 
  mutate(proportion_by_cluster = n / sum(n)* 100) %>% 
  ungroup() %>% 
  group_by(onset_group) %>% 
  mutate(proportion_by_onset = n / sum(n)) 


table(metadata_clusters_func$cluster, metadata_clusters_func$onset_group)

#5 Cluster evaluation -----------------------------------------------------

# Silhouette

sil <- silhouette(clusters, metadata_func_dis)
mean(sil[, "sil_width"]) # Average silhouette width


#6 Principal Component Analysis -------------------------------------------

pca_metadata_func <- prcomp(metadata_func_norm) # PCA object

summary(pca_metadata_func) # Visualize variance

pca_func_df <- as.data.frame(pca_metadata_func$x) %>%
  rownames_to_column("identificador") %>%
  left_join(metadata_clusters_func, by = "identificador")

set.seed(123)

pca_metadata_func_plot <- ggplot(pca_func_df, aes(
  x = PC1,
  y = PC2,
  color = factor(cluster)
)) +
  geom_point(size = 3) +
  stat_ellipse() +
  ggrepel::geom_text_repel(aes(label = identificador), size = 2.5) +
  labs(
    title = "PCA - Functional scores",
    x = "PC1",
    y = "PC2",
    color = "Cluster"
  ) +
  theme_classic()

# Variables that contribute to PC1
sort(abs(pca_metadata_func$rotation[, "PC1"]), decreasing = TRUE)

pca_metadata_func$rotation[, "PC1"] # Contribution direction

fviz_contrib(pca_metadata_func, choice = "var", axes = 1)# Variable contribution plot


# Functional scores by cluster

metadata_clusters_func %>%
  group_by(cluster) %>%
  summarise(across(
    c(sy_e, brief_mi_est, brief_bri_est, abas_con, abas_soc, abas_pra),
    ~ median(.x, na.rm = TRUE)
  ))

summary(pca_metadata_func)

#7 Correlation matrix -----------------------------------------------------

cor_matrix_func <- cor(metadata_func, method = "spearman")

# Correlation heatmap


cor_matrix_func %>%
  as.data.frame() %>%
  rownames_to_column("variable1") %>%
  pivot_longer(cols = -variable1,
               names_to = "variable2",
               values_to = "correlation") %>%
  ggplot(aes(x = variable1, y = variable2, fill = correlation)) +
  geom_tile() +
  geom_text(aes(label = round(correlation, 2)), size = 3) +
  scale_fill_distiller(palette = "Spectral", limits = c(-1, 1)) +
  labs(title = "Correlation matrix - Functional scores",
       x = NULL,
       y = NULL,
       fill = "Spearman's") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# Significance 







