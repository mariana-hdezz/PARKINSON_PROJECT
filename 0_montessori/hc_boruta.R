library(cluster)
library(factoextra)
library(dplyr)
library(tibble)
library(corrplot)
library(ggplot2)


#1 Read pre-saved metadata ---------------------------------------------------

metadata <- readRDS("./output_data/metadata.RDS")


#2 Select functional variables ------------------------------


metadata_boruta <- metadata %>%
  as.data.frame() %>%
  dplyr::select(identificador, ledd, ld, brief_monit_tarea_est) %>% 
  filter(!identificador == "ID-414") %>% 
column_to_rownames("identificador")


colSums(is.na(metadata_boruta)) # Search for NA's

# Imputation to asses for NA's

metadata_boruta <- metadata_boruta %>%
  mutate(across(everything(), ~ replace(.x, is.na(.x), median(.x, na.rm = TRUE))))

colSums(is.na(metadata_boruta)) # Verify imputation


#3 Normalization ----------------------------------------------------------

metadata_boruta_norm <- scale(metadata_boruta)
summary(metadata_boruta_norm) # Verify normalization


# Boxplot for visual verification of normalization
norm_boxplot <- metadata_boruta_norm %>% 
  t() %>% 
  as.data.frame() %>% 
  rownames_to_column("variables") %>% 
  pivot_longer(cols = -variables,
               names_to = "patient",
               values_to = "value") %>% 
  ggplot(aes(x = variables, y = value)) +
  geom_boxplot()


# Exploratory heatmap
# metadata_boruta_norm %>%
#   t() %>%
#   as.data.frame() %>%
#   rownames_to_column("variables") %>%
#   pivot_longer(cols = -variables,
#                names_to = "patient",
#                values_to = "value") %>%
#   left_join(
#     metadata %>%
#       dplyr::select(onset_group, identificador),
#     by = c("patient" = "identificador")
#   ) %>%
#   ggplot(aes(x = variables, y = onset_group, fill = value)) +
#   geom_tile() +
#   scale_fill_distiller(palette = "Spectral")




#4 Hierarchical Clustering ---------------------------------------------------


# Select clustering number

fviz_nbclust(metadata_boruta_norm, FUN = hcut, method = "silhouette")

# Distance matrix between samples

metadata_boruta_dis <- get_dist(metadata_boruta_norm, method = "euclidian")


# Clustering

metadata_boruta_clus <- hclust(metadata_boruta_dis, method = "ward.D2")




#3 Clustering characteristics ------------------------------------------


# Dendrogram

plot(
  metadata_boruta_clus,
  labels = FALSE,
  hang = -1,
  main = "CLUSTERING JERÁRQUICO - BORUTA VARIABLES"
)

rect.hclust(metadata_boruta_clus,
            k = 3,
            border = "purple") # bottom up approach

# Tree of clusters

clusters <- cutree(metadata_boruta_clus, k = 3)

# Observe how many patients in each cluster

table(clusters)

# Convert cluster object as data frame

cluster_df_boruta <- 
  data.frame(cluster = clusters) %>% 
  rownames_to_column("identificador")

# Join original metadata with clusters

metadata_clusters_boruta <- 
  metadata %>% 
  as.data.frame() %>% 
  left_join(cluster_df_boruta, by = "identificador")


metadata_clusters_boruta %>% 
  count(cluster, onset_group) %>% 
  group_by(cluster) %>% 
  mutate(proportion_by_cluster = n / sum(n)* 100) %>% 
  ungroup() %>% 
  group_by(onset_group) %>% 
  mutate(proportion_by_onset = n / sum(n)) 


table(metadata_clusters_boruta$cluster, metadata_clusters_boruta$onset_group)

#5 Cluster evaluation -----------------------------------------------------

# Silhouette

sil_boruta <- silhouette(clusters, metadata_boruta_dis)
mean(sil_boruta[, "sil_width"]) # Average silhouette width


#6 Principal Component Analysis -------------------------------------------

pca_metadata_boruta <- prcomp(metadata_boruta_norm) # PCA object

summary(pca_metadata_boruta) # Visualize variance

pca_brouta_df <- as.data.frame(pca_metadata_boruta$x) %>%
  rownames_to_column("identificador") %>%
  left_join(metadata_clusters_boruta, by = "identificador")

set.seed(123)

pca_metadata_boruta_plot <- ggplot(pca_brouta_df, aes(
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


# Clinical characterization by cluster

metadata_clusters_func %>%
  group_by(cluster) %>%
  summarise(
    n = n(),
    edad = median(edad, na.rm = TRUE),
    edad_inicio = median(edad_inicio, na.rm = TRUE),
    anos_evolucion = median(anos_evolucion, na.rm = TRUE),
    updrs3 = median(updrs3, na.rm = TRUE),
    ledd = median(ledd, na.rm = TRUE)
  )


table(metadata_clusters_func$cluster, metadata_clusters_func$sexo)
table(metadata_clusters_func$cluster, metadata_clusters_func$onset_group)
table(metadata_clusters_func$cluster, metadata_clusters_func$estadio)
table(metadata_clusters_func$cluster, metadata_clusters_func$edo_cog2de)
table(metadata_clusters_func$cluster, metadata_clusters_func$fenotipo)

# Significance

# Motor impairment

wilcox.test(updrs3 ~ cluster, data = metadata_clusters_func)

# Sex

fisher.test(table(metadata_clusters_func$cluster, metadata_clusters_func$sexo))

# Cognitive status

fisher.test(table(
  metadata_clusters_func$cluster,
  metadata_clusters_func$edo_cog2de
))

# Disease onset

fisher.test(table(
  metadata_clusters_func$cluster,
  metadata_clusters_func$onset_group
))

# Multiple testing correction

p_values <- c(
  updrs3 = 0.1803,
  sexo = 0.06983,
  edo_cog2de = 0.01574,
  onset_group = 0.6243
)

p.adjust(p_values, method = "BH")



