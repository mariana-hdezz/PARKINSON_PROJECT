library(cluster)
library(factoextra)
library(dplyr)
library(corrplot)
library(ggplot2)


#1 Read pre-saved metadata ---------------------------------------------------

metadata <- readRDS("./output_data/metadata.RDS")


#2 Select cognitive and motor numeric variables ------------------------------

metadata_func <- metadata %>%
  dplyr::select(
    identificador,
    sy_e,
    brief_mi_est,
    brief_bri_est,
    abas_con,
    abas_soc,
    abas_pra
  ) %>%
  column_to_rownames("identificador")


colSums(is.na(metadata_func)) # Search for NA's

# Imputation to asses for NA's

metadata_func <- metadata_func %>%
  mutate(across(everything(), ~ replace(.x, is.na(.x), median(.x, na.rm = TRUE))))

colSums(is.na(metadata_func)) # Verify imputation


#3 Normalization ----------------------------------------------------------

metadata_func_norm <- scale(metadata_func)
summary(metadata_func_norm) # Verify normalization


# Boxplot for visual verification of normalization
norm_boxplot <- metadata_func_norm %>% 
  t() %>% 
  as.data.frame() %>% 
  rownames_to_column("variables") %>% 
  pivot_longer(cols = -variables,
               names_to = "patient",
               values_to = "value") %>% 
  ggplot(aes(x = variables, y = value)) +
  geom_boxplot()


# Exploratory heatmap
metadata_func_norm %>%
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

fviz_nbclust(metadata_func_norm, FUN = hcut, method = "silhouette")

# Distance matrix between samples

metadata_func_dis <- get_dist(metadata_func_norm, method = "euclidean")


# Clustering

metadata_func_clus <- hclust(metadata_func_dis, method = "ward.D2")




#3 Clustering characteristics ------------------------------------------


# Dendrogram

plot(
  metadata_func_clus,
  labels = FALSE,
  hang = -1,
  main = "CLUSTERING JERÁRQUICO FUNCTIONAL SCORES"
)

rect.hclust(metadata_func_clus,
            k = 2,
            border = "purple") # bottom up approach

# Tree of clusters

clusters <- cutree(metadata_func_clus, k = 2)

# Observe how many patients in each cluster

table(clusters)

# Convert cluster object as data frame

cluster_df_func <- 
  data.frame(cluster = clusters) %>% 
  rownames_to_column("identificador")

# Join original metadata with clusters

metadata_clusters_func <- 
  metadata %>% 
  as.data.frame() %>% 
  left_join(cluster_df_func, by = "identificador")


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



