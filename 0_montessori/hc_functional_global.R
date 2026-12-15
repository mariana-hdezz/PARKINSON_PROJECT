library(cluster)
library(factoextra)
library(dplyr)
library(tibble)
library(tidyr)
library(ggplot2)
library(fpc)


#1 Read pre-saved metadata ---------------------------------------------------

metadata <- readRDS("./output_data/metadata.RDS")


#2 Select functional global variables ------------------------------

metadata_func_global <- metadata %>%
  dplyr::select(identificador, sy_e, brief_gec_est, abas_cag) %>%
  column_to_rownames("identificador")


colSums(is.na(metadata_func_global)) # Search for NA's

# Imputation to asses for NA's

metadata_func_global <- metadata_func_global %>%
  mutate(across(everything(), ~ replace(.x, is.na(.x), median(.x, na.rm = TRUE))))

colSums(is.na(metadata_func_global)) # Verify imputation


#3 Normalization ----------------------------------------------------------

metadata_func_global_norm <- scale(metadata_func_global)
summary(metadata_func_global_norm) # Verify normalization


# Boxplot for visual verification of normalization
norm_boxplot <- metadata_func_global_norm %>%
  t() %>%
  as.data.frame() %>%
  rownames_to_column("variables") %>%
  pivot_longer(cols = -variables,
               names_to = "patient",
               values_to = "value") %>%
  ggplot(aes(x = variables, y = value)) +
  geom_boxplot()


# Exploratory heatmap
metadata_func_global_norm %>%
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
  ggplot(aes(x = variables, y = patient, fill = value)) +
  geom_tile() +
  facet_grid(onset_group ~ ., scales = "free_y", space = "free_y") +
  scale_fill_distiller(palette = "Spectral")




#4 Hierarchical Clustering ---------------------------------------------------


# Select clustering number

fviz_nbclust(metadata_func_global_norm, FUN = hcut, method = "silhouette")

# Distance matrix between samples

metadata_func_global_dis <- get_dist(metadata_func_global_norm, method = "euclidean")


# Clustering

metadata_func_global_clus <- hclust(metadata_func_global_dis, method = "ward.D2")




#5 Clustering characteristics ------------------------------------------


# Dendrogram

plot(
  metadata_func_global_clus,
  labels = FALSE,
  hang = -1,
  main = "CLUSTERING JERÁRQUICO - GLOBAL FUNCTIONAL SCORES"
)

rect.hclust(metadata_func_global_clus,
            k = 2,
            border = "purple") # bottom up approach

# Tree of clusters

clusters_func_global <- cutree(metadata_func_global_clus, k = 2)

# Observe how many patients in each cluster

table(clusters_func_global)

# Convert cluster object as data frame

cluster_df_func_global <-
  data.frame(cluster = clusters_func_global) %>%
  rownames_to_column("identificador")

# Join original metadata with clusters

metadata_clusters_func_global <-
  metadata %>%
  as.data.frame() %>%
  left_join(cluster_df_func_global, by = "identificador")


metadata_clusters_func_global %>%
  count(cluster, onset_group) %>%
  group_by(cluster) %>%
  mutate(proportion_by_cluster = n / sum(n) * 100) %>%
  ungroup() %>%
  group_by(onset_group) %>%
  mutate(proportion_by_onset = n / sum(n))


table(
  metadata_clusters_func_global$cluster,
  metadata_clusters_func_global$onset_group
)

#6 Cluster evaluation -----------------------------------------------------

# Silhouette

sil_func_global <- silhouette(clusters_func_global, metadata_func_global_dis)

mean(sil_func_global[, "sil_width"]) # Average silhouette width


#7 Principal Component Analysis -------------------------------------------

pca_metadata_func_global <- prcomp(metadata_func_global_norm) # PCA object

summary(pca_metadata_func_global) # Visualize variance

pca_func_global_df <- as.data.frame(pca_metadata_func_global$x) %>%
  rownames_to_column("identificador") %>%
  left_join(metadata_clusters_func_global, by = "identificador")

set.seed(123)

pca_metadata_func_global_plot <- ggplot(pca_func_global_df, aes(
  x = PC1,
  y = PC2,
  color = factor(cluster)
)) +
  geom_point(size = 3) +
  stat_ellipse() +
  ggrepel::geom_text_repel(aes(label = identificador), size = 2.5) +
  labs(
    title = "PCA - Functional global scores",
    x = "PC1",
    y = "PC2",
    color = "Cluster"
  ) +
  theme_classic()

# Variables that contribute to PC1
sort(abs(pca_metadata_func_global$rotation[, "PC1"]), decreasing = TRUE)

pca_metadata_func_global$rotation[, "PC1"] # Contribution direction

fviz_contrib(pca_metadata_func_global, choice = "var", axes = 1)# Variable contribution plot


#8 Functional scores by cluster

metadata_clusters_func_global %>%
  group_by(cluster) %>%
  summarise(across(c(sy_e, brief_gec_est, abas_cag), ~ median(.x, na.rm = TRUE)))


#9 Correlation matrix -----------------------------------------------------

cor_matrix_func_global <- cor(metadata_func_global, method = "spearman")

# Correlation heatmap


cor_matrix_func_global %>%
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


#10 Cluster stability  -------------------------------------------

set.seed(123)

bootstrap_func_global <- clusterboot(
  metadata_func_global_norm,
  B = 100,
  bootmethod = "boot",
  clustermethod = hclustCBI,
  method = "ward.D2",
  k = 2,
  scaling = FALSE
)

bootstrap_func_global$bootmean # Índice de Jaccard


#11 Clinical characterization by cluster ------------------------------------

# Numerical variables

metadata_clusters_func_global %>%
  group_by(cluster) %>%
  summarise(n = n(), across(
    c(edad, edad_inicio, anos_evolucion, escolaridad, updrs3, ledd),
    ~ median(.x, na.rm = TRUE)
  ))


# Categorical variables

table(metadata_clusters_func_global$cluster,
      metadata_clusters_func_global$sexo)

table(
  metadata_clusters_func_global$cluster,
  metadata_clusters_func_global$onset_group
)

table(metadata_clusters_func_global$cluster,
      metadata_clusters_func_global$estadio)

table(metadata_clusters_func_global$cluster,
      metadata_clusters_func_global$edo_cog2de)

table(metadata_clusters_func_global$cluster,
      metadata_clusters_func_global$fenotipo)

table(metadata_clusters_func_global$cluster,
      metadata_clusters_func_global$dbs)


# Affective and neuropsychiatric characterization

x <- metadata_clusters_func_global %>%
  group_by(cluster) %>%
  summarise(
    idb = median(idb, na.rm = TRUE),
    pas_t = median(pas_t, na.rm = TRUE),
    inp_total = median(inp_total, na.rm = TRUE)
  )

x_t <- t(x)

colnames(x_t) <- x_t[1,]

x_t <- x_t[-1,]

chisq.test(x_t)
