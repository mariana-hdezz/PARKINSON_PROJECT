library(cluster)
library(factoextra)
library(dplyr)
library(corrplot)
library(ggplot2)


#1 Read pre-saved metadata ---------------------------------------------------

metadata <- readRDS("./output_data/metadata.RDS")


#2 Select cognitive and motor numeric variables ------------------------------

# Select functional, motor and cognitive impairment variables

metadata_combined <- metadata %>%
  dplyr::select(
    identificador,
    
    # Motor impairment
    updrs3,
    estadio,
    
    # Cognitive impairment
    atencion_mt,
    memoria,
    f_visuoespaciales,
    f_ejecutivas,
    lenguaje,
    
    # Functional impairment
    sy_e,
    brief_mi_est,
    brief_bri_est,
    abas_con,
    abas_soc,
    abas_pra
  ) %>%
  column_to_rownames("identificador")

colSums(is.na(metadata_combined)) # Search for NA's


# Imputation to asses for NA's

metadata_combined <- metadata_combined %>%
  mutate(across(where(is.numeric), ~ replace(.x, is.na(.x), median(.x, na.rm = TRUE))))



#4 Hierarchical Clustering ---------------------------------------------------

# Convert ordinal variables to ordered factors

metadata_combined <- metadata_combined %>%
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

metadata_combined_dis <- daisy(metadata_combined, metric = "gower")

# Clustering

metadata_combined_dis_clus <- hclust(metadata_combined_dis, method = "complete")


# Select clustering number

fviz_nbclust(
  metadata_combined_dis,
  FUN = hcut,
  method = "silhouette",
  hc_method = "complete"
)



#3 Clustering characteristics ------------------------------------------


# Dendrogram

plot(
  metadata_combined_dis_clus,
  labels = FALSE,
  hang = -1,
  main = "CLUSTERING JERÁRQUICO"
)

rect.hclust(metadata_combined_dis_clus,
            k = 2,
            border = "purple") # bottom up approach

# Tree of clusters

clusters <- cutree(metadata_combined_dis_clus, k = 2)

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

sil <- silhouette(clusters, metadata_combined_dis)
mean(sil[, "sil_width"]) # Average silhouette width


#6 # Principal Coordinates Analysis (PCoA)-------------------------------------------

pcoa_combined <- cmdscale(metadata_combined_dis,
                          k = 2,
                          eig = TRUE,
                          add = TRUE)

pcoa_df <- as.data.frame(pcoa_combined$points) %>%
  setNames(c("PCoA1", "PCoA2")) %>%
  rownames_to_column("identificador") %>%
  left_join(cluster_df, by = "identificador")


pcoa_combined_plot <- ggplot(pcoa_df, aes(
  x = PCoA1,
  y = PCoA2,
  color = factor(cluster)
)) +
  geom_point(size = 3) +
  stat_ellipse() +
  ggrepel::geom_text_repel(aes(label = identificador), size = 2.5) +
  labs(
    title = "PCoA - Combined EP",
    x = "PCoA1",
    y = "PCoA2",
    color = "Cluster"
  ) +
  theme_classic()

pcoa_combined_plot







