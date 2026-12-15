library(mclust)

# Compare functional clustering assignments

comparison_func <- metadata_clusters_func %>%
  dplyr::select(identificador, cluster) %>%
  rename(cluster_original = cluster) %>%
  left_join(cluster_df_func_global %>%
              rename(cluster_global = cluster),
            by = "identificador")


table(comparison_func$cluster_original,
      comparison_func$cluster_global)

adjustedRandIndex(comparison_func$cluster_original,
                  comparison_func$cluster_global)