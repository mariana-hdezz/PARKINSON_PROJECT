
library(paletteer)

# DATA CHARACTERISTICS


summary(metadata$edad)
table(metadata$sexo)
summary(metadata$escolaridad)

table(metadata$onset_group)
table(metadata$fenotipo)
summary(metadata$anos_evolucion)
summary(metadata$updrs3)
table(metadata$estadio)

hist(metadata$anos_evolucion,
     main = "Años de evolución",
     xlab = "Años",
     ylab = "Número de pacientes",
     labels = TRUE)

hist(metadata$estadio)

metadata %>% 
  ggplot(aes(x = anos_evolucion, fill = sexo)) +
  geom_histogram(binwidth = 5,) + 
  scale_fill_discrete(palette = "Pastel1") +
  scale_x_continuous(breaks = seq(0, 40, by = 5)) +
  labs(
    title = "Años de evolución",
    x = "Años de evolución",
    y = "Cantidad de pacientes"
  ) + 
  theme_minimal()

metadata %>% ggplot(aes(x = edad_inicio, fill = sexo, color = "white")) +
  geom_histogram(binwidth = 5, bins = 8, color = "white") +
  scale_fill_discrete(palette = "Pastel1") +
  scale_x_continuous(breaks = seq(0, 80, by = 5)) +
  labs(
    title = "EDAD DE INICIO Y SEXO",
    x = "Edad de inicio",
    y = "Cantidad de pacientes"
  ) +
  theme_minimal()
  

metadata %>% ggplot(aes(x = edad, fill = sexo, color = "white")) +
  geom_histogram(binwidth = 5, bins = 8, color = "white") +
  scale_fill_discrete(palette = "Pastel1") +
  scale_x_continuous(breaks = seq(0, 80, by = 5)) +
  labs(
    title = "EDAD ACTUAL Y SEXO",
    x = "Edad actual",
    y = "Cantidad de pacientes"
  ) +
  theme_minimal()



metadata %>% ggplot(aes(x = estadio, fill = sexo, color = "white")) +
  geom_histogram(binwidth = 1, color = "white") +
  scale_fill_discrete(palette = "Pastel1") +
  scale_x_continuous(n.breaks = 3, breaks = seq(1, 4)) +
  labs(
    title = "ESTADIOS HOEHN & YAHR Y SEXO",
    x = "Estadio",
    y = "Cantidad de pacientes"
  ) +
  theme_minimal()


metadata_missing <- metadata_missing %>% 
  dplyr::filter(n_missing > 1)

dim(metadata_missing)

metadata_missing %>% 
  ggplot(aes(x = reorder(variable, -pct_missing) , y =  pct_missing, fill = factor(n_missing))) +
  geom_histogram(stat = "identity") +
  paletteer::scale_fill_paletteer_d("RColorBrewer::Set2") +
  labs(
    title = "MISSING VARIABLES",
    y = "Missing %",
    x = NULL
  ) +
  theme_minimal()

  

variables_table <- tibble(variable = names(metadata),
                          label = sapply(metadata, function(x) {
                            label <- attr(x, "label")
                            ifelse(is.null(label), NA, label)
                          }))

View(variables_table)




