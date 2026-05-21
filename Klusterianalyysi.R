# ============================================================
# 1. Tyhjennä environment
# ============================================================
rm(list = ls())

# ============================================================
# 2. Lataa paketit
# ============================================================
library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)
library(rstatix)
library(psych)
library(effsize)
library(scales)
library(stringr)
library(lawstat)
library(rgl)
library(htmlwidgets)

library(factoextra)
library(cluster)
library(NbClust)
library(ggdendro)

# ============================================================
# 3. Lue data
# ============================================================
data <- read_excel(LISÄÄ TÄHÄN POLKU OMAAN DATAASI)

# ============================================================
# 4. Muuta tietyt muuttujat numeerisiksi
# ============================================================
vars_to_numeric <- c(
  "SRS_raw", "SRS_t",
  paste0("PN", 1:7), "PNR",
  paste0("PNK", 1:7), "PNKR",
  paste0("ANK", 1:7), "ANR",
  paste0("SM", 1:7),
  paste0("TM", 1:7),
  paste0("TK", 1:7), "TKR",
  "Puhenopeus_kaikki",
  "Puhenopeus_kaltaistettu",
  "Artikulaationopeus_kaltaistettu",
  "Sanamäärä_kaikki",
  "Taukomäärä_kaikki",
  "Tauko_kesto_kaikki"
)

data <- data %>%
  mutate(across(
    all_of(vars_to_numeric),
    ~ suppressWarnings(as.numeric(ifelse(.x == "NA" | .x == "", NA, .x)))
  ))

# ============================================================
# 5. Muuta ryhmämuuttujat faktoreiksi
# ============================================================
data <- data %>%
  mutate(
    Ryhmä = as.factor(Ryhmä),
    Sukupuoli = as.factor(Sukupuoli),
    Monikielisyys = as.factor(Monikielisyys)
  )

# ============================================================
# 6. Apufunktio
# ============================================================
m <- function(x) mean(x, na.rm = TRUE)

# ============================================================
# 7. Tarkista data
# ============================================================
names(data)
head(data)
str(data)
View(data)

# ============================================================
# 8. Laske vaihteluvälit SM1–SM7 ja TM1–TM7
# ============================================================
data$SMR <- apply(
  data[, paste0("SM", 1:7)],
  1,
  function(x) {
    x_non_na <- x[!is.na(x)]
    if (length(x_non_na) == 0) return(NA)
    max(x_non_na) - min(x_non_na)
  }
)

data$TMR <- apply(
  data[, paste0("TM", 1:7)],
  1,
  function(x) {
    x_non_na <- x[!is.na(x)]
    if (length(x_non_na) == 0) return(NA)
    max(x_non_na) - min(x_non_na)
  }
)

# ============================================================
# 9. Sijoita SMR ja TMR oikeaan kohtaan
# ============================================================
data <- data %>%
  relocate(SMR, .after = SM7) %>%
  relocate(TMR, .after = TM7)

# ============================================================
# 10. Valitse muuttujat klusterointiin (muokattu)
# ============================================================
cluster_vars <- data %>%
  select(
    Puhenopeus_kaikki,
    Artikulaationopeus_kaltaistettu,
    Taukomäärä_kaikki,
    Tauko_kesto_kaikki,
    TMR,
    ANR,
    PNR,
    TKR
  )

# ============================================================
# 11. Poista puuttuvat
# ============================================================
cluster_data <- cluster_vars %>% drop_na()

# ============================================================
# 12. Standardoi, oletusarvo z-standardointi
# ============================================================
cluster_scaled <- scale(cluster_data)

rownames(cluster_scaled) <- data$Puhuja[!is.na(cluster_vars$Puhenopeus_kaikki)]

# ============================================================
# 13. Etäisyysmatriisi
# ============================================================
dist_matrix <- dist(cluster_scaled, method = "euclidean")

# ============================================================
# 14. Hierarkkinen klusterointi
# ============================================================
hc <- hclust(dist_matrix, method = "ward.D2")

# ============================================================
# 15. Dendrogrammi
# ============================================================
labels_with_asd <- ifelse(
  data$ASD[!is.na(cluster_vars$Puhenopeus_kaikki)] == 1,
  paste0(rownames(cluster_scaled), "*"),
  rownames(cluster_scaled)
)

plot(
  hc,
  labels = labels_with_asd,
  main = "Hierarkkinen klusterointi",
  xlab = "",
  sub = "",
  cex = 0.8
)

# ============================================================
# 16. Leikkaa 3 klusteriin
# ============================================================
clusters <- cutree(hc, k = 3)

data$cluster <- NA
data$cluster[!is.na(cluster_vars$Puhenopeus_kaikki)] <- clusters

# ============================================================
# Silhuetti-indeksi: klusteriratkaisun sisäinen validointi
# ============================================================

library(cluster)
library(factoextra)

# Laske silhuettiarvot
sil <- silhouette(clusters, dist_matrix)

# Tulosta keskimääräinen silhuetti-indeksi
cat("Keskimääräinen silhuetti-indeksi:", mean(sil[, "sil_width"]), "\n")

# Luo silhuettikuvaaja
sil_plot <- fviz_silhouette(sil) +
  ggtitle("Silhuetti-indeksi klusteriratkaisulle") +
  theme_minimal(base_size = 14)

# Näytä kuvaaja
print(sil_plot)

# Tallenna kuvaaja samaan kansioon kuin muut mallinnokset
ggsave(
  filename = "LISÄÄ TÄHÄN POLKU KANSIOON, JOHON HALUAT KUVAN + KUVAN NIMI",
  plot = sil_plot,
  width = 10,
  height = 8,
  dpi = 300
)
# ============================================================
# 17. PCA
# ============================================================
pca <- prcomp(cluster_scaled, center = TRUE, scale. = TRUE)

pca_df <- as.data.frame(pca$x[, 1:2])
pca_df$Puhuja <- data$Puhuja[!is.na(cluster_vars$Puhenopeus_kaikki)]
pca_df$cluster <- as.factor(clusters)
pca_df$ASD <- data$ASD[!is.na(cluster_vars$Puhenopeus_kaikki)]

# ============================================================
# 17b. PCA-loadingit
# ============================================================
loadings <- pca$rotation[, 1:3]

PC_loadings <- as.data.frame(loadings)

PC_loadings_sorted <- PC_loadings %>%
  mutate(Variable = rownames(PC_loadings)) %>%
  relocate(Variable) %>%
  arrange(desc(abs(PC1)))

PC_loadings_sorted
View(PC_loadings_sorted)

# ============================================================
# 18. PCA‑scatterplot
# ============================================================
pca_plot <- ggplot(pca_df, aes(x = PC1, y = PC2, color = cluster, label = Puhuja)) +
  geom_point(size = 4) +
  geom_text(vjust = -0.8, size = 4.5) +
  geom_text(
    data = subset(pca_df, ASD == 1),
    aes(label = "*"),
    color = "black",
    vjust = 1.5,
    size = 8
  ) +
  theme_minimal(base_size = 14) +
  labs(
    title = "PCA‑kuvaaja klustereilla",
    x = "Pääkomponentti 1",
    y = "Pääkomponentti 2",
    color = "Klusteri"
  )

pca_plot

# ============================================================
# 19. Tallenna PCA‑kuvaaja PNG
# ============================================================
ggsave(
  filename = "LISÄÄ TÄHÄN POLKU KANSIOON, JOHON HALUAT KUVAN + KUVAN NIMI",
  plot = pca_plot,
  width = 10,
  height = 8,
  dpi = 300
)

# ============================================================
# 20. Tallenna dendrogrammi PNG
# ============================================================
png(
  "LISÄÄ TÄHÄN POLKU KANSIOON, JOHON HALUAT KUVAN + KUVAN NIMI",
  width = 1200, height = 900, res = 150
)

plot(
  hc,
  labels = labels_with_asd,
  main = "Hierarkkinen klusterointi",
  xlab = "",
  sub = "",
  cex = 0.8
)

dev.off()

# ============================================================
# 21. 3D PCA
# ============================================================
pca_df_3d <- as.data.frame(pca$x[, 1:3])
pca_df_3d$Puhuja <- data$Puhuja[!is.na(cluster_vars$Puhenopeus_kaikki)]
pca_df_3d$cluster <- as.factor(clusters)
pca_df_3d$ASD <- data$ASD[!is.na(cluster_vars$Puhenopeus_kaikki)]

cluster_colors <- c("red", "blue", "green")
cols <- cluster_colors[pca_df_3d$cluster]

open3d()

plot3d(
  pca_df_3d$PC1,
  pca_df_3d$PC2,
  pca_df_3d$PC3,
  col = cols,
  size = 4,
  type = "s",
  xlab = "PC1",
  ylab = "PC2",
  zlab = "PC3"
)

text3d(
  pca_df_3d$PC1,
  pca_df_3d$PC2,
  pca_df_3d$PC3,
  texts = ifelse(pca_df_3d$ASD == 1,
                 paste0(pca_df_3d$Puhuja, "*"),
                 pca_df_3d$Puhuja),
  adj = c(1.3, 1.3)
)

# ============================================================
# 22. Tallenna 3D-kuva HTML
# ============================================================
saveWidget(
  rglwidget(),
  file = "LISÄÄ TÄHÄN POLKU KANSIOON, JOHON HALUAT KUVAN + KUVAN NIMI"
)

# ============================================================
# PCA‑POHJAINEN KLUSTEROINTI + VERTAILU
# ============================================================
pc_scores <- as.data.frame(pca$x[, 1:3])
colnames(pc_scores) <- c("PC1", "PC2", "PC3")

pc_scores$Puhuja <- data$Puhuja[!is.na(cluster_vars$Puhenopeus_kaikki)]
pc_scores$ASD <- data$ASD[!is.na(cluster_vars$Puhenopeus_kaikki)]

dist_pc <- dist(pc_scores[, 1:3], method = "euclidean")
hc_pc <- hclust(dist_pc, method = "ward.D2")

clusters_pc <- cutree(hc_pc, k = 3)
pc_scores$cluster_pc <- as.factor(clusters_pc)

pc_scores$cluster_orig <- as.factor(clusters)

print("Ristiintaulukointi: alkuperäiset klusterit vs. PCA-klusterit")
print(table(pc_scores$cluster_orig, pc_scores$cluster_pc))

pca_plot_pc <- ggplot(pc_scores, aes(x = PC1, y = PC2, color = cluster_pc, label = Puhuja)) +
  geom_point(size = 4) +
  geom_text(vjust = -0.8, size = 4.5) +
  geom_text(
    data = subset(pc_scores, ASD == 1),
    aes(label = "*"),
    color = "black",
    vjust = 1.5,
    size = 8
  ) +
  theme_minimal(base_size = 14) +
  labs(
    title = "PCA‑pohjainen klusterointi",
    x = "Pääkomponentti 1",
    y = "Pääkomponentti 2",
    color = "Klusteri (PCA)"
  )

print(pca_plot_pc)

plot(
  hc_pc,
  labels = ifelse(pc_scores$ASD == 1,
                  paste0(pc_scores$Puhuja, "*"),
                  pc_scores$Puhuja),
  main = "Hierarkkinen klusterointi PCA‑komponenteilla",
  xlab = "",
  sub = "",
  cex = 0.8
)

pc_scores <- pc_scores %>% select(-Puhuja)

View(pc_scores)

# ============================================================
# 23. Silhuetti-indeksi PCA-klusteroinnille
# ============================================================

sil_pc <- silhouette(clusters_pc, dist_pc)

cat("Keskimääräinen silhuetti-indeksi (PCA-klusterointi):",
    mean(sil_pc[, "sil_width"]), "\n")

sil_plot_pc <- fviz_silhouette(sil_pc) +
  ggtitle("Silhuetti-indeksi PCA-klusteroinnille") +
  theme_minimal(base_size = 14)

print(sil_plot_pc)

ggsave(
  filename = "LISÄÄ TÄHÄN POLKU KANSIOON, JOHON HALUAT KUVAN + KUVAN NIMI",
  plot = sil_plot_pc,
  width = 10,
  height = 8,
  dpi = 300
)

# ============================================================
# 24. 3D PCA -kuvaaja PCA-klusteroinnilla
# ============================================================

pca_df_3d_pc <- as.data.frame(pca$x[, 1:3])
pca_df_3d_pc$Puhuja <- data$Puhuja[!is.na(cluster_vars$Puhenopeus_kaikki)]
pca_df_3d_pc$cluster_pc <- as.factor(clusters_pc)
pca_df_3d_pc$ASD <- data$ASD[!is.na(cluster_vars$Puhenopeus_kaikki)]

cluster_colors_pc <- c("red", "green", "blue")
cols_pc <- cluster_colors_pc[pca_df_3d_pc$cluster_pc]

open3d()

plot3d(
  pca_df_3d_pc$PC1,
  pca_df_3d_pc$PC2,
  pca_df_3d_pc$PC3,
  col = cols_pc,
  size = 4,
  type = "s",
  xlab = "PC1",
  ylab = "PC2",
  zlab = "PC3"
)

text3d(
  pca_df_3d_pc$PC1,
  pca_df_3d_pc$PC2,
  pca_df_3d_pc$PC3,
  texts = ifelse(pca_df_3d_pc$ASD == 1,
                 paste0(pca_df_3d_pc$Puhuja, "*"),
                 pca_df_3d_pc$Puhuja),
  adj = c(1.3, 1.3)
)

# ============================================================
# 25. Tallenna PCA-klusteroinnin 3D-kuva HTML
# ============================================================

saveWidget(
  rglwidget(),
  file = "LISÄÄ TÄHÄN POLKU KANSIOON, JOHON HALUAT KUVAN + KUVAN NIMI"
)

# ============================================================
# 26. Tallenna PCA-klusteroinnin PCA-kuvaaja (PC1 vs PC2)
# ============================================================

ggsave(
  filename = "LISÄÄ TÄHÄN POLKU KANSIOON, JOHON HALUAT KUVAN + KUVAN NIMI",
  plot = pca_plot_pc,
  width = 10,
  height = 8,
  dpi = 300
)