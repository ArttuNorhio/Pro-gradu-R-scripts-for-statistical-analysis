# ============================================================
# 0. Tyhjennä environment
# ============================================================
rm(list = ls())

# ============================================================
# 1. Lataa paketit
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

# ============================================================
# 1b. Permutaatio-BM apufunktio
# ============================================================
bm_perm <- function(x, y, nperm = 10000, seed = 1234) {
  set.seed(seed)
  
  # Poista NA:t
  x <- x[!is.na(x)]
  y <- y[!is.na(y)]
  
  # Yhdistetty data
  z <- c(x, y)
  g <- c(rep(0, length(x)), rep(1, length(y)))
  
  # --- 1. Laske alkuperäinen BM-testisuure ---
  bm_stat <- lawstat::brunner.munzel.test(x, y)$statistic
  
  # --- 2. Permutaatiot ---
  perm_stats <- replicate(nperm, {
    g_perm <- sample(g)
    x_perm <- z[g_perm == 0]
    y_perm <- z[g_perm == 1]
    lawstat::brunner.munzel.test(x_perm, y_perm)$statistic
  })
  
  # --- 3. P-arvo ---
  p_value <- mean(abs(perm_stats) >= abs(bm_stat))
  
  # --- 4. Palauta BM-tyylinen lista ---
  list(
    statistic = bm_stat,
    p.value = p_value,
    parameter = length(x) + length(y) - 2,
    method = "Permutation Brunner–Munzel Test",
    nperm = nperm
  )
}

# ============================================================
# 2. Tuo data
# ============================================================
data <- read_excel("LISÄÄ TÄHÄN POLKU OMAAN DATAASI")

# ============================================================
# 3. Muuta tietyt muuttujat numeerisiksi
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
# 4. Muuta ryhmämuuttujat faktoreiksi
# ============================================================
data <- data %>%
  mutate(
    Ryhmä = as.factor(Ryhmä),
    Sukupuoli = as.factor(Sukupuoli),
    Monikielisyys = as.factor(Monikielisyys)
  )

# ============================================================
# 5. Apufunktio
# ============================================================
m <- function(x) mean(x, na.rm = TRUE)

# ============================================================
# 6. Tarkista data
# ============================================================
names(data)
head(data)
str(data)
View(data)




# ============================================================
# 11. Sarjakohtaiset keskiarvot (1–5)
# ============================================================
num_vars <- names(data)[grepl("[0-9]$", names(data))]

var_info <- data.frame(
  var = num_vars,
  base = str_extract(num_vars, "^[A-Za-z]+"),
  index = as.numeric(str_extract(num_vars, "[0-9]+$"))
)

vars_1_to_5 <- var_info %>%
  filter(index >= 1, index <= 5)

series_means_by_group <- data %>%
  filter(Ryhmä %in% c("B", "C", "D", "E")) %>%
  select(Ryhmä, all_of(vars_1_to_5$var)) %>%
  pivot_longer(
    cols = -Ryhmä,
    names_to = "Muuttuja",
    values_to = "Arvo"
  ) %>%
  mutate(Sarja = str_extract(Muuttuja, "^[A-Za-z]+")) %>%
  group_by(Ryhmä, Sarja) %>%
  summarise(Keskiarvo = mean(Arvo, na.rm = TRUE), .groups = "drop") %>%
  arrange(Sarja, Ryhmä)

View(series_means_by_group)

puhujien_keskiarvot_1viiva5 <- data %>%
  select(Puhuja, all_of(vars_1_to_5$var)) %>%
  pivot_longer(
    cols = -Puhuja,
    names_to = "Muuttuja",
    values_to = "Arvo"
  ) %>%
  mutate(Sarja = str_extract(Muuttuja, "^[A-Za-z]+")) %>%
  group_by(Puhuja, Sarja) %>%
  summarise(Keskiarvo = mean(Arvo, na.rm = TRUE), .groups = "drop") %>%
  arrange(Puhuja, Sarja)

puhujien_keskiarvot_wide <- puhujien_keskiarvot_1viiva5 %>%
  pivot_wider(
    names_from = Sarja,
    values_from = Keskiarvo,
    names_prefix = "ekat5_"
  )

data <- data %>%
  left_join(puhujien_keskiarvot_wide, by = "Puhuja")

# ============================================================
# Brunner–Munzel permutaatio-testit ekat5-keskiarvoille
# ============================================================
ekat5_vars <- names(data)[grepl("^ekat5_", names(data))]

bm_results <- lapply(ekat5_vars, function(var) {
  
  x <- data[[var]][data$ASD == 0]
  y <- data[[var]][data$ASD == 1]
  
  test <- bm_perm(x, y)
  
  data.frame(
    Muuttuja = var,
    Statistic = test$statistic,
    p_arvo = formatC(test$p.value, format = "f", digits = 7)
  )
})

bm_results <- do.call(rbind, bm_results)
View(bm_results)

# ============================================================
# Vaihteluvälit (1–5)
# ============================================================
puhujien_vaihteluvalit_1viiva5 <- data %>%
  select(Puhuja, all_of(vars_1_to_5$var)) %>%
  pivot_longer(
    cols = -Puhuja,
    names_to = "Muuttuja",
    values_to = "Arvo"
  ) %>%
  mutate(Sarja = str_extract(Muuttuja, "^[A-Za-z]+")) %>%
  group_by(Puhuja, Sarja) %>%
  summarise(
    Min = min(Arvo, na.rm = TRUE),
    Max = max(Arvo, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(Range = Max - Min)

puhujien_range_1viiva5 <- puhujien_vaihteluvalit_1viiva5 %>%
  select(Puhuja, Sarja, Range)

puhujien_range_wide <- puhujien_range_1viiva5 %>%
  pivot_wider(
    names_from = Sarja,
    values_from = Range,
    names_prefix = "ekat5_"
  ) %>%
  rename_with(~ paste0(.x, "_R"), starts_with("ekat5_"))

data <- data %>%
  left_join(puhujien_range_wide, by = "Puhuja")

View(puhujien_range_wide)

# ============================================================
# Permutaatio-BM testit ekat5-rangeille
# ============================================================
ekat5_range_vars <- names(data)[grepl("^ekat5_.*_R$", names(data))]

bm_results_range <- lapply(ekat5_range_vars, function(var) {
  
  x <- data[[var]][data$ASD == 0]
  y <- data[[var]][data$ASD == 1]
  
  test <- bm_perm(x, y)
  
  data.frame(
    Muuttuja = var,
    Statistic = test$statistic,
    p_arvo = formatC(test$p.value, format = "f", digits = 7)
  )
})

bm_results_range <- do.call(rbind, bm_results_range)
View(bm_results_range)

# ============================================================
# APA-tyyliset kuvaajat (1–5): keskiarvot ja ranget
# ============================================================
outdir <- "LISÄÄ TÄHÄN POLKU KANSIOON JOHON HALUAT KUVAAJAT"
if (!dir.exists(outdir)) dir.create(outdir, recursive = TRUE)

muotoile_nimi <- function(x) {
  x <- gsub("^ekat5_", "1–5 ", x)
  x <- gsub("_R$", " (Range)", x)
  return(x)
}

# -------------------------
# Keskiarvot (1–5)
# -------------------------
ekat5_mean_long <- data %>%
  select(Puhuja, ASD, all_of(ekat5_vars)) %>%
  pivot_longer(
    cols = -c(Puhuja, ASD),
    names_to = "Muuttuja",
    values_to = "Keskiarvo"
  )

p <- ggplot(ekat5_mean_long,
            aes(x = Puhuja, y = Keskiarvo, fill = factor(ASD))) +
  geom_col() +
  scale_fill_manual(values = c("0" = "grey70", "1" = "black")) +
  facet_wrap(
    ~ Muuttuja,
    scales = "free_y",
    labeller = labeller(Muuttuja = muotoile_nimi)
  ) +
  theme_minimal(base_size = 16) +
  theme(
    axis.text.x = element_text(angle = 90, hjust = 1),
    strip.text = element_text(face = "bold"),
    legend.position = "none"
  ) +
  labs(
    title = "Teemakysymykset 1–5",
    x = "Puhuja",
    y = "Keskiarvo"
  )

ggsave(
  filename = file.path(outdir, "ekat5_keskiarvot_puhujittain.png"),
  plot = p,
  width = 12,
  height = 7,
  dpi = 300
)

# -------------------------
# Range (1–5)
# -------------------------
ekat5_range_long <- data %>%
  select(Puhuja, ASD, all_of(ekat5_range_vars)) %>%
  pivot_longer(
    cols = -c(Puhuja, ASD),
    names_to = "Muuttuja",
    values_to = "Range"
  )

p <- ggplot(ekat5_range_long,
            aes(x = Puhuja, y = Range, fill = factor(ASD))) +
  geom_col() +
  scale_fill_manual(values = c("0" = "grey70", "1" = "black")) +
  facet_wrap(
    ~ Muuttuja,
    scales = "free_y",
    labeller = labeller(Muuttuja = muotoile_nimi)
  ) +
  theme_minimal(base_size = 16) +
  theme(
    axis.text.x = element_text(angle = 90, hjust = 1),
    strip.text = element_text(face = "bold"),
    legend.position = "none"
  ) +
  labs(
    title = "Teemakysymykset 1–5",
    x = "Puhuja",
    y = "Range (max − min)"
  )

ggsave(
  filename = file.path(outdir, "ekat5_range_puhujittain.png"),
  plot = p,
  width = 12,
  height = 7,
  dpi = 300
)

# ============================================================
# Sarjamuuttujat 1–7
# ============================================================
num_vars <- names(data)[grepl("[0-9]$", names(data))]

var_info <- data.frame(
  var = num_vars,
  base = str_extract(num_vars, "^[A-Za-z]+"),
  index = as.numeric(str_extract(num_vars, "[0-9]+$"))
)

vars_1_to_7 <- var_info %>%
  filter(index >= 1, index <= 7)

# ============================================================
# Keskiarvot puhujittain (1–7), ryhmät B–E
# ============================================================
puhujien_keskiarvot_1viiva7 <- data %>%
  filter(Ryhmä %in% c("B","C","D","E")) %>%
  select(Puhuja, all_of(vars_1_to_7$var)) %>%
  pivot_longer(
    cols = -Puhuja,
    names_to = "Muuttuja",
    values_to = "Arvo"
  ) %>%
  mutate(Sarja = str_extract(Muuttuja, "^[A-Za-z]+")) %>%
  group_by(Puhuja, Sarja) %>%
  summarise(Keskiarvo = mean(Arvo, na.rm = TRUE), .groups = "drop") %>%
  arrange(Puhuja, Sarja)

puhujien_keskiarvot_wide_1viiva7 <- puhujien_keskiarvot_1viiva7 %>%
  pivot_wider(
    names_from = Sarja,
    values_from = Keskiarvo,
    names_prefix = "ka_1to7_"
  )

data <- data %>%
  left_join(puhujien_keskiarvot_wide_1viiva7, by = "Puhuja")

# ============================================================
# Permutaatio-BM testit keskiarvoille (1–7)
# ============================================================
ka_vars_1to7 <- names(data)[grepl("^ka_1to7_", names(data))]

bm_ka_1to7 <- lapply(ka_vars_1to7, function(var) {
  
  x <- data[[var]][data$ASD == 0]
  y <- data[[var]][data$ASD == 1]
  
  test <- bm_perm(x, y)
  
  data.frame(
    Muuttuja = var,
    Statistic = test$statistic,
    p_arvo = formatC(test$p.value, format = "f", digits = 7)
  )
})

bm_ka_1to7 <- do.call(rbind, bm_ka_1to7)
View(bm_ka_1to7)

# ============================================================
# Vaihteluvälit puhujittain (1–7), ryhmät B–E
# ============================================================
puhujien_vaihteluvalit_1viiva7 <- data %>%
  filter(Ryhmä %in% c("B","C","D","E")) %>%
  select(Puhuja, all_of(vars_1_to_7$var)) %>%
  pivot_longer(
    cols = -Puhuja,
    names_to = "Muuttuja",
    values_to = "Arvo"
  ) %>%
  mutate(Sarja = str_extract(Muuttuja, "^[A-Za-z]+")) %>%
  group_by(Puhuja, Sarja) %>%
  summarise(
    Min = min(Arvo, na.rm = TRUE),
    Max = max(Arvo, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(Range = Max - Min)

puhujien_range_wide_1viiva7 <- puhujien_vaihteluvalit_1viiva7 %>%
  select(Puhuja, Sarja, Range) %>%
  pivot_wider(
    names_from = Sarja,
    values_from = Range,
    names_prefix = "range_1to7_"
  )

cols_to_rename <- startsWith(names(puhujien_range_wide_1viiva7), "range_1to7_")
if (any(cols_to_rename)) {
  names(puhujien_range_wide_1viiva7)[cols_to_rename] <-
    paste0(names(puhujien_range_wide_1viiva7)[cols_to_rename], "_R")
}

View(puhujien_range_wide_1viiva7)

data <- data %>%
  left_join(puhujien_range_wide_1viiva7, by = "Puhuja")

# ============================================================
# Permutaatio-BM testit vaihteluväleille (1–7)
# ============================================================
range_vars_1to7 <- names(data)[grepl("^range_1to7_.*_R$", names(data))]

bm_range_1to7 <- lapply(range_vars_1to7, function(var) {
  
  x <- data[[var]][data$ASD == 0]
  y <- data[[var]][data$ASD == 1]
  
  test <- bm_perm(x, y)
  
  data.frame(
    Muuttuja = var,
    Statistic = test$statistic,
    p_arvo = formatC(test$p.value, format = "f", digits = 7)
  )
})

bm_range_1to7 <- do.call(rbind, bm_range_1to7)
View(bm_range_1to7)

# ============================================================
# APA-tyyliset kuvaajat (1–7): keskiarvot ja ranget
# ============================================================
outdir <- "LISÄÄ TÄHÄN POLKU KANSIOON, JOHON HALUAT KUVAAJAT"
if (!dir.exists(outdir)) dir.create(outdir, recursive = TRUE)

muotoile_nimi_1to7 <- function(x) {
  x <- gsub("^ka_1to7_", "1–7 ", x)
  x <- gsub("^range_1to7_", "1–7 ", x)
  x <- gsub("_R$", " (Range)", x)
  return(x)
}

# -------------------------
# Keskiarvot (1–7)
# -------------------------
ka_long_1to7 <- data %>%
  select(Puhuja, ASD, all_of(ka_vars_1to7)) %>%
  pivot_longer(
    cols = -c(Puhuja, ASD),
    names_to = "Muuttuja",
    values_to = "Keskiarvo"
  )

p <- ggplot(ka_long_1to7,
            aes(x = Puhuja, y = Keskiarvo, fill = factor(ASD))) +
  geom_col() +
  scale_fill_manual(values = c("0" = "grey70", "1" = "black")) +
  facet_wrap(
    ~ Muuttuja,
    scales = "free_y",
    labeller = labeller(Muuttuja = muotoile_nimi_1to7)
  ) +
  theme_minimal(base_size = 16) +
  theme(
    axis.text.x = element_text(angle = 90, hjust = 1),
    strip.text = element_text(face = "bold"),
    legend.position = "none"
  ) +
  labs(
    title = "Teemakysymykset 1–7",
    x = "Puhuja",
    y = "Keskiarvo"
  )

ggsave(
  filename = file.path(outdir, "1to7_keskiarvot_puhujittain.png"),
  plot = p,
  width = 12,
  height = 7,
  dpi = 300
)

# -------------------------
# Range (1–7)
# -------------------------
range_long_1to7 <- data %>%
  select(Puhuja, ASD, all_of(range_vars_1to7)) %>%
  pivot_longer(
    cols = -c(Puhuja, ASD),
    names_to = "Muuttuja",
    values_to = "Range"
  )

p <- ggplot(range_long_1to7,
            aes(x = Puhuja, y = Range, fill = factor(ASD))) +
  geom_col() +
  scale_fill_manual(values = c("0" = "grey70", "1" = "black")) +
  facet_wrap(
    ~ Muuttuja,
    scales = "free_y",
    labeller = labeller(Muuttuja = muotoile_nimi_1to7)
  ) +
  theme_minimal(base_size = 16) +
  theme(
    axis.text.x = element_text(angle = 90, hjust = 1),
    strip.text = element_text(face = "bold"),
    legend.position = "none"
  ) +
  labs(
    title = "Teemakysymykset 1–7",
    x = "Puhuja",
    y = "Range (max − min)"
  )

ggsave(
  filename = file.path(outdir, "1to7_range_puhujittain.png"),
  plot = p,
  width = 12,
  height = 7,
  dpi = 300
)

# ============================================================
# Brunner–Munzel r-efektikoko
# ============================================================
bm_r_effect <- function(test) {
  t <- as.numeric(test$statistic)
  df <- as.numeric(test$parameter)
  r <- sqrt(t^2 / (t^2 + df))
  return(r)
}

# ============================================================
# 1) ekat5-keskiarvot (permutaatio-BM)
# ============================================================
bm_results <- lapply(ekat5_vars, function(var) {
  
  x <- data[[var]][data$ASD == 0]
  y <- data[[var]][data$ASD == 1]
  
  test <- bm_perm(x, y)
  
  data.frame(
    Muuttuja = var,
    Statistic = as.numeric(test$statistic),
    p_arvo = formatC(test$p.value, format = "f", digits = 7),
    r_effect = round(bm_r_effect(test), 3)
  )
})

bm_results <- do.call(rbind, bm_results)

# ============================================================
# 2) ekat5-range (permutaatio-BM)
# ============================================================
bm_results_range <- lapply(ekat5_range_vars, function(var) {
  
  x <- data[[var]][data$ASD == 0]
  y <- data[[var]][data$ASD == 1]
  
  test <- bm_perm(x, y)
  
  data.frame(
    Muuttuja = var,
    Statistic = as.numeric(test$statistic),
    p_arvo = formatC(test$p.value, format = "f", digits = 7),
    r_effect = round(bm_r_effect(test), 3)
  )
})

bm_results_range <- do.call(rbind, bm_results_range)

# ============================================================
# 3) 1–7 keskiarvot (permutaatio-BM)
# ============================================================
bm_ka_1to7 <- lapply(ka_vars_1to7, function(var) {
  
  x <- data[[var]][data$ASD == 0]
  y <- data[[var]][data$ASD == 1]
  
  test <- bm_perm(x, y)
  
  data.frame(
    Muuttuja = var,
    Statistic = as.numeric(test$statistic),
    p_arvo = formatC(test$p.value, format = "f", digits = 7),
    r_effect = round(bm_r_effect(test), 3)
  )
})

bm_ka_1to7 <- do.call(rbind, bm_ka_1to7)

# ============================================================
# 4) 1–7 ranget (permutaatio-BM)
# ============================================================
bm_range_1to7 <- lapply(range_vars_1to7, function(var) {
  
  x <- data[[var]][data$ASD == 0]
  y <- data[[var]][data$ASD == 1]
  
  test <- bm_perm(x, y)
  
  data.frame(
    Muuttuja = var,
    Statistic = as.numeric(test$statistic),
    p_arvo = formatC(test$p.value, format = "f", digits = 7),
    r_effect = round(bm_r_effect(test), 3)
  )
})

bm_range_1to7 <- do.call(rbind, bm_range_1to7)