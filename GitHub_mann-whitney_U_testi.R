# ---- 0. Tyhjennä environment ----
rm(list = ls())

# ---- Lokikirja: avaa uusi skripti  ----
if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
  
  # Luo uusi tyhjä skripti (nämä ovat turhia pätkiä)
  loki <- rstudioapi::documentNew(text = "", type = "r")
  
  # Kirjoita lokiteksti uuteen skriptiin
  rstudioapi::insertText(
    text =
      "### LOKI: Skriptin suoritusjärjestys ###

1. Tyhjennetään ympäristö
2. Ladataan paketit
3. Tuodaan data Excelistä
4. Muunnetaan muuttujat numeerisiksi
5. Muutetaan ryhmämuuttujat faktoreiksi
6. Tarkistetaan data (names, head, str, View)
7. Piirretään boxplotit (ASD vs verrokki) ja tallennetaan PNG
8. Piirretään pylväskuvaajat henkilöittäin ja tallennetaan PNG
9. Piirretään puhujaprofiilit (ilman suuria muuttujia) ja tallennetaan PNG
10. Piirretään SRS_t pylväskuvaaja puhujittain ja tallennetaan PNG

### Suoritus alkaa tästä ###


"
  )
}

# ---- 1. Lataa paketit ----
library(readxl)
library(dplyr)
library(tidyr)
library(ggplot2)
library(rstatix)
library(psych)
library(effsize)
library(scales)
library(stringr)

# ---- 2. Tuo data taulukkomuotoon ----
data <- read_excel("LISÄÄ TÄHÄN OMA POLKUSI  DATAAN")

# ---- 3. Muuta tietyt muuttujat numeerisiksi turvallisesti ----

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

# ---- 4. Muuta ryhmämuuttujat faktoreiksi ----
data <- data %>%
  mutate(
    Ryhmä = as.factor(Ryhmä),
    Sukupuoli = as.factor(Sukupuoli),
    Monikielisyys = as.factor(Monikielisyys)
  )

# ---- 5. Lisää keskiarvofunktio ----
m <- function(x) mean(x, na.rm = TRUE)

# ---- 6. Tarkista data ----
names(data)
head(data)
str(data)
View(data)

# ---- 7. Boxplotit ASD vs verrokki (PNG), ryhmäkohtaiset skaalat ----

numeric_vars <- data %>%
  select(where(is.numeric), -ASD) %>%
  names()

long_data <- data %>%
  pivot_longer(
    cols = all_of(numeric_vars),
    names_to = "Muuttuja",
    values_to = "Arvo"
  )

# Määritellään muuttujaryhmät
ryhmat <- list(
  PN  = paste0("PN", 1:7),
  PNK = paste0("PNK", 1:7),
  ANK = paste0("ANK", 1:7),
  SM  = paste0("SM", 1:7),
  TM  = paste0("TM", 1:7),
  TK  = paste0("TK", 1:7)
)

# Lasketaan skaala-alueet
skaalat <- lapply(ryhmat, function(vars) {
  vals <- unlist(data[vars], use.names = FALSE)
  vals <- vals[!is.na(vals)]
  c(min(vals), max(vals))
})

boxplot_outdir <- "LISÄÄ TÄHÄN POLKU KANSIOON, JOHON HALUAT KUVAAJAT"
if (!dir.exists(boxplot_outdir)) dir.create(boxplot_outdir, recursive = TRUE)

for (var in numeric_vars) {
  
  ryhma_nimi <- NULL
  for (r in names(ryhmat)) {
    if (var %in% ryhmat[[r]]) ryhma_nimi <- r
  }
  
  if (!is.null(ryhma_nimi)) {
    y_min <- skaalat[[ryhma_nimi]][1]
    y_max <- skaalat[[ryhma_nimi]][2]
  } else {
    y_min <- NA
    y_max <- NA
  }
  
  p <- long_data %>%
    filter(Muuttuja == var) %>%
    ggplot(aes(
      x = factor(ASD, labels = c("Verrokki", "ASD")),
      y = Arvo,
      fill = factor(ASD)
    )) +
    geom_boxplot(alpha = 0.7) +
    scale_y_continuous(
      limits = if (!is.na(y_min)) c(y_min, y_max) else NULL,
      labels = number_format(accuracy = 0.1)
    ) +
    labs(
      title = paste("Boxplot:", var, "(ASD vs Verrokki)"),
      x = "Ryhmä",
      y = var,
      fill = "Ryhmä"
    ) +
    theme_minimal(base_size = 14) +
    theme(legend.position = "none")
  
  ggsave(
    filename = file.path(boxplot_outdir, paste0("boxplot_ASD_vs_verrokki_", var, ".png")),
    plot = p,
    width = 10,
    height = 6,
    dpi = 300
  )
}

# ---- 8. Pylväskuvaajat henkilöittäin (PNG) ----

long_data_person <- data %>%
  pivot_longer(
    cols = all_of(numeric_vars),
    names_to = "Muuttuja",
    values_to = "Arvo"
  )

pylvas_outdir <- "LISÄÄ TÄHÄN POLKU KANSIOON, JOHON HALUAT KUVAAJAT"
if (!dir.exists(pylvas_outdir)) dir.create(pylvas_outdir, recursive = TRUE)

for (var in numeric_vars) {
  p <- long_data_person %>%
    filter(Muuttuja == var) %>%
    ggplot(aes(x = Puhuja, y = Arvo, fill = Puhuja)) +
    geom_col(alpha = 0.8) +
    labs(
      title = paste("Pylväskuvaaja:", var, "(henkilöittäin)"),
      x = "Tutkimushenkilö",
      y = var
    ) +
    theme_minimal(base_size = 14) +
    theme(
      legend.position = "none",
      axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1)
    )
  
  ggsave(
    filename = file.path(pylvas_outdir, paste0("pylvaskuvaaja_henkiloittain_", var, ".png")),
    plot = p,
    width = 10,
    height = 6,
    dpi = 300
  )
}

# ---- 9. Puhujaprofiilit (ilman suuria muuttujia ja ilman SRS_t), yhtenäinen skaala (PNG) ----

profiilimuuttujat2 <- c(
  "Puhenopeus_kaikki",
  "PNR",
  "Tauko_kesto_kaikki",
  "TKR",
  "Puhenopeus_kaltaistettu",
  "PNKR",
  "Artikulaationopeus_kaltaistettu",
  "ANR"
)

# Laske puhujakohtaiset keskiarvot
profiilit2 <- data %>%
  group_by(Puhuja) %>%
  summarise(across(all_of(profiilimuuttujat2), ~ mean(.x, na.rm = TRUE)))

# Pitkä muoto
profiilit2_long <- profiilit2 %>%
  pivot_longer(
    cols = all_of(profiilimuuttujat2),
    names_to = "Muuttuja",
    values_to = "Arvo"
  ) %>%
  mutate(Muuttuja = factor(Muuttuja, levels = profiilimuuttujat2))

# Lasketaan järkevä yhteinen skaala
y_min <- min(profiilit2_long$Arvo, na.rm = TRUE)
y_max <- max(profiilit2_long$Arvo, na.rm = TRUE)

y_min <- floor(y_min * 0.9)
y_max <- ceiling(y_max * 1.1)

profiili_outdir <- "LISÄÄ TÄHÄN POLKU KANSIOON, JOHON HALUAT KUVAAJAT"
if (!dir.exists(profiili_outdir)) dir.create(profiili_outdir, recursive = TRUE)

for (puh in unique(profiilit2_long$Puhuja)) {
  
  p_data <- profiilit2_long %>% filter(Puhuja == puh)
  
  p <- ggplot(p_data, aes(x = Muuttuja, y = Arvo, group = 1)) +
    geom_line(color = "darkred", linewidth = 1.2) +
    geom_point(color = "darkred", size = 3) +
    ylim(y_min, y_max) +
    theme_minimal(base_size = 14) +
    theme(
      axis.text.x = element_text(angle = 45, hjust = 1),
      plot.title = element_text(size = 18, face = "bold")
    ) +
    labs(
      title = paste("Puhujaprofiili:", puh),
      x = "Muuttuja",
      y = "Arvo"
    )
  
  ggsave(
    filename = file.path(profiili_outdir, paste0("Puhujaprofiili_", puh, ".png")),
    plot = p,
    width = 10,
    height = 6,
    dpi = 300
  )
}

# ---- 10. SRS‑2 visualisoinnit (pylväskuvaaja puhujittain, PNG) ----

srs_outdir <- "C:/Users/norhi/OneDrive/Työpöytä/RStudio kuvaajat"
if (!dir.exists(srs_outdir)) dir.create(srs_outdir, recursive = TRUE)

p_srs <- ggplot(data, aes(x = Puhuja, y = SRS_t, fill = Puhuja)) +
  geom_col(alpha = 0.8) +
  geom_hline(yintercept = 59, color = "darkgreen", linetype = "dashed") +
  geom_hline(yintercept = 65, color = "orange", linetype = "dashed") +
  geom_hline(yintercept = 75, color = "red", linetype = "dashed") +
  geom_hline(yintercept = 76, color = "red", linetype = "solid") +
  scale_y_continuous(labels = scales::number_format(accuracy = 0.1)) +
  theme_minimal(base_size = 14) +
  theme(
    legend.position = "none",
    axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1)
  ) +
  labs(
    title = "SRS‑2 T‑pisteet puhujittain (kriittiset rajat)",
    x = "Puhuja",
    y = "SRS_t"
  )

ggsave(
  filename = file.path(srs_outdir, "SRS_visualisoinnit.png"),
  plot = p_srs,
  width = 12,
  height = 6,
  dpi = 300
)

# ---- 11. Sarjakohtaiset keskiarvot (1–5) ryhmille B–E ----

# 1. Etsi kaikki muuttujat, joiden nimi päättyy numeroon
num_vars <- names(data)[grepl("[0-9]$", names(data))]

# 2. Erottele sarjan nimi ja numero
var_info <- data.frame(
  var = num_vars,
  base = str_extract(num_vars, "^[A-Za-z]+"),
  index = as.numeric(str_extract(num_vars, "[0-9]+$"))
)

# 3. Valitse vain muuttujat 1–5
vars_1_to_5 <- var_info %>%
  filter(index >= 1, index <= 5)

# 4. Laske sarjakohtaiset keskiarvot pivotoinnin avulla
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

series_means_by_group
View(series_means_by_group)

# ---- Puhujakohtaiset sarjakeskiarvot (1–5) ----

# 1. Etsi kaikki muuttujat, joiden nimi päättyy numeroon
num_vars <- names(data)[grepl("[0-9]$", names(data))]

# 2. Erottele sarjan nimi ja numero
var_info <- data.frame(
  var = num_vars,
  base = str_extract(num_vars, "^[A-Za-z]+"),
  index = as.numeric(str_extract(num_vars, "[0-9]+$"))
)

# 3. Valitse vain muuttujat 1–5
vars_1_to_5 <- var_info %>%
  filter(index >= 1, index <= 5)

# 4. Laske puhujakohtaiset sarjakeskiarvot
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

View(puhujien_keskiarvot_1viiva5)

# 5. Muuta leveään muotoon
puhujien_keskiarvot_wide <- puhujien_keskiarvot_1viiva5 %>%
  pivot_wider(
    names_from = Sarja,
    values_from = Keskiarvo,
    names_prefix = "ekat5_"
  )

# 6. Yhdistä alkuperäiseen dataan
data <- data %>%
  left_join(puhujien_keskiarvot_wide, by = "Puhuja")

# Mann–Whitney ekat5-keskiarvoille
ekat5_vars <- names(data)[grepl("^ekat5_", names(data))]

mw_results <- lapply(ekat5_vars, function(var) {
  
  test <- wilcox.test(
    formula = as.formula(paste(var, "~ ASD")),
    data = data,
    exact = FALSE
  )
  
  eff <- wilcox_effsize(
    data,
    formula = as.formula(paste(var, "~ ASD"))
  )
  
  data.frame(
    Muuttuja = var,
    W = test$statistic,
    p_arvo = test$p.value,
    Efektikoko = eff$effsize
  )
})

mw_results <- do.call(rbind, mw_results)

mw_results
View(mw_results)

# 3. Valitse vain muuttujat 1–5 (uudelleen range-laskentaa varten)
vars_1_to_5 <- var_info %>%
  filter(index >= 1, index <= 5)

# 4. Laske puhujakohtaiset min–max vaihteluvälit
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
  arrange(Puhuja, Sarja)

puhujien_vaihteluvalit_1viiva5
View(puhujien_vaihteluvalit_1viiva5)

# ---- Vaihteluvälien laajuudet (1–5) puhujittain ----

# 1. Laske vaihteluvälin laajuus (Range = Max - Min)
puhujien_range_1viiva5 <- puhujien_vaihteluvalit_1viiva5 %>%
  mutate(Range = Max - Min)

# 2. Muuta leveään muotoon ja nimeä sarakkeet ekat5_[Sarja]_R
puhujien_range_wide <- puhujien_range_1viiva5 %>%
  select(Puhuja, Sarja, Range) %>%
  pivot_wider(
    names_from = Sarja,
    values_from = Range,
    names_prefix = "ekat5_"
  ) %>%
  rename_with(~ paste0(.x, "_R"), starts_with("ekat5_"))

# 3. Liitä tulokset alkuperäiseen dataan
data <- data %>%
  left_join(puhujien_range_wide, by = "Puhuja")

# 4. Tarkista tulos
View(puhujien_range_wide)

# Mann–Whitney ekat5-rangeille
ekat5_range_vars <- names(data)[grepl("^ekat5_.*_R$", names(data))]

mw_results_range <- lapply(ekat5_range_vars, function(var) {
  
  test <- wilcox.test(
    formula = as.formula(paste(var, "~ ASD")),
    data = data,
    exact = FALSE
  )
  
  eff <- wilcox_effsize(
    data,
    formula = as.formula(paste(var, "~ ASD"))
  )
  
  data.frame(
    Muuttuja = var,
    W = test$statistic,
    p_arvo = test$p.value,
    Efektikoko = eff$effsize
  )
})

mw_results_range <- do.call(rbind, mw_results_range)

View(mw_results_range)
mw_results_range

# ---- Sarjamuuttujat 1–7 (ryhmät B–E) ----

# 1. Etsi kaikki muuttujat, joiden nimi päättyy numeroon
num_vars <- names(data)[grepl("[0-9]$", names(data))]

# 2. Erottele sarjan nimi ja numero
var_info <- data.frame(
  var = num_vars,
  base = str_extract(num_vars, "^[A-Za-z]+"),
  index = as.numeric(str_extract(num_vars, "[0-9]+$"))
)

# 3. Valitse muuttujat 1–7
vars_1_to_7 <- var_info %>%
  filter(index >= 1, index <= 7)

# ---- Keskiarvot puhujittain (1–7), ryhmät B–E ----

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

# Leveä muoto
puhujien_keskiarvot_wide_1viiva7 <- puhujien_keskiarvot_1viiva7 %>%
  pivot_wider(
    names_from = Sarja,
    values_from = Keskiarvo,
    names_prefix = "ka_1to7_"
  )

# Liitä dataan
data <- data %>%
  left_join(puhujien_keskiarvot_wide_1viiva7, by = "Puhuja")

# ---- Mann–Whitney U -testit keskiarvoille (1–7) ----

ka_vars_1to7 <- names(data)[grepl("^ka_1to7_", names(data))]

mw_ka_1to7 <- lapply(ka_vars_1to7, function(var) {
  test <- wilcox.test(as.formula(paste(var, "~ ASD")), data = data, exact = FALSE)
  eff  <- wilcox_effsize(data, as.formula(paste(var, "~ ASD")))
  
  data.frame(
    Muuttuja = var,
    W = test$statistic,
    p_arvo = test$p.value,
    Efektikoko = eff$effsize
  )
})

mw_ka_1to7 <- do.call(rbind, mw_ka_1to7)
View(mw_ka_1to7)

# ---- Vaihteluvälit puhujittain (1–7), ryhmät B–E ----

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

# Luo leveä taulukko vaihteluväleistä (1–7)
puhujien_range_wide_1viiva7 <- puhujien_vaihteluvalit_1viiva7 %>%
  select(Puhuja, Sarja, Range) %>%
  pivot_wider(
    names_from = Sarja,
    values_from = Range,
    names_prefix = "range_1to7_"
  )

# Tarkista, löytyykö sarakkeita, jotka alkavat range_1to7_
cols_to_rename <- startsWith(names(puhujien_range_wide_1viiva7), "range_1to7_")

# Uudelleennimeä vain jos sarakkeita löytyy
if (any(cols_to_rename)) {
  names(puhujien_range_wide_1viiva7)[cols_to_rename] <-
    paste0(names(puhujien_range_wide_1viiva7)[cols_to_rename], "_R")
}

# Näytä tulos
View(puhujien_range_wide_1viiva7)

# Liitä dataan
data <- data %>%
  left_join(puhujien_range_wide_1viiva7, by = "Puhuja")

# ---- Mann–Whitney U -testit vaihteluväleille (1–7) ----

range_vars_1to7 <- names(data)[grepl("^range_1to7_.*_R$", names(data))]

mw_range_1to7 <- lapply(range_vars_1to7, function(var) {
  test <- wilcox.test(as.formula(paste(var, "~ ASD")), data = data, exact = FALSE)
  eff  <- wilcox_effsize(data, as.formula(paste(var, "~ ASD")))
  
  data.frame(
    Muuttuja = var,
    W = test$statistic,
    p_arvo = test$p.value,
    Efektikoko = eff$effsize
  )
})

mw_range_1to7 <- do.call(rbind, mw_range_1to7)
View(mw_range_1to7)

# ============================================================
#   APA-TYYLIN EKAT5-KUVAJAT (1–5): PUHUJITTAIN JA RYHMITTÄIN
# ============================================================

# --- Sulje mahdollinen avoin grafiikkalaite ---
if (dev.cur() != 1) dev.off()

# --- Tarkista, että kansio on olemassa ---
outdir <- "LISÄÄ TÄHÄN POLKU KANSIOON, JOHON HALUAT KUVAAJAT"
if (!dir.exists(outdir)) dir.create(outdir, recursive = TRUE)

# --- Facet-otsikoiden muotoilufunktio ---
muotoile_nimi <- function(x) {
  x <- gsub("^ekat5_", "1-5 ", x)      # alku: ekat5_ → 1-5
  x <- gsub("_R$", " (Range)", x)      # loppu: _R → (Range)
  return(x)
}

# ============================================================
# 1. PUHUJITTAIN: EKAT5-KESKIARVOT (1–5)
# ============================================================

ekat5_mean_vars <- names(data)[grepl("^ekat5_[A-Za-z]+$", names(data))]

ekat5_mean_long <- data %>%
  select(Puhuja, ASD, all_of(ekat5_mean_vars)) %>%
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

# ============================================================
# 2. PUHUJITTAIN: EKAT5-RANGE (1–5)
# ============================================================

ekat5_range_vars <- names(data)[grepl("^ekat5_.*_R$", names(data))]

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
# 3. RYHMITTÄIN: EKAT5-KESKIARVOT (1–5)
# ============================================================

ekat5_mean_group <- ekat5_mean_long

p <- ggplot(ekat5_mean_group,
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
  filename = file.path(outdir, "ekat5_keskiarvot_ryhmittain.png"),
  plot = p,
  width = 12,
  height = 7,
  dpi = 300
)

# ============================================================
# 4. RYHMITTÄIN: EKAT5-RANGE (1–5)
# ============================================================

ekat5_range_group <- ekat5_range_long

p <- ggplot(ekat5_range_group,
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
  filename = file.path(outdir, "ekat5_range_ryhmittain.png"),
  plot = p,
  width = 12,
  height = 7,
  dpi = 300
)

# ============================================================
#   APA-TYYLIN KUVAJAT (1–7): PUHUJITTAIN JA RYHMITTÄIN
# ============================================================

# --- Sulje mahdollinen avoin grafiikkalaite ---
if (dev.cur() != 1) dev.off()

# --- Tarkista, että kansio on olemassa ---
outdir <- "LISÄÄ TÄHÄN POLKU KANSIOON, JOHON HALUAT KUVAAJAT"
if (!dir.exists(outdir)) dir.create(outdir, recursive = TRUE)

# --- Facet-otsikoiden muotoilufunktio ---
muotoile_nimi_1to7 <- function(x) {
  x <- gsub("^ka_1to7_", "1-7 ", x)       # keskiarvot
  x <- gsub("^range_1to7_", "1-7 ", x)    # range
  x <- gsub("_R$", " (Range)", x)         # range-merkintä
  return(x)
}

# ============================================================
# 1. PUHUJITTAIN: KESKIARVOT (1–7)
# ============================================================

ka_vars_1to7 <- names(data)[grepl("^ka_1to7_", names(data))]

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

# ============================================================
# 2. PUHUJITTAIN: RANGE (1–7)
# ============================================================

range_vars_1to7 <- names(data)[grepl("^range_1to7_.*_R$", names(data))]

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
# 3. RYHMITTÄIN: KESKIARVOT (1–7)
# ============================================================

ka_group_1to7 <- ka_long_1to7

p <- ggplot(ka_group_1to7,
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
  filename = file.path(outdir, "1to7_keskiarvot_ryhmittain.png"),
  plot = p,
  width = 12,
  height = 7,
  dpi = 300
)

# ============================================================
# 4. RYHMITTÄIN: RANGE (1–7)
# ============================================================

range_group_1to7 <- range_long_1to7

p <- ggplot(range_group_1to7,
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
  filename = file.path(outdir, "1to7_range_ryhmittain.png"),
  plot = p,
  width = 12,
  height = 7,
  dpi = 300
)