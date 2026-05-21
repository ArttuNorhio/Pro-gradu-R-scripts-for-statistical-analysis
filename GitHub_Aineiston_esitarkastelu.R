# ============================================================
# 1. Kirjastot
# ============================================================
library(readxl)
library(dplyr)
library(ggplot2)
library(naniar)
library(rstatix)
library(tidyr)

# ============================================================
# 2. Aineiston luku
# ============================================================
data <- read_excel("LISÄÄ TÄHÄN OMA POLKUSI DATAAN")

glimpse(data)

# ============================================================
# 3. Muuttujien valinta:
#    - vain numeroon päättyvät muuttujat (1–9)
#    - ei range-muuttujia (päättyvät R)
#    - ei valmiita keskiarvomuuttujia
#    - ei SRS-muuttujia
# ============================================================

# Poistetaan SRS-muuttujat
data_clean <- data %>% select(-SRS_raw, -SRS_t)

# Valitaan kaikki muuttujat, joiden nimi päättyy numeroon
theme_vars <- data_clean %>% select(matches("[1-9]$"))

# Poistetaan range-muuttujat (päättyvät R)
theme_vars <- theme_vars %>% select(-ends_with("R"))

# Muutetaan kaikki analysoitavat muuttujat numeerisiksi
theme_vars <- theme_vars %>% mutate(across(everything(), as.numeric))

# Tarkistus
names(theme_vars)

# ============================================================
# 4. Peruskuvailu (keskiarvo, mediaani, SD)
# ============================================================

descriptives <- theme_vars %>%
  summarise(
    across(
      everything(),
      list(
        mean = ~mean(.x, na.rm = TRUE),
        median = ~median(.x, na.rm = TRUE),
        sd = ~sd(.x, na.rm = TRUE)
      ),
      .names = "{.col}_{.fn}"
    )
  ) %>%
  pivot_longer(
    everything(),
    names_to = c("variable", ".value"),
    names_sep = "_"
  )

descriptives

# ============================================================
# 5. Puuttuvien arvojen kartoitus
# ============================================================

# NA-määrät per muuttuja
colSums(is.na(theme_vars))

# Visuaalinen NA-kartta
vis_miss(theme_vars)

# ============================================================
# 6. Outlierien tarkistus (vain oikeille muuttujille)
# ============================================================

get_outliers <- function(df, var) {
  x <- df[[var]]
  
  # Jos kaikki arvot ovat NA → ohitetaan
  if (all(is.na(x))) {
    return(tibble(variable = var, is.outlier = NA, is.extreme = NA, value = NA))
  }
  
  identify_outliers(df %>% select(all_of(var))) %>%
    mutate(variable = var)
}

outlier_list <- lapply(names(theme_vars), function(v) get_outliers(theme_vars, v))
outliers <- bind_rows(outlier_list)

outliers

# Boxplotit silmämääräiseen tarkasteluun
for (var in names(theme_vars)) {
  print(
    ggplot(theme_vars, aes_string(y = var)) +
      geom_boxplot(fill = "tomato") +
      ggtitle(paste("Outlier-tarkistus:", var)) +
      theme_minimal()
  )
}

# ============================================================
# 7. Homoskedastisuus (Levene's test)
#    - ryhmittelymuuttuja: ASD
#    - vain oikeille muuttujille
# ============================================================

levene_results <- theme_vars %>%
  summarise(across(
    everything(),
    ~ tryCatch(
      levene_test(data_clean, formula = as.formula(paste0(cur_column(), " ~ ASD")))$p,
      error = function(e) NA
    ),
    .names = "{.col}_levene_p"
  ))

levene_results