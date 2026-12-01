library(readxl)
library(dplyr)
library(tidyr)
library(stringr)

codes_96 <- c(sprintf("%02d", 1:19), "2A", "2B", sprintf("%02d", 21:95))

# ------------------------------------------------------------------------
# 1. Calcul taux et part de licenciés
# ------------------------------------------------------------------------

lic_raw <- read_excel("Resultats-licences-2025.xlsx", sheet = "5b.Dep", col_names = FALSE)

# 1. En-tête automatique
idx_header <- which(apply(lic_raw, 1, function(r) any(str_detect(as.character(r), "^01\\s*-\\s*Ain"))))[1]
noms_col_lic <- as.character(unlist(lic_raw[idx_header, ]))
noms_col_lic[is.na(noms_col_lic) | str_trim(noms_col_lic) == ""] <- paste0(
  "col_", which(is.na(noms_col_lic) | str_trim(noms_col_lic) == "")
)
noms_col_lic <- make.unique(str_trim(noms_col_lic))

lic_data <- lic_raw[-c(1:idx_header), ]
colnames(lic_data) <- noms_col_lic

cols_dep_lic <- grep("^([0-9]{2}|2[AB])\\s*-\\s*", names(lic_data), value = TRUE)
cols_dep_lic <- cols_dep_lic[!grepl("Total|Métropole|DROM|COM|Etranger|Étranger", cols_dep_lic, ignore.case = TRUE)]

# Fonction utilitaire pour extraire une ligne précise de l'onglet 5b.Dep
extraire_ligne_5b <- function(df, motif, nom_val) {
  df |>
    dplyr::filter(str_trim(as.character(.data[[names(df)[3]]])) == motif) |>
    dplyr::slice(1) |>
    dplyr::select(all_of(cols_dep_lic)) |>
    tidyr::pivot_longer(everything(), names_to = "col_dep", values_to = nom_val) |>
    dplyr::mutate(
      DEP_INSEE = str_trim(str_extract(col_dep, "^([0-9]{2}|2[AB])")),
      !!nom_val := suppressWarnings(as.numeric(.data[[nom_val]]))
    ) |>
    dplyr::filter(DEP_INSEE %in% codes_96) |>
    dplyr::select(DEP_INSEE, all_of(nom_val))
}

# 2. Extraction des licences 2025 ET de la population 2025 du même fichier
df_licences_2025 <- extraire_ligne_5b(lic_data, "Total", "nb_licences_2025") |>
  dplyr::left_join(extraire_ligne_5b(lic_data, "Population départementale", "pop_2025"), by = "DEP_INSEE") |>
  dplyr::mutate(
    Tx_licences_100k_2025  = (nb_licences_2025 / pop_2025) * 100000,
    Part_licences_pct_2025 = (nb_licences_2025 / pop_2025) * 100
  )

# Contrôle rapide
summary(df_licences_2025)
# -------------------------------------------------------------------------
# 2. APL MÉDECINS GÉNÉRALISTES (onglet "APL 2024", agrégation communale -> dept)
# -------------------------------------------------------------------------
apl_brut <- read_excel("Indicateur APL aux médecins généralistes.xlsx", sheet = "APL 2024", col_names = FALSE)

# Ligne 9 (index 9 en R) contient les en-têtes ; les données commencent à la ligne 11
noms_col_apl <- as.character(unlist(apl_brut[9, ]))
apl_data <- apl_brut[-c(1:10), ]
colnames(apl_data) <- make.unique(str_trim(noms_col_apl))

df_apl <- apl_data |>
  filter(!is.na(`Code commune INSEE`)) |>
  mutate(
    code_com = str_pad(str_trim(as.character(`Code commune INSEE`)), width = 5, side = "left", pad = "0"),
    DEP_INSEE = case_when(
      str_sub(code_com, 1, 2) == "20" & code_com < "20200" ~ "2A",
      str_sub(code_com, 1, 2) == "20" & code_com >= "20200" ~ "2B",
      TRUE ~ str_sub(code_com, 1, 2)
    ),
    apl_mg = suppressWarnings(as.numeric(`APL aux médecins généralistes`)),
    pop_std = suppressWarnings(as.numeric(`Population standardisée 2022 pour la médecine générale`)),
    pop_tot = suppressWarnings(as.numeric(`Population totale 2022`))
  ) |>
  filter(DEP_INSEE %in% codes_96, !is.na(apl_mg), !is.na(pop_std), pop_std > 0) |>
  group_by(DEP_INSEE) |>
  summarise(
    APL_MG_2024 = sum(apl_mg * pop_std) / sum(pop_std),
    pop_tot_2022 = sum(pop_tot, na.rm = TRUE),
    .groups = "drop"
  )


# -------------------------------------------------------------------------
# 3. Variables diabète par départment
# -------------------------------------------------------------------------

df_diabete_2024 <- tibble::tribble(
  ~DEP_INSEE, ~prevalence_diabete_2024_permille,
  "01", 60.4,
  "02", 80.9,
  "03", 56.6,
  "04", 54.4,
  "05", 46.0,
  "06", 56.6,
  "07", 57.0,
  "08", 77.7,
  "09", 57.0,
  "10", 73.1,
  "11", 59.1,
  "12", 55.8,
  "13", 68.5,
  "14", 58.4,
  "15", 51.6,
  "16", 61.2,
  "17", 54.4,
  "18", 68.8,
  "19", 53.4,
  "2A", 62.5,
  "2B", 60.9,
  "21", 63.0,
  "22", 45.6,
  "23", 60.7,
  "24", 60.1,
  "25", 69.9,
  "26", 60.3,
  "27", 68.1,
  "28", 63.5,
  "29", 45.4,
  "30", 62.3,
  "31", 56.7,
  "32", 54.9,
  "33", 57.2,
  "34", 62.3,
  "35", 45.0,
  "36", 68.4,
  "37", 59.1,
  "38", 61.6,
  "39", 64.8,
  "40", 57.0,
  "41", 68.7,
  "42", 57.6,
  "43", 51.4,
  "44", 50.3,
  "45", 72.2,
  "46", 60.7,
  "47", 59.5,
  "48", 51.6,
  "49", 55.9,
  "50", 54.7,
  "51", 75.4,
  "52", 71.6,
  "53", 50.6,
  "54", 71.9,
  "55", 71.5,
  "56", 45.9,
  "57", 77.4,
  "58", 75.6,
  "59", 82.7,
  "60", 76.2,
  "61", 62.3,
  "62", 78.4,
  "63", 56.6,
  "64", 50.9,
  "65", 54.7,
  "66", 61.4,
  "67", 74.0,
  "68", 73.6,
  "69", 65.1,
  "70", 66.6,
  "71", 67.4,
  "72", 63.5,
  "73", 50.5,
  "74", 51.3,
  "75", 54.9,
  "76", 70.2,
  "77", 83.0,
  "78", 60.9,
  "79", 60.9,
  "80", 78.4,
  "81", 57.0,
  "82", 56.7,
  "83", 55.2,
  "84", 64.2,
  "85", 55.6,
  "86", 62.1,
  "87", 60.1,
  "88", 71.9,
  "89", 72.7,
  "90", 69.2,
  "91", 72.1,
  "92", 61.5,
  "93", 103.3,
  "94", 73.5,
  "95", 85.1
) |>
  mutate(
    # Conversion optionnelle en "pour 100 000" (1‰ = 100 pour 100 000)
    prevalence_diabete_2024_100k = prevalence_diabete_2024_permille * 100
  )

# -------------------------------------------------------------------------
# 4. Fusion des data frames
# -------------------------------------------------------------------------

df_ajouts <- df_licences_2025 |>
  left_join(df_apl |> select(DEP_INSEE, APL_MG_2024), by = "DEP_INSEE") |>
  left_join(df_diabete_2024, by = "DEP_INSEE") |>
  mutate(
    Tx_licences_100k_2025  = (nb_licences_2025 / pop_2025) * 100000,
    Part_licences_pct_2025 = (nb_licences_2025 / pop_2025) * 100
  )
