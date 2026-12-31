# Données Epoch AI (CC BY 4.0) pour la présentation "L'IA, un défi pour l'Europe"
# - AI data centers : https://epoch.ai/data/ai-data-centers
# - Machine learning hardware : https://epoch.ai/data/machine-learning-hardware
# - AI models (GLM) : https://epoch.ai/data/ai-models

library(tidyverse)

local_dir <- "epoch"                       # archive locales (à côté du script)
dir.create(local_dir, showWarnings = FALSE)

fichiers <- c(
  "data_centers.zip" = "https://epoch.ai/data/data_centers/data_centers.zip",
  "ml_hardware.zip" = "https://epoch.ai/data/ml_hardware.zip",
  "ai_models.zip" = "https://epoch.ai/data/ai_models.zip",
  "ai_chip_sales.zip" = "https://epoch.ai/data/ai_chip_sales.zip"
)
for (f in names(fichiers)) {
  dest <- file.path(local_dir, f)
  if (!file.exists(dest)) {
    message("téléchargement : ", fichiers[f])
    download.file(fichiers[f], dest, mode = "wb", quiet = TRUE)
  }
  unzip(dest, exdir = file.path(local_dir, tools::file_path_sans_ext(f)), overwrite = TRUE)
}

# ---- centres de données IA -------------------------------------------------
dc <- read_csv(file.path(local_dir, "data_centers", "data_centers.csv"),
               show_col_types = FALSE) |>
  rename(h100eq = "Current H100 equivalents",
         mw = "Current power (MW)",
         capex = "Current total capital cost (2025 USD billions)") |>
  mutate(region = case_when(
    Country == "United States" ~ "États-Unis",
    Country %in% c("France", "Portugal", "United Kingdom", "Norway",
                   "Finland", "Iceland", "Sweden") ~ "Europe",
    Country == "China" ~ "Chine",
    Country %in% c("Malaysia", "Indonesia") ~ "Asie du Sud-Est",
    Country == "United Arab Emirates" ~ "Moyen-Orient",
    TRUE ~ "Autres"
  )) |>
  select(Name, Country, region, Owner, h100eq, mw, capex, `Current chip types`)

regions <- dc |>
  group_by(region) |>
  summarise(centres = n(), h100eq = sum(h100eq), mw = sum(mw), capex = sum(capex)) |>
  filter(region != "Autres")

# ---- caractéristiques des GPU ----------------------------------------------
hw <- read_csv(file.path(local_dir, "ml_hardware", "ml_hardware.csv"),
               show_col_types = FALSE) |>
  filter(`Hardware name` %in% c("NVIDIA H100 SXM5 80GB", "NVIDIA A100 SXM4 80 GB",
                                "NVIDIA H200 SXM", "NVIDIA B200", "NVIDIA GB200",
                                "NVIDIA GB300 (Blackwell Ultra)")) |>
  transmute(gpu = `Hardware name`, fabricant = Manufacturer, sortie = `Release date`,
            memoire_go = `Memory (bytes)` / 1e9, watt = `TDP (W)`,
            bf16_tflops = `Tensor-FP16/BF16 performance (FLOP/s)` / 1e12,
            fp64_tflops = `FP64 (double precision) performance (FLOP/s)` / 1e12,
            prix_usd = `Release price (USD)`,
            # efficacité énergétique : TFLOP/s BF16 par watt (crête / TDP)
            efficacite = if_else(is.na(watt), NA_real_,
                                 bf16_tflops / watt))

# ---- efficacité énergétique : sélection trans-fabricants --------------------
# puces de centre de données, flagship par génération de chaque fabricant
efficacite <- read_csv(file.path(local_dir, "ml_hardware", "ml_hardware.csv"),
                       show_col_types = FALSE) |>
  transmute(gpu = `Hardware name`, fabricant = Manufacturer, sortie = `Release date`,
            watt = `TDP (W)`,
            bf16_tflops = `Tensor-FP16/BF16 performance (FLOP/s)` / 1e12,
            efficacite = bf16_tflops / watt) |>   # TFLOP/s BF16 par watt
  filter(!is.na(efficacite),
         str_detect(gpu, "NVIDIA (V100$|A100 SXM4 80 GB|H100 SXM5 80GB|H200 SXM|B200|GB200|GB300 \\(Blackwell Ultra\\))") |
         str_detect(gpu, "Google TPU (v4$|v5e$|v6e Trillium|v7 Ironwood)") |
         str_detect(gpu, "AMD Instinct (MI300X|MI325X|MI350X|MI355X)") |
         gpu %in% c("Amazon Trainium2", "Huawei Ascend 910B")) |>
  mutate(nom = gpu |>
           str_remove("NVIDIA |Google TPU |AMD Instinct |Huawei Ascend |Amazon ") |>
           str_remove(" \\(Blackwell Ultra\\)| SXM5 80GB| SXM4 80 GB| SXM$") |>
           str_squish(),
         fabricant = recode(fabricant, "Amazon AWS" = "Amazon"),
         annee = year(sortie))

# ---- modèles GLM (Zhipu / Z.ai) --------------------------------------------
glm <- read_csv(file.path(local_dir, "ai_models", "all_ai_models.csv"),
                show_col_types = FALSE) |>
  filter(str_detect(Model, "^GLM-5")) |>
  transmute(modele = Model, date = `Publication date`,
            parametres = Parameters, parametres_actifs = `Active parameters`,
            calcul_entrainement = `Training compute (FLOP)`,
            materiel = `Training hardware`)

# ---- ventes de puces IA par concepteur --------------------------------------
# https://epoch.ai/data/ai-chip-sales : estimations de ventes (livraisons)
# par concepteur de puces (Nvidia, Google, AMD, Amazon, Huawei, Cambricon),
# en unités et en équivalents H100. Le fichier est cumulé depuis le début
# (Q1 2022 pour Nvidia, Q4 2022 pour Google, 2024 pour les autres) :
# on repasse en livraisons trimestrielles.
chips <- read_csv(
    file.path(local_dir, "ai_chip_sales", "cumulative_timelines_by_designer.csv"),
    show_col_types = FALSE) |>
  transmute(designer = `Chip manufacturer`, fin = `End date`,
            h100e_cum = `Compute estimate in H100e (median)`,
            unites_cum = `Number of units (median)`,
            incomplet = coalesce(Incomplete, FALSE)) |>
  arrange(designer, fin) |>
  group_by(designer) |>
  mutate(h100e = h100e_cum - lag(h100e_cum, default = 0),
         unites = unites_cum - lag(unites_cum, default = 0)) |>
  ungroup() |>
  # trimestres complets seulement (le dernier trimestre d'Epoch est souvent
  # marqué « Incomplete »), et seulement quand tous les concepteurs sont suivis
  filter(!incomplet, fin >= "2024-01-01")

return(list(centres = dc, regions = regions, gpu = hw, glm = glm, chips = chips,
            efficacite = efficacite))
