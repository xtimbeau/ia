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
  "ai_models.zip" = "https://epoch.ai/data/ai_models.zip"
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
  transmute(gpu = `Hardware name`, sortie = `Release date`,
            memoire_go = `Memory (bytes)` / 1e9, watt = `TDP (W)`,
            bf16_tflops = `Tensor-FP16/BF16 performance (FLOP/s)` / 1e12,
            fp64_tflops = `FP64 (double precision) performance (FLOP/s)` / 1e12,
            prix_usd = `Release price (USD)`)

# ---- modèles GLM (Zhipu / Z.ai) --------------------------------------------
glm <- read_csv(file.path(local_dir, "ai_models", "all_ai_models.csv"),
                show_col_types = FALSE) |>
  filter(str_detect(Model, "^GLM-5")) |>
  transmute(modele = Model, date = `Publication date`,
            parametres = Parameters, parametres_actifs = `Active parameters`,
            calcul_entrainement = `Training compute (FLOP)`,
            materiel = `Training hardware`)

return(list(centres = dc, regions = regions, gpu = hw, glm = glm))
