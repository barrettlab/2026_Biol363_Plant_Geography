# 2026_Biol363_Plant_Geography

# Plant Geography workshop: making distribution maps, climate niche models, and model comparisons
## Goal:
### 1. Download GBIF occurrence data for several species in one genus
### 2. Make a colored distribution map
### 3. Extract a few bioclim variables for each occurrence point
### 4. Compare niches among species with simple plots and a basic model
### 5. Save figures as PDF files so students can inspect their results



## Install packages the first time you run this script. Only need to do this once!

```{r}
install.packages(c(
  "tidyverse",
  "rgbif",
  "sf",
  "terra",
  "geodata",
  "rnaturalearth",
  "rnaturalearthdata",
  "patchwork",
  "broom"
))
```

# Load libraries ----------------------------------------------------------

```{r}
# tidyverse: Wickham et al. (2019) — A collection of R packages for data science and visualization (JOSS)
library(tidyverse)

# rgbif: Chamberlain et al. (2023) — Interface to the Global Biodiversity Information Facility (GBIF) API
library(rgbif)

# sf: Pebesma (2018) — Simple Features for R: standardized spatial vector data handling (R Journal)
library(sf)

# terra: Hijmans (2023) — Spatial data analysis and modeling with raster data in R
library(terra)

# geodata: Hijmans et al. — Tools for downloading and working with global geographic data (e.g., WorldClim)
library(geodata)

# rnaturalearth: South (2017) — World map data from Natural Earth for use in R
library(rnaturalearth)

# patchwork: Pedersen (2020) — Combine multiple ggplot2 plots into a single figure
library(patchwork)

# broom: Robinson et al. (2023) — Convert statistical model outputs into tidy data frames
library(broom)
```

# Create an output folder for saved figures and tables --------------------

### First, you need to create a new folder on your desktop called R_analysis (or something)
### Then, in Rstudio, choose Session > Set working directory, and then choose the folder you just created. To check the present working directory (the one you are in)

```{r}
getwd()
```
### Within R_analysis, now you can create a folder called "outputs" in the working directory.
### All PDFs and CSV files will be saved there. CSV files can be opened with MS excel.
```{r}
dir.create("outputs", showWarnings = FALSE)
```

# Part 1. Choose a genus and 3-4 species from that genus in North America (I can help!) --------------------------------------------------

### For this example, we will choose some species of maples, the genus Acer. However, you can choose any genus you want and we can come up with a species list together.
### Make a vector of species names (3-4 species -- make sure they are in North America!).
### You can replace these with species from another genus.

```{r}
species_list <- c(
  "Acer rubrum",
  "Acer saccharum",
  "Acer saccharinum",
  "Acer platanoides"
)
```

```{r}
# Another example from oaks (Quercus)
species_list <- c(
  "Quercus rubra",
  "Quercus alba",
  "Quercus muehlenbergii",
  "Quercus montana"
)
```

# Part 2. Download GBIF occurrence data ----------------------------------

### This function downloads occurrence data for one species,
### keeps only usable coordinates, and adds the species name.

```{r}
get_gbif_points <- function(species_name, n = 500) {
  occ_data(
    scientificName = species_name,
    hasCoordinate = TRUE,
    limit = n
  )$data |>
    select(
      species,
      decimalLongitude,
      decimalLatitude,
      countryCode,
      stateProvince,
      year,
      basisOfRecord,
      coordinateUncertaintyInMeters
    ) |>
    drop_na(decimalLongitude, decimalLatitude) |>
    mutate(species = species_name) |>
    filter(
      between(decimalLongitude, -180, 180),
      between(decimalLatitude, -90, 90)
    ) |>
    filter(
      is.na(coordinateUncertaintyInMeters) |
        coordinateUncertaintyInMeters <= 10000
    ) |>
    distinct(species, decimalLongitude, decimalLatitude, .keep_all = TRUE)
}
```

### Use map_dfr() to repeat the same task for every species and combine all results into one data frame.

```{r}
occ_raw <- map_dfr(species_list, get_gbif_points, n = 500)
```

### Look at the first few rows
```{r}
head(occ_raw)
```

### Check how many points were returned for each species

```{r}
occ_raw |>
  count(species)
```

### Keep only points from North America.
### This can help if introduced species have many records outside the study area.


```{r}
occ_na <- occ_raw |>
  filter(decimalLongitude >= -170, decimalLongitude <= -50) |>
  filter(decimalLatitude >= 15, decimalLatitude <= 75)
```

# Part 3. Make a distribution map ----------------------------------------

### Download a simple country boundary map

```{r}
world <- ne_countries(scale = "medium", returnclass = "sf")
```

### Build the map object first, then print it and save it.

```{r}
map_plot <- ggplot() +
  geom_sf(data = world, fill = "gray95", color = "gray80", linewidth = 0.2) +
  geom_point(
    data = occ_na,
    aes(x = decimalLongitude, y = decimalLatitude, color = species),
    size = 1.4,
    alpha = 0.7
  ) +
  coord_sf(xlim = c(-170, -50), ylim = c(15, 75), expand = FALSE) +
  labs(
    title = "GBIF occurrence records for selected species",
    x = "Longitude",
    y = "Latitude",
    color = "Species"
  ) +
  theme_minimal()

map_plot

ggsave(
  filename = "outputs/01_distribution_map.pdf",
  plot = map_plot,
  width = 10,
  height = 6
)
```

# Part 4. Download bioclim variables -------------------------------------

### WorldClim "bio" contains 19 bioclimatic variables.
### Resolution = 10 minutes is coarse but fast for a class exercise.

```{r}
bio <- worldclim_global(var = "bio", res = 10, path = tempdir())

# Check variable names
names(bio)
```

### Keep only a few variables for a simple comparison.
### bio_1  = annual mean temperature
### bio_4  = temperature seasonality
### bio_12 = annual precipitation

```{r}
bio_small <- bio[[c("wc2.1_10m_bio_1", "wc2.1_10m_bio_4", "wc2.1_10m_bio_12")]]
```

# Part 5. Extract climate values for each occurrence point ----------------

### Convert the occurrence data frame to a spatial object

```{r}
occ_vect <- vect(
  occ_na,
  geom = c("decimalLongitude", "decimalLatitude"),
  crs = "EPSG:4326"
)
```

### Extract raster values at each occurrence point

```{r}
climate_values <- extract(bio_small, occ_vect)

### Combine climate values back with the occurrence data
occ_clim <- bind_cols(
  occ_na,
  climate_values |>
    select(-ID)
)

### Rename the WorldClim columns to simpler names
occ_clim <- occ_clim |>
  rename_with(
    ~ str_replace(.x, "wc2\\.1_10m_", ""),
    starts_with("wc2.1_10m_")
  )

### Remove rows with missing climate values
occ_clim <- occ_clim |>
  drop_na(bio_1, bio_4, bio_12)

### View the final dataset
glimpse(occ_clim)

# Save the cleaned occurrence-climate dataset
write_csv(occ_clim, "outputs/occurrence_bioclim_data.csv")
```

# Part 6. Make a long-format climate table for easy plotting --------------

### This reshapes the 3 bioclim variables into one column.
### That allows us to create faceted plots without repeating code.

```{r}
occ_clim_long <- occ_clim |>
  pivot_longer(
    cols = c(bio_1, bio_4, bio_12),
    names_to = "variable",
    values_to = "value"
  ) |>
  mutate(
    variable = recode(
      variable,
      bio_1 = "BIO1: Annual mean temperature",
      bio_4 = "BIO4: Temperature seasonality",
      bio_12 = "BIO12: Annual precipitation"
    )
  )
```

# Part 7. Compare climate niches with combined plots ----------------------

## 7A. Combined boxplots for all 3 variables

```{r}
boxplot_combined <- ggplot(
  occ_clim_long,
  aes(x = species, y = value, fill = species)
) +
  geom_boxplot(alpha = 0.8, outlier.alpha = 0.35) +
  facet_wrap(~ variable, scales = "free_y") +
  labs(
    title = "Comparison of climate conditions across species",
    x = NULL,
    y = "Value"
  ) +
  theme_minimal() +
  theme(
    legend.position = "none",
    axis.text.x = element_text(angle = 30, hjust = 1)
  )

boxplot_combined

ggsave(
  filename = "outputs/02_boxplots_bioclim_variables.pdf",
  plot = boxplot_combined,
  width = 11,
  height = 7
)
```

## 7B. Combined density plots for all 3 variables

```{r}
density_combined <- ggplot(
  occ_clim_long,
  aes(x = value, fill = species)
) +
  geom_density(alpha = 0.45) +
  facet_wrap(~ variable, scales = "free") +
  labs(
    title = "Niche overlap across three bioclim variables",
    x = "Bioclim value",
    y = "Density",
    fill = "Species"
  ) +
  theme_minimal()

density_combined

ggsave(
  filename = "outputs/03_density_bioclim_variables.pdf",
  plot = density_combined,
  width = 11,
  height = 7
)
```

# 7C. Scatterplots for all pairwise combinations of the 3 variables
### These are useful because they show niche separation in 2D climate space.

```{r}
scatter_1 <- ggplot(occ_clim, aes(x = bio_1, y = bio_4, color = species)) +
  geom_point(alpha = 0.5, size = 1.3) +
  labs(
    title = "BIO1 vs BIO4",
    x = "BIO1: Annual mean temperature",
    y = "BIO4: Temperature seasonality"
  ) +
  theme_minimal()

scatter_2 <- ggplot(occ_clim, aes(x = bio_1, y = bio_12, color = species)) +
  geom_point(alpha = 0.5, size = 1.3) +
  labs(
    title = "BIO1 vs BIO12",
    x = "BIO1: Annual mean temperature",
    y = "BIO12: Annual precipitation"
  ) +
  theme_minimal()

scatter_3 <- ggplot(occ_clim, aes(x = bio_4, y = bio_12, color = species)) +
  geom_point(alpha = 0.5, size = 1.3) +
  labs(
    title = "BIO4 vs BIO12",
    x = "BIO4: Temperature seasonality",
    y = "BIO12: Annual precipitation"
  ) +
  theme_minimal()

scatter_combined <- (scatter_1 + scatter_2) / scatter_3 +
  plot_annotation(title = "Pairwise comparisons of climate niche space")

scatter_combined

ggsave(
  filename = "outputs/04_scatterplots_bioclim_pairs.pdf",
  plot = scatter_combined,
  width = 11,
  height = 9
)
```

# Part 8. Summarize niches numerically -----------------------------------

### This table gives a quick summary for each species

```{r}
niche_summary <- occ_clim |>
  group_by(species) |>
  summarise(
    n_points = n(),
    mean_bio1 = mean(bio_1, na.rm = TRUE),
    mean_bio4 = mean(bio_4, na.rm = TRUE),
    mean_bio12 = mean(bio_12, na.rm = TRUE),
    sd_bio1 = sd(bio_1, na.rm = TRUE),
    sd_bio4 = sd(bio_4, na.rm = TRUE),
    sd_bio12 = sd(bio_12, na.rm = TRUE),
    .groups = "drop"
  )

niche_summary

write_csv(niche_summary, "outputs/05_niche_summary.csv")
```

# Part 9. Build simple models for all species -----------------------------

### This is not a full species distribution model.
### It is a simple one-vs-all classification model asking: "How do climate variables distinguish one species from the others?"

```{r}
fit_species_model <- function(target_species, data) {
  model_data <- data |>
    mutate(target = if_else(species == target_species, 1, 0))

  glm(
    target ~ bio_1 + bio_4 + bio_12,
    data = model_data,
    family = binomial()
  )
}

### Fit one model per species
model_list <- set_names(species_list) |>
  map(fit_species_model, data = occ_clim)
```

### View one example model summary

```{r}
summary(model_list[["Acer rubrum"]])
```

# Part 10. Make predicted-probability plots for all species --------------

### This function creates predicted probabilities for one species
### and returns a ggplot object.

```{r}
make_prediction_plot <- function(target_species, data, model) {
  model_data <- data |>
    mutate(
      target = if_else(species == target_species, 1, 0),
      predicted = predict(model, newdata = data, type = "response")
    )

  ggplot(model_data, aes(x = bio_1, y = predicted, color = species)) +
    geom_point(alpha = 0.5, size = 1.3) +
    labs(
      title = paste("Predicted probability of", target_species),
      x = "BIO1: Annual mean temperature",
      y = "Predicted probability"
    ) +
    theme_minimal()
}

# Build one prediction plot per species
prediction_plots <- map(
  species_list,
  \(sp) make_prediction_plot(sp, occ_clim, model_list[[sp]])
)

# Combine the prediction plots into one figure
prediction_combined <- wrap_plots(prediction_plots, ncol = 2) +
  plot_annotation(title = "Simple climate models for all species")

prediction_combined

ggsave(
  filename = "outputs/06_model_prediction_plots.pdf",
  plot = prediction_combined,
  width = 11,
  height = 8.5
)
```

# Part 11. Save model coefficients for comparison --------------

### Extract coefficients from each model into one table

```{r}
model_coefficients <- imap_dfr(
  model_list,
  \(model, species_name) {
    broom::tidy(model) |>
      mutate(species = species_name)
  }
)

write_csv(model_coefficients, "outputs/07_model_coefficients.csv")
```

# Part 12. Summarize and plot model coefficients --------------------------

### Convert all model outputs into one tidy table.
### This gives one row per model term per species.

```{r}
model_terms <- imap_dfr(
  model_list,
  \(model, species_name) {
    tidy(model) |>
      mutate(species = species_name)
  }
)

# Keep only the climate predictor terms.
# We usually exclude the intercept because it is less biologically intuitive
# for students at this stage.
model_terms_clean <- model_terms |>
  filter(term != "(Intercept)") |>
  mutate(
    term = factor(
      term,
      levels = c("bio_1", "bio_4", "bio_12"),
      labels = c(
        "BIO1: Annual mean temperature",
        "BIO4: Temperature seasonality",
        "BIO12: Annual precipitation"
      )
    ),
    significance = case_when(
      p.value < 0.001 ~ "***",
      p.value < 0.01 ~ "**",
      p.value < 0.05 ~ "*",
      TRUE ~ "ns"
    ),
    significant = p.value < 0.05
  )

# Save the combined model term table so students can inspect it directly.
write_csv(model_terms_clean, "outputs/08_model_terms_with_pvalues.csv")

# View the table in the console
model_terms_clean
```

### Plot the model outputs as a figure showing the coefficients and p-values:


```{r}
# Faceted coefficient plot: one panel per species.
coef_plot_facet <- ggplot(
  model_terms_clean,
  aes(x = estimate, y = term)
) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray50") +
  geom_errorbarh(
    aes(xmin = estimate - (1.96 * std.error),
        xmax = estimate + (1.96 * std.error)),
    height = 0.15,
    linewidth = 0.5
  ) +
  geom_point(
    aes(shape = significant, color = significant),
    size = 2.8
  ) +
  facet_wrap(~ species) +
  scale_color_manual(values = c(`TRUE` = "black", `FALSE` = "gray60")) +
  scale_shape_manual(values = c(`TRUE` = 16, `FALSE` = 1)) +
  labs(
    title = "Climate model coefficients by species",
    x = "Coefficient estimate",
    y = NULL,
    color = "Significant",
    shape = "Significant"
  ) +
  theme_minimal()

coef_plot_facet

ggsave(
  filename = "outputs/10_model_coefficients_facet_plot.pdf",
  plot = coef_plot_facet,
  width = 11,
  height = 8
)
```
# Part 13. Short-answer questions -------------------------------
### Copy the questions and write your answers in a word document.
### Include relevant figures from the pdf plots (you can paste these into a word doc from Adobe acrobat or another pdf reader)

## 1. Which species has the broadest geographic range on the map?

## 2. Which species appears to occur in the warmest climates?

## 3. Which species appears to occur in the wettest climates?

## 4. Do the species overlap strongly in climate space, or do they separate?

## 5. Which bioclim variable seems most useful for distinguishing species?

## 6. Do the simple one-vs-all models suggest that species occupy different climatic niches?

## 7. How might habitat preference, dispersal, or evolutionary history explain the patterns you observed?

## 8. You downloaded these data from GBIF. What do we know about GBIF, the sources of occurrence data that GBIF aggregates, and known biases? How do you think these biases might affect niche model evaluation? 





