# Data Transformation with dplyr
# Hybrid Data Analysis Project

# Load packages
library(dplyr)
library(ggplot2)
library(palmerpenguins)

# Create folders
dir.create("figures", showWarnings = FALSE)
dir.create("tables", showWarnings = FALSE)

set.seed(42)




# Load dataset

data("penguins")

penguins <- na.omit(penguins)



# View dataset

head(penguins)

str(penguins)

summary(penguins)

dim(penguins)


dataset_summary <- data.frame(

  Variable = names(penguins),

  Type = sapply(penguins, class),

  Missing = sapply(penguins, function(x) sum(is.na(x)))

)

write.csv(
  dataset_summary,
  "tables/dataset_summary.csv",
  row.names = FALSE
)



# ggplot(
#   penguins,
#   aes(
#     bill_length_mm,
#     bill_depth_mm,
#     colour = species
#   )
# ) +
#   geom_point(size = 3) +
#   theme_minimal()

# ggsave(
#   "figures/Figure1_OriginalDataset.png",
#   width = 7,
#   height = 5,
#   dpi = 300
# )

figure1 <- ggplot(
  penguins,
  aes(
    bill_length_mm,
    bill_depth_mm,
    colour = species
  )
) +
  geom_point(size = 3) +
  theme_minimal() +
  labs(
    title = "Original Palmer Penguins Dataset",
    x = "Bill Length (mm)",
    y = "Bill Depth (mm)"
  )

figure1

ggsave(
  "figures/Figure1_OriginalDataset.png",
  plot = figure1,
  width = 7,
  height = 5,
  dpi = 300
)

# Dataset overview

cat("\n")
cat("=====================================\n")
cat("DATASET OVERVIEW\n")
cat("=====================================\n")

cat("Number of observations :", nrow(penguins), "\n")
cat("Number of variables    :", ncol(penguins), "\n")

cat("\nSpecies Distribution\n")
print(table(penguins$species))

cat("\nIsland Distribution\n")
print(table(penguins$island))


figure2 <- ggplot(
  penguins,
  aes(species, fill = species)
) +
  geom_bar() +
  theme_minimal() +
  labs(
    title = "Number of Penguins in Each Species",
    x = "Species",
    y = "Count"
  )

figure2

ggsave(
  "figures/Figure2_SpeciesDistribution.png",
  plot = figure2,
  width = 7,
  height = 5,
  dpi = 300
)


figure3 <- ggplot(
  penguins,
  aes(body_mass_g, fill = species)
) +
  geom_histogram(
    bins = 25,
    alpha = 0.7
  ) +
  theme_minimal() +
  labs(
    title = "Distribution of Penguin Body Mass",
    x = "Body Mass (g)",
    y = "Frequency"
  )

figure3

ggsave(
  "figures/Figure3_BodyMassDistribution.png",
  plot = figure3,
  width = 7,
  height = 5,
  dpi = 300
)

species_summary <- data.frame(
  table(penguins$species)
)

names(species_summary) <- c(
  "Species",
  "Count"
)

write.csv(
  species_summary,
  "tables/species_summary.csv",
  row.names = FALSE
)

# Select only the variables needed for analysis

penguin_data <- penguins %>%
  select(
    species,
    island,
    bill_length_mm,
    bill_depth_mm,
    body_mass_g,
    sex
  )

head(penguin_data)

write.csv(
  head(penguin_data,10),
  "tables/selected_variables.csv",
  row.names = FALSE
)


# Filter only Adelie penguins

adelie <- penguin_data %>%
  filter(species == "Adelie")

cat("Number of Adelie penguins:", nrow(adelie), "\n")


figure4 <- ggplot(
  adelie,
  aes(
    bill_length_mm,
    body_mass_g
  )
) +
  geom_point(
    colour = "steelblue",
    size = 3
  ) +
  theme_minimal() +
  labs(
    title = "Adelie Penguins",
    x = "Bill Length (mm)",
    y = "Body Mass (g)"
  )

figure4

ggsave(
  "figures/Figure4_Adelie_Filter.png",
  plot = figure4,
  width = 7,
  height = 5,
  dpi = 300
)

# Create a new body mass category using mutate()

penguin_data <- penguin_data %>%
  mutate(
    BodyMassCategory = case_when(
      body_mass_g < 4000 ~ "Light",
      body_mass_g < 5000 ~ "Medium",
      TRUE ~ "Heavy"
    )
  )

table(penguin_data$BodyMassCategory)

figure5 <- ggplot(
  penguin_data,
  aes(
    BodyMassCategory,
    fill = BodyMassCategory
  )
) +
  geom_bar() +
  theme_minimal() +
  labs(
    title = "Penguins by Body Mass Category",
    x = "Body Mass Category",
    y = "Count"
  )

figure5

ggsave(
  "figures/Figure5_BodyMassCategory.png",
  plot = figure5,
  width = 7,
  height = 5,
  dpi = 300
)

bodymass_summary <- penguin_data %>%
  group_by(species) %>%
  summarise(
    AverageBodyMass = mean(body_mass_g),
    AverageBillLength = mean(bill_length_mm),
    AverageBillDepth = mean(bill_depth_mm),
    Count = n()
  )

bodymass_summary

write.csv(
  bodymass_summary,
  "tables/bodymass_summary.csv",
  row.names = FALSE
)

figure6 <- ggplot(
  bodymass_summary,
  aes(
    species,
    AverageBodyMass,
    fill = species
  )
) +
  geom_col() +
  theme_minimal() +
  labs(
    title = "Average Body Mass by Species",
    x = "Species",
    y = "Average Body Mass (g)"
  )

figure6

ggsave(
  "figures/Figure6_AverageBodyMass.png",
  plot = figure6,
  width = 7,
  height = 5,
  dpi = 300
)

figure7 <- ggplot(
  penguin_data,
  aes(
    species,
    body_mass_g,
    fill = species
  )
) +
  geom_boxplot() +
  theme_minimal() +
  labs(
    title = "Body Mass Distribution by Species",
    x = "Species",
    y = "Body Mass (g)"
  )

figure7

ggsave(
  "figures/Figure7_Boxplot.png",
  plot = figure7,
  width = 7,
  height = 5,
  dpi = 300
)

figure8 <- ggplot(
  penguin_data,
  aes(
    bill_length_mm,
    body_mass_g,
    colour = species
  )
) +
  geom_point(size = 3) +
  theme_minimal() +
  labs(
    title = "Bill Length vs Body Mass",
    x = "Bill Length (mm)",
    y = "Body Mass (g)"
  )

figure8

ggsave(
  "figures/Figure8_ScatterPlot.png",
  plot = figure8,
  width = 7,
  height = 5,
  dpi = 300
)

# Average body mass for each island

island_summary <- penguin_data %>%
  group_by(island) %>%
  summarise(
    AverageBodyMass = mean(body_mass_g),
    Count = n()
  )

island_summary

write.csv(
  island_summary,
  "tables/island_summary.csv",
  row.names = FALSE
)



figure9 <- ggplot(
  island_summary,
  aes(
    island,
    AverageBodyMass,
    fill = island
  )
) +
  geom_col() +
  theme_minimal() +
  labs(
    title = "Average Body Mass by Island",
    x = "Island",
    y = "Average Body Mass (g)"
  )

figure9

ggsave(
  "figures/Figure9_IslandComparison.png",
  plot = figure9,
  width = 7,
  height = 5,
  dpi = 300
)
sex_summary <- penguin_data %>%
  group_by(sex) %>%
  summarise(
    AverageBodyMass = mean(body_mass_g),
    AverageBillLength = mean(bill_length_mm),
    Count = n()
  )

sex_summary

write.csv(
  sex_summary,
  "tables/sex_summary.csv",
  row.names = FALSE
)

figure10 <- ggplot(
  sex_summary,
  aes(
    sex,
    AverageBodyMass,
    fill = sex
  )
) +
  geom_col() +
  theme_minimal() +
  labs(
    title = "Average Body Mass by Sex",
    x = "Sex",
    y = "Average Body Mass (g)"
  )

figure10

ggsave(
  "figures/Figure10_SexComparison.png",
  plot = figure10,
  width = 7,
  height = 5,
  dpi = 300
)

final_summary <- penguin_data %>%
  group_by(species, island) %>%
  summarise(
    Penguins = n(),
    MeanBodyMass = mean(body_mass_g),
    MeanBillLength = mean(bill_length_mm),
    .groups = "drop"
  )

final_summary

write.csv(
  final_summary,
  "tables/final_summary.csv",
  row.names = FALSE
)

figure11 <- ggplot(
  final_summary,
  aes(
    species,
    MeanBodyMass,
    fill = island
  )
) +
  geom_col(position = "dodge") +
  theme_minimal() +
  labs(
    title = "Average Body Mass by Species and Island",
    x = "Species",
    y = "Average Body Mass (g)"
  )

figure11

ggsave(
  "figures/Figure11_FinalSummary.png",
  plot = figure11,
  width = 7,
  height = 5,
  dpi = 300
)

cat("\n")
cat("=========================================\n")
cat("PROJECT COMPLETED SUCCESSFULLY\n")
cat("=========================================\n")

cat("Observations :", nrow(penguins), "\n")
cat("Variables    :", ncol(penguins), "\n")
cat("Species      :", length(unique(penguins$species)), "\n")
cat("Islands      :", length(unique(penguins$island)), "\n")

cat("\nFigures saved in : figures/\n")
cat("Tables saved in  : tables/\n")

cat("=========================================\n")