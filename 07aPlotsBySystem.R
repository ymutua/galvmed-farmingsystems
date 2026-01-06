# Plot livestock numbers per system and country
# Last modified by John Mutua on 9/12/2024

library(ggplot2)
library(dplyr)

root <- "/Users/s2255815/Library/CloudStorage/OneDrive-UniversityofEdinburgh/Work/Projects/GALVmed/Analysis"

# Load calibrated data
livestock_calibrated <- read.csv(paste0(root, "/Outputs/Livestock_population_system_calibrated.csv")) %>%
  mutate(Population_Millions = Population_Calibrated / 1e6,
         System_Name = factor(System_Name, levels = c("Pastoral", "Agro-pastoral", "Mixed-small scale", "Mixed-medium scale", "Urban and periurban", "Large-scale commercial")))

# Plot by country and system
p1 <- ggplot(livestock_calibrated, aes(x = System_Name, y = Population_Millions, fill = System_Name)) +
  geom_bar(stat = "identity") +
  facet_grid(Species ~ Country, scales = "free_x") +
  theme_bw() +
  theme(text = element_text(size = 12), axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "none") +
  labs(title = "",
       x = "", y = "Population (Millions)")

ggsave(paste0(root, "/Outputs/livestock_by_system_country.png"), p1, width = 12, height = 8)

# Plot by species and system
p2 <- ggplot(livestock_calibrated, aes(x = System_Name, y = Population_Millions, fill = Country)) +
  geom_bar(stat = "identity", position = "dodge") +
  facet_grid(Country ~ Species, scales = "free_x") +
  theme_bw() +
  theme(text = element_text(size = 12), axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(title = "",
       x = "", y = "Population (Millions)", fill = "Country")

ggsave(paste0(root, "/Outputs/livestock_by_system_species.png"), p2, width = 12, height = 8)

# Plot livestock percentages by system
p3 <- livestock_calibrated %>%
  group_by(Country, Species) %>%
  mutate(Total_Species = sum(Population_Calibrated),
         Percentage = Population_Calibrated / Total_Species * 100) %>%
  ggplot(aes(x = System_Name, y = Percentage, fill = System_Name)) +
  geom_bar(stat = "identity") +
  geom_text(aes(label = paste0(round(Percentage, 1), "%")), vjust = -0.3, size = 3) +
  facet_grid(Species ~ Country) +
  scale_y_continuous(limits = c(0, 100)) +
  theme_bw() +
  theme(text = element_text(size = 12), axis.text.x = element_text(angle = 45, hjust = 1), legend.position = "none") +
  labs(title = "",
       x = "", y = "Percentage of Total Population")

ggsave(paste0(root, "/Outputs/livestock_percentage_by_system.png"), p3, width = 12, height = 8)

# Plot livestock keepers proportions by system and country (from processed data)
livestock_producers <- read.csv(paste0(root, "/Outputs/Livestock_producers_by_system.csv")) %>%
  group_by(Country) %>%
  mutate(Total_Producers = sum(Total_livestock_Producers),
         Percentage = Total_livestock_Producers / Total_Producers * 100,
         System = factor(System, levels = c("Pastoral", "Agro-pastoral", "Mixed-small scale", "Mixed-medium scale", "Urban and periurban", "Large-scale commercial")))

p4 <- ggplot(livestock_producers, aes(x = System, y = Percentage, fill = Country)) +
  geom_bar(stat = "identity", position = "dodge") +
  geom_text(aes(label = paste0(round(Percentage, 1), "%")), position = position_dodge(width = 0.9), vjust = -0.3, size = 3) +
  theme_bw() +
  theme(text = element_text(size = 12), axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(title = "",
       x = "", y = "Percentage of Livestock Producers", fill = "Country")

ggsave(paste0(root, "/Outputs/livestock_producers_by_system.png"), p4, width = 10, height = 6)

cat("Plots saved successfully\n")

