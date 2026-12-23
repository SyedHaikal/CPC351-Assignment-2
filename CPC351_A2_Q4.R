# CPC351 Assignment 02 - Question 4

library(dplyr)
library(ggplot2)

# Pick any of 8 csv.file to set the working directory.
if (interactive()) setwd(dirname(file.choose()))

# 4(a) Fuel types---
# I included Rakan Niaga registerationa in the natioanl total.
fuel_data <- data.frame()
for (i in 2019:2026) {
  car <- read.csv(paste0("cars_", i, ".csv"))
  
  # Only the 2024 file uses day first.
  if (i == 2024) {
    car$date_reg <- as.Date(car$date_reg, "%d/%m/%Y")
  } else {
    car$date_reg <- as.Date(car$date_reg, "%Y-%m-%d")
  }
  car$month <- as.numeric(format(car$date_reg, "%m"))
  
  # Keeping the Jan-Oct counts here avoids reading the files angain in Q4(c).
  fuel_count <- group_by(car, fuel) %>%
    summarise(count = n(), jan_oct = sum(month <= 10))
  fuel_count$year <- i
  fuel_data <- rbind(fuel_data, fuel_count)
}

# Check which fuel labels appear in each year.
print(xtabs(count ~ fuel + year, data = fuel_data))
type <- tolower(trimws(fuel_data$fuel))
#The label 'other' doesn't show us the car use petrol.
fuel_data$group <- "Unspecified"

# Petrol hybrids and cars that run on both petrol and gas still use petrol.
fuel_data$group[type == "petrol"] <- "Petrol"
fuel_data$group[type == "hybrid_petrol"] <- "Petrol hybrid"
fuel_data$group[type %in% c("petrol_ng", "petrol_lng")] <- "Petrol + gas"
fuel_data$group[type %in% c("diesel", "greendiesel")] <- "Diesel"
fuel_data$group[type == "electric"] <- "Electric"

# I grouped these four fuels together because each had very few registrations.
rare <- c("diesel_ng", "greendiesel_ng", "hybrid_diesel", "hydrogen")
fuel_data$group[type %in% rare] <- "Other non-petrol"
fuel_labels <- group_by(fuel_data, fuel, group) %>%
  summarise(count = sum(count), .groups = "drop")
print(as.data.frame(fuel_labels))

# 4(b) Annual counts and percentages-----
# Calculate the percentages before filtering so the yearly total includes all cars.
fuel_year <- group_by(fuel_data, year, group) %>%
  summarise(count = sum(count), .groups = "drop") %>%
  group_by(year) %>%
  mutate(total = sum(count), percentage = count / total * 100) %>%
  ungroup()
print(xtabs(count ~ year + group, data = fuel_year))
print(round(xtabs(percentage ~ year + group, data = fuel_year), 4))

groups <- c("Diesel", "Electric", "Other non-petrol")
non_petrol <- subset(fuel_year, group %in% groups)
annual <- group_by(non_petrol, year) %>%
  summarise(total = first(total), count = sum(count), percentage = sum(percentage))
print(as.data.frame(annual))

# Each bar represents the breakdown by fuel, with the total on top.
fuel_colours <- c("steelblue4", "seagreen", "darkorange3")
graph1 <- ggplot(non_petrol) +
  aes(x = year, y = count) +
  geom_col(aes(fill = group)) +
  geom_text(data = annual, aes(label = count),
            vjust = -0.3, size = 3.5) +
  scale_fill_manual(values = fuel_colours) +
  scale_x_continuous(breaks = 2019:2026) +
  labs(title = "Non-petrol vehicle registrations in Malaysia",
       x = "Year", y = "Number of registrations", fill = "Fuel type",
       caption = "Labels show non-petrol totals. 2026 covers January to October only.") +
  theme_minimal() + theme(legend.position = "bottom")
print(graph1)
ggsave("Q4_Count_Simple.png", graph1, width = 9, height = 4.7, bg ="white" )

#Each line show the group's share of all registrations that year.
graph2 <- ggplot(non_petrol) +
  aes(x = year, y = percentage, colour = group) +
  geom_line(linewidth = 1) +
  geom_point(aes(shape = group), size = 3) +
  scale_colour_manual(values = fuel_colours) +
  scale_x_continuous(breaks = 2019:2026) +
  labs(title = "Non-petrol share of vehicle registrations in Malaysia",
       x = "Year", y = "Share of all registrations (%)",
       colour = "Fuel type", shape = "Fuel type",
       caption = "Other non-petrol fuels stayed below 0.002% each year. 2026 covers January to October only.") +
  theme_minimal() + theme(legend.position = "bottom")
print(graph2)
ggsave("Q4_Percentage_Simple.png", graph2, width = 9, height = 4.7, bg = "white")

# 4(c) Compare 2025 and 2026.
#The file only goes up to OCT.,so I used the same months for 2025.
recent <- subset(fuel_data, year %in% c(2025, 2026))
comparison <- group_by(recent, year) %>%
  summarise(total = sum(jan_oct),
            diesel = sum(jan_oct[group == "Diesel"]),
            electric = sum(jan_oct[group == "Electric"]),
            non_petrol = sum(jan_oct[group %in% groups]))
comparison$percentage <- comparison$non_petrol / comparison$total * 100
print(as.data.frame(comparison))

# Percentage increase in non-petrol registrations
growth <- (comparison$non_petrol[2] / comparison$non_petrol[1] - 1) * 100
print(round(growth, 2))

