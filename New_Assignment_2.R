# Make sure every csv file is within the same folder
setwd("C:/Users/usedr/Documents/Year 3 Sem 1/CPC351/Assignment 2 Local")

library(dplyr)
library(tidyr)
library(ggplot2)

# Read each dataset and treat empty cells as NA
data2019 <- read.csv("cars_2019.csv", na.strings = c("", "NA", " "), strip.white = TRUE)
data2020 <- read.csv("cars_2020.csv", na.strings = c("", "NA", " "), strip.white = TRUE)
data2021 <- read.csv("cars_2021.csv", na.strings = c("", "NA", " "), strip.white = TRUE)
data2022 <- read.csv("cars_2022.csv", na.strings = c("", "NA", " "), strip.white = TRUE)
data2023 <- read.csv("cars_2023.csv", na.strings = c("", "NA", " "), strip.white = TRUE)
data2024 <- read.csv("cars_2024.csv", na.strings = c("", "NA", " "), strip.white = TRUE)
data2025 <- read.csv("cars_2025.csv", na.strings = c("", "NA", " "), strip.white = TRUE)
data2026 <- read.csv("cars_2026.csv", na.strings = c("", "NA", " "), strip.white = TRUE)

# Data Pre-Processing and Cleaning----------------------------------------------
# Quick structure & summary check
summary(data2019)
summary(data2020)
summary(data2021)
summary(data2022)
summary(data2023)
summary(data2024)
summary(data2025)
summary(data2026)

# Check actual NA counts per column
colSums(is.na(data2019))
colSums(is.na(data2020))
colSums(is.na(data2021))
colSums(is.na(data2022))
colSums(is.na(data2023))
colSums(is.na(data2024))
colSums(is.na(data2025))
colSums(is.na(data2026))

# Inspect the date_reg in 2024
bad_dates_2024 <- data2024$date_reg[nchar(data2024$date_reg) != 10]
head(unique(bad_dates_2024), 20)
length(bad_dates_2024)

# Check sample date formats across all 8 datasets
head(data2019$date_reg, 3)
head(data2020$date_reg, 3)
head(data2021$date_reg, 3)
head(data2022$date_reg, 3)
head(data2023$date_reg, 3)
head(data2024$date_reg[nchar(data2024$date_reg) == 10], 3)
head(data2025$date_reg, 3)
head(data2026$date_reg, 3)

# Confirm whether all rows in data2024 use "/" (no mixed formats)
all(grepl("/", data2024$date_reg))

# Combine all 8 datasets into one data frame
car_registration <- rbind(data2019, data2020, data2021, data2022,
                  data2023, data2024, data2025, data2026)

# Check which states disappeared in 2025 and 2026
setdiff(unique(data2024$state), unique(data2025$state))
setdiff(unique(data2024$state), unique(data2026$state))

# Check unique categories of each columns
table(car_registration$state)
table(car_registration$colour)
table(car_registration$fuel)
table(car_registration$type)
sort(unique(car_registration$maker))

# Fix uppercase/lowercase duplicates in maker column
car_registration$maker[car_registration$maker == "Bmw"] <- "BMW"
car_registration$maker[car_registration$maker == "Jac"] <- "JAC"
car_registration$maker[car_registration$maker == "Mclaren"] <- "McLaren"
sort(unique(car_registration$maker))

# Separate slash-formatted dates from hyphen-formatted dates
slash_rows <- grepl("/", car_registration$date_reg)

# Parse each format accurately into a single Date vector
parsed_dates <- rep(as.Date(NA), nrow(car_registration))
parsed_dates[!slash_rows] <- as.Date(car_registration$date_reg[!slash_rows], format = "%Y-%m-%d")
parsed_dates[slash_rows]  <- as.Date(car_registration$date_reg[slash_rows],  format = "%d/%m/%Y")

# Save back to car_registration
car_registration$date_reg <- parsed_dates
head(car_registration$date_reg, 3)

# Create the 'year' column
car_registration$year <- as.integer(format(car_registration$date_reg, "%Y"))

# Question 1--------------------------------------------------------------------

# Create a state by year table
state_year_tbl <- table(car_registration$state, car_registration$year)
print(state_year_tbl)

# Set default bar plot visual settings
default_par <- par(no.readonly = TRUE)
par(mar = c(5, 9, 4, 2))
options(scipen = 999)

# 2019
state2019 <- sort(state_year_tbl[, "2019"])
cols2019 <- ifelse(names(state2019) == "Rakan Niaga", 
                   "darkorange", "steelblue")
bp1 <- barplot(state2019, horiz=TRUE, 
              xlab="Number of Registered Vehicles (Count)",
              main="Registered Vehicles by States / Rakan Niaga
                    \n(January-December 2019)",
              las=1,
              cex.names=0.8,
              col= cols2019,
              xlim = c(0, max(state2019) * 1.15)
)
text(x = state2019,
     y = bp1,
     labels = format(state2019, big.mark = ",", trim= TRUE),
     pos = 4,
     cex = 0.8)
legend("bottomright", legend = c("Rakan Niaga", "State JPJ Office"),
       fill = c("darkorange", "steelblue"), bty = "n", cex = 0.8)

# 2020
state2020 <- sort(state_year_tbl[, "2020"])
cols2020 <- ifelse(names(state2020) == "Rakan Niaga", 
                   "darkorange", "steelblue")
bp2 <- barplot(state2020, horiz=TRUE, 
               xlab="Number of Registered Vehicles (Count)",
               main="Registered Vehicles by States / Rakan Niaga
                    \n(January-December 2020)",
               las=1,
               cex.names=0.8,
               col= cols2020,
               xlim = c(0, max(state2020) * 1.15)
)
text(x = state2020,
     y = bp2,
     labels = format(state2020, big.mark = ",", trim= TRUE),
     pos = 4,
     cex = 0.8)
legend("bottomright", legend = c("Rakan Niaga", "State JPJ Office"),
       fill = c("darkorange", "steelblue"), bty = "n", cex = 0.8)

# 2021
state2021 <- sort(state_year_tbl[, "2021"])
cols2021 <- ifelse(names(state2021) == "Rakan Niaga", 
                   "darkorange", "steelblue")
bp3 <- barplot(state2021, horiz=TRUE, 
               xlab="Number of Registered Vehicles (Count)",
               main="Registered Vehicles by States / Rakan Niaga
                    \n(January-December 2021)",
               las=1,
               cex.names=0.8,
               col= cols2021,
               xlim = c(0, max(state2021) * 1.15)
)
text(x = state2021,
     y = bp3,
     labels = format(state2021, big.mark = ",", trim= TRUE),
     pos = 4,
     cex = 0.8)
legend("bottomright", legend = c("Rakan Niaga", "State JPJ Office"),
       fill = c("darkorange", "steelblue"), bty = "n", cex = 0.8)

# 2022
state2022 <- sort(state_year_tbl[, "2022"])
cols2022 <- ifelse(names(state2022) == "Rakan Niaga", 
                   "darkorange", "steelblue")
bp4 <- barplot(state2022, horiz=TRUE, 
               xlab="Number of Registered Vehicles (Count)",
               main="Registered Vehicles by States / Rakan Niaga
                    \n(January-December 2022)",
               las=1,
               cex.names=0.8,
               col= cols2022,
               xlim = c(0, max(state2022) * 1.15)
)
text(x = state2022,
     y = bp4,
     labels = format(state2022, big.mark = ",", trim= TRUE),
     pos = 4,
     cex = 0.8)
legend("bottomright", legend = c("Rakan Niaga", "State JPJ Office"),
       fill = c("darkorange", "steelblue"), bty = "n", cex = 0.8)

# 2023
state2023 <- sort(state_year_tbl[, "2023"])
cols2023 <- ifelse(names(state2023) == "Rakan Niaga", 
                   "darkorange", "steelblue")
bp5 <- barplot(state2023, horiz=TRUE, 
               xlab="Number of Registered Vehicles (Count)",
               main="Registered Vehicles by States / Rakan Niaga
                    \n(January-December 2023)",
               las=1,
               cex.names=0.8,
               col= cols2023,
               xlim = c(0, max(state2023) * 1.15)
)
text(x = state2023,
     y = bp5,
     labels = format(state2023, big.mark = ",", trim= TRUE),
     pos = 4,
     cex = 0.8)
legend("bottomright", legend = c("Rakan Niaga", "State JPJ Office"),
       fill = c("darkorange", "steelblue"), bty = "n", cex = 0.8)

# 2024
state2024 <- sort(state_year_tbl[, "2024"])
cols2024 <- ifelse(names(state2024) == "Rakan Niaga", 
                   "darkorange", "steelblue")
bp6 <- barplot(state2024, horiz=TRUE, 
               xlab="Number of Registered Vehicles (Count)",
               main="Registered Vehicles by States / Rakan Niaga
                    \n(January-December 2024)",
               las=1,
               cex.names=0.8,
               col= cols2024,
               xlim = c(0, max(state2024) * 1.15)
)
text(x = state2024,
     y = bp6,
     labels = format(state2024, big.mark = ",", trim= TRUE),
     pos = 4,
     cex = 0.8)
legend("bottomright", legend = c("Rakan Niaga", "State JPJ Office"),
       fill = c("darkorange", "steelblue"), bty = "n", cex = 0.8)

# 2025
state2025 <- sort(state_year_tbl[, "2025"])
cols2025 <- ifelse(names(state2025) == "Rakan Niaga", 
                   "darkorange", "steelblue")
bp7 <- barplot(state2025, horiz=TRUE, 
               xlab="Number of Registered Vehicles (Count)",
               main="Registered Vehicles by States / Rakan Niaga
                    \n(January-December 2025)",
               las=1,
               cex.names=0.8,
               col= cols2025,
               xlim = c(0, max(state2025) * 1.15)
)
text(x = state2025,
     y = bp7,
     labels = format(state2025, big.mark = ",", trim= TRUE),
     pos = 4,
     cex = 0.8)
legend("bottomright", legend = c("Rakan Niaga", "State JPJ Office"),
       fill = c("darkorange", "steelblue"), bty = "n", cex = 0.8)

# 2026
state2026 <- sort(state_year_tbl[, "2026"])
cols2026 <- ifelse(names(state2026) == "Rakan Niaga", 
                   "darkorange", "steelblue")
bp8 <- barplot(state2026, horiz=TRUE, 
               xlab="Number of Registered Vehicles (Count)",
               main="Registered Vehicles by States / Rakan Niaga
                    \n(January-October 2026)",
               las=1,
               cex.names=0.8,
               col= cols2026,
               xlim = c(0, max(state2026) * 1.15)
)
text(x = state2026,
     y = bp8,
     labels = format(state2026, big.mark = ",", trim= TRUE),
     pos = 4,
     cex = 0.8)
legend("bottomright", legend = c("Rakan Niaga", "State JPJ Office"),
       fill = c("darkorange", "steelblue"), bty = "n", cex = 0.8)

par(default_par)

# Question 2--------------------------------------------------------------------
brand_cols <- c("Perodua" = "steelblue", "Proton" = "darkorange",
                "Honda" = "olivedrab", "Toyota" = "indianred",
                "Volvo" = "darkcyan", "BMW" = "orchid",
                "Mercedes Benz" = "sienna")

# 2019
penangBrand2019 <- table(car_registration$maker[car_registration$state == "Pulau Pinang" & car_registration$year == 2019])
penangBrand2019 <- sort(penangBrand2019, decreasing = TRUE)
penangBrand2019 <- head(penangBrand2019, 5)

percent2019 <- round(100 * penangBrand2019 / sum(penangBrand2019), 1)
label1 <- paste0(names(penangBrand2019), "\n", 
                 format(penangBrand2019, big.mark = ",", trim = TRUE), 
                 " vehicles (", percent2019, "%)")
pie(penangBrand2019, labels = label1, radius = 0.8,
    col = brand_cols[names(penangBrand2019)],
    main = "Top 5 Brand Registered in Penang in 2019
            \n(Share Among Top 5 Brands)")

# 2020
penangBrand2020 <- table(car_registration$maker[car_registration$state == "Pulau Pinang" & car_registration$year == 2020])
penangBrand2020 <- sort(penangBrand2020, decreasing = TRUE)
penangBrand2020 <- head(penangBrand2020, 5)

percent2020 <- round(100 * penangBrand2020 / sum(penangBrand2020), 1)
label2 <- paste0(names(penangBrand2020), "\n", 
                 format(penangBrand2020, big.mark = ",", trim = TRUE), 
                 " vehicles (", percent2020, "%)")
pie(penangBrand2020, labels = label2, radius = 0.8,
    col = brand_cols[names(penangBrand2020)],
    main = "Top 5 Brand Registered in Penang in 2020
            \n(Share Among Top 5 Brands)")

# 2021
penangBrand2021 <- table(car_registration$maker[car_registration$state == "Pulau Pinang" & car_registration$year == 2021])
penangBrand2021 <- sort(penangBrand2021, decreasing = TRUE)
penangBrand2021 <- head(penangBrand2021, 5)

percent2021 <- round(100 * penangBrand2021 / sum(penangBrand2021), 1)
label3 <- paste0(names(penangBrand2021), "\n", 
                 format(penangBrand2021, big.mark = ",", trim = TRUE), 
                 " vehicles (", percent2021, "%)")
pie(penangBrand2021, labels = label3, radius = 0.8,
    col = brand_cols[names(penangBrand2021)],
    main = "Top 5 Brand Registered in Penang in 2021
            \n(Share Among Top 5 Brands)")

# Question 3--------------------------------------------------------------------
#Take only the state
state_df <- car_registration[car_registration$state != "Rakan Niaga", ]

#Create new region column
state_df$region <- NA_character_

#naming each row region based on the state
state_df$region[state_df$state %in% c(
  "Perlis", "Kedah", "Pulau Pinang", "Perak"
)] <- "Northern"

state_df$region[state_df$state %in% c(
  "Selangor", "W.P. Kuala Lumpur", "W.P. Putrajaya", "Negeri Sembilan"
)] <- "Central"

state_df$region[state_df$state %in% c(
  "Pahang", "Terengganu", "Kelantan"
)] <- "East Coast"

state_df$region[state_df$state %in% c(
  "Melaka", "Johor"
)] <- "Southern"

state_df$region[state_df$state %in% c(
  "Sarawak", "Sabah", "W.P. Labuan"
)] <- "East Malaysia"

# Verify for 0 unmapped rows
sum(is.na(state_df$region))

#count each region and coloue couple
colour_counts <- as.data.frame(
  table(state_df$region, state_df$colour),
  stringsAsFactors = FALSE
)

#change column name
names(colour_counts) <- c(
  "region", "colour", "registrations"
)

#Descending orders
colour_counts <- colour_counts[
  order(-colour_counts$registrations),
]

#devide the datasets into eacg region own dataset
central <- subset(colour_counts, colour_counts$region=="Central")
East_Coast <- subset(colour_counts, colour_counts$region=="East Coast")
East_Malaysia <- subset(colour_counts, colour_counts$region=="East Malaysia")
Northern <- subset(colour_counts, colour_counts$region=="Northern")
Southern <- subset(colour_counts, colour_counts$region=="Southern")


#barplot based on top 6
x<-head(central, 6)
bp<-barplot(x$registrations, names.arg = x$colour,
        main = "Favourite Colour for Central Region",
        xlab = "Colour",
        ylab = "Registration",
        ylim = c(0,max(x$registrations)*1.2),
        col = c("gray90","black", "grey", "#c0c0c0","red", "brown"),
        border = "black")
text(bp, x$registrations, labels = x$registrations, pos = 3)

x<-head(East_Coast, 6)
bp<-barplot(x$registrations, names.arg = x$colour,
            main = "Favourite Colour for East Coast Region",
            xlab = "Colour",
            ylab = "Registration",
            ylim = c(0,max(x$registrations)*1.2),
            col = c("gray90","black", "grey","red","#c0c0c0", "blue"),
            border = "black")
text(bp, x$registrations, labels = x$registrations, pos = 3)

x<-head(East_Malaysia, 6)
bp<-barplot(x$registrations, names.arg = x$colour,
            main = "Favourite Colour for East Malaysia Region",
            xlab = "Colour",
            ylab = "Registration",
            ylim = c(0,max(x$registrations)*1.2),
            col = c("gray90","black", "#c0c0c0","brown","grey", "red"),
            border = "black")
text(bp, x$registrations, labels = x$registrations, pos = 3)

x<-head(Northern, 6)
bp<-barplot(x$registrations, names.arg = x$colour,
            main = "Favourite Colour for Northern Region",
            xlab = "Colour",
            ylab = "Registration",
            ylim = c(0,max(x$registrations)*1.2),
            col = c("gray90","black", "grey","#c0c0c0","red", "blue"),
            border = "black")
text(bp, x$registrations, labels = x$registrations, pos = 3)

x<-head(Southern, 6)
bp<-barplot(x$registrations, names.arg = x$colour,
            main = "Favourite Colour for Southern Region",
            xlab = "Colour",
            ylab = "Registration",
            ylim = c(0,max(x$registrations)*1.2),
            col = c("gray90","black", "#c0c0c0","grey","red", "brown"),
            border = "black")
text(bp, x$registrations, labels = x$registrations, pos = 3)

# Question 4--------------------------------------------------------------------
# 4(a) Fuel types---
# I included Rakan Niaga registerationa in the natioanl total.
fuel_data <- data.frame()

for (i in 2019:2026) {
  car <- subset(car_registration, year == i)

  car$month <- as.numeric(format(car$date_reg, "%m"))

  # Keeping the Jan-Oct counts here avoids reading the files angain in Q4(c).
  fuel_count <- group_by(car, fuel) %>%
    summarise(count = n(), jan_oct = sum(month <= 10, na.rm = TRUE))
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



# Question 5--------------------------------------------------------------------

# Data frames storing car brands

brand2019 <- data.frame(brand = c(tolower(car_registration$maker[car_registration$year==2019])))

brand2020 <- data.frame(brand = c(tolower(car_registration$maker[car_registration$year==2020])))

brand2021 <- data.frame(brand = c(tolower(car_registration$maker[car_registration$year==2021])))

brand2022 <- data.frame(brand = c(tolower(car_registration$maker[car_registration$year==2022])))

brand2023 <- data.frame(brand = c(tolower(car_registration$maker[car_registration$year==2023])))

brand2024 <- data.frame(brand = c(tolower(car_registration$maker[car_registration$year==2024])))

brand2025 <- data.frame(brand = c(tolower(car_registration$maker[car_registration$year==2025])))

brand2026 <- data.frame(brand = c(tolower(car_registration$maker[car_registration$year==2026])))

# Mapping the car brands to their respective country of origins

origin_country <- data.frame(brand = c("abarth", "acura", "ak sportscar", "alfa romeo", "alpine", "allenbus",
                                       "ariel leader", "aston martin", "audi", "aurus", "austin", "aveling barford",
                                       "baic", "baw", "bentley", "beauford", "bison", "bmw", "boon koon",
                                       "borgward", "bufori malaysia", "buick", "byd", "cadillac", "cam",
                                       "carbodies", "caterham", "chana", "chery", "chevrolet", "chrysler",
                                       "citroen", "daihatsu", "daimler", "datsun", "delorean", "denza", "dfsk",
                                       "dodge", "dodge/commer", "dong feng", "ds automobiles", "eveasy", "farid",
                                       "ferrari", "fiat", "foday", "ford", "foton", "gac", "gac aion", "gac motor",
                                       "gac hyptec", "genesis", "gmc", "go auto", "golden dragon", "great wall",
                                       "hicom", "higer", "hillman", "holden", "honda", "huanghai", "hummer",
                                       "hycann", "hyundai", "ineos", "infiniti", "inokom", "isuzu", "jac",
                                       "jaecoo", "jaguar", "jeep", "jetour", "jinbei", "jmc", "jms", "joylong",
                                       "kia", "king long xiamen", "ktm", "lamborghini", "lancia", "land rover",
                                       "leapmotor", "lepas", "levc", "lexus", "lincoln", "lotus", "mahindra",
                                       "marcos", "maserati", "maxus", "mazda", "mclaren", "mercedes-maybach",
                                       "mercedes benz", "mg", "mg rover", "microlino", "mini", "mitsubishi",
                                       "mitsuoka", "morgan", "morris", "naza", "neta", "nissan", "omoda", "opel",
                                       "perodua", "peugeot", "pinzgauer", "polestar", "pontiac", "porsche",
                                       "proton", "renault", "rolls royce", "rox", "ruf", "saab", "seres",
                                       "shineray", "skyworth", "smart", "ssangyong", "standard", "subaru",
                                       "sutton", "suzuki", "tata", "td cars", "tesla", "togg", "toyota",
                                       "tq wuling", "triumph", "vinfast", "volkswagen", "volvo", "weststar maxus",
                                       "xiamen", "xinneng", "xpeng", "yangtse", "zeekr", "zxauto"),
                             origin_country = c ("Italy", "Japan", "United Kingdom", "Italy", "France", "China",
                                                    "United Kingdom", "United Kingdom", "Germany", "Russia", "United Kingdom",
                                                    "United Kingdom", "China", "China", "United Kingdom", "United Kingdom",
                                                    "China", "Germany", "Malaysia", "Germany", "Malaysia", "United States",
                                                    "China", "United States", "Malaysia", "United Kingdom", "United Kingdom",
                                                    "China", "China", "United States", "United States", "France", "Japan",
                                                    "United Kingdom", "Japan", "United States", "China", "China",
                                                    "United States", "United States", "China", "France", "China", "Malaysia",
                                                    "Italy", "Italy", "China", "United States", "China", "China", "China",
                                                    "China", "China", "South Korea", "United States", "Malaysia", "China",
                                                    "China", "Malaysia", "China", "United Kingdom", "United States", "Japan",
                                                    "China", "United States", "China", "South Korea", "United Kingdom", "Japan",
                                                    "Malaysia", "Japan", "China", "China", "United Kingdom", "United States",
                                                    "China", "China", "China", "China", "China", "South Korea", "China",
                                                    "Austria", "Italy", "Italy", "United Kingdom", "China", "China",
                                                    "United Kingdom", "Japan", "United States", "United Kingdom", "India",
                                                    "United Kingdom", "Italy", "China", "Japan", "United Kingdom", "Germany",
                                                    "Germany", "China", "China", "Switzerland", "United Kingdom", "Japan",
                                                    "Japan", "United Kingdom", "United Kingdom", "Malaysia", "China", "Japan",
                                                    "China", "Germany", "Malaysia", "France", "Austria", "Sweden",
                                                    "United States", "Germany", "Malaysia", "France", "United Kingdom",
                                                    "China", "Germany", "Sweden", "China", "China", "China", "Germany",
                                                    "South Korea", "United Kingdom", "Japan", "Unknown", "Japan", "India",
                                                    "Malaysia", "United States", "Turkey", "Japan", "China", "United Kingdom",
                                                    "Vietnam", "Germany", "Sweden", "China", "China", "China", "China",
                                                    "China", "China", "China"))

# Show the mapped car brand
print(origin_country)

# Joining the car brand data frames with car brand country of origin mapping data frame

brand2019_origin <- left_join(brand2019, origin_country, by = "brand")

brand2020_origin <- left_join(brand2020, origin_country, by = "brand")

brand2021_origin <- left_join(brand2021, origin_country, by = "brand")

brand2022_origin <- left_join(brand2022, origin_country, by = "brand")

brand2023_origin <- left_join(brand2023, origin_country, by = "brand")

brand2024_origin <- left_join(brand2024, origin_country, by = "brand")

brand2025_origin <- left_join(brand2025, origin_country, by = "brand")

brand2026_origin <- left_join(brand2026, origin_country, by = "brand")

# Checking whether the car brand with country of origin data frames has any NA values

sum(is.na(brand2019_origin))

sum(is.na(brand2020_origin))

sum(is.na(brand2021_origin))

sum(is.na(brand2022_origin))

sum(is.na(brand2023_origin))

sum(is.na(brand2024_origin))

sum(is.na(brand2025_origin))

sum(is.na(brand2026_origin))

# Creating frequency tables for the car brand with country of origin data frames

country2019 <- c(table(brand2019_origin$origin_country))

country2020 <- c(table(brand2020_origin$origin_country))

country2021 <- c(table(brand2021_origin$origin_country))

country2022 <- c(table(brand2022_origin$origin_country))

country2023 <- c(table(brand2023_origin$origin_country))

country2024 <- c(table(brand2024_origin$origin_country))

country2025 <- c(table(brand2025_origin$origin_country))

country2026 <- c(table(brand2026_origin$origin_country))

# Calculating the percentage of car registration for each country of origin from  2019 to 2026

percent2019 <- round(country2019/sum(country2019)*100, 4)

percent2020 <- round(country2020/sum(country2020)*100, 4)

percent2021 <- round(country2021/sum(country2021)*100, 4)

percent2022 <- round(country2022/sum(country2022)*100, 4)

percent2023 <- round(country2023/sum(country2023)*100, 4)

percent2024 <- round(country2024/sum(country2024)*100, 4)

percent2025 <- round(country2025/sum(country2025)*100, 4)

percent2026 <- round(country2026/sum(country2026)*100, 4)

# Plotting the bar chart to show the percentage of car registration by country of origin from 2019 to 2026

par(mar = c(8, 4, 4, 2))

bpCountry2019 <- barplot(percent2019, 
                         names.arg=names(country2019),
                         las = 2,
                         cex.names = 0.8,
                         xlab = "Country of Origin",
                         ylab = "Percentage of Registered Vehicle",
                         ylim = c(0, max(percent2019) * 1.15),
                         main = "Total Vehicle Registered by Country of Origin (January-December 2019)",
                         col=rainbow(length(country2019)))

text(x = bpCountry2019, y = percent2019, labels = paste0(percent2019, "%"), pos = 3, cex = 0.5)

bpCountry2020 <- barplot(percent2020, 
                         names.arg=names(country2020),
                         las = 2,
                         cex.names = 0.8,
                         xlab = "Country of Origin",
                         ylab = "Percentage of Registered Vehicle",
                         ylim = c(0, max(percent2020) * 1.15),
                         main = "Total Vehicle Registered by Country of Origin (January-December 2020)",
                         col=rainbow(length(country2020)))

text(x = bpCountry2020, y = percent2020, labels = paste0(percent2020, "%"), pos = 3, cex = 0.5)

bpCountry2021 <- barplot(percent2021, 
                         names.arg=names(country2021),
                         las = 2,
                         cex.names = 0.8,
                         xlab = "Country of Origin",
                         ylab = "Percentage of Registered Vehicle",
                         ylim = c(0, max(percent2021) * 1.15),
                         main = "Total Vehicle Registered by Country of Origin (January-December 2021)",
                         col=rainbow(length(country2021)))

text(x = bpCountry2021, y = percent2021, labels = paste0(percent2021, "%"), pos = 3, cex = 0.5)

bpCountry2022 <- barplot(percent2022, 
                         names.arg=names(country2022),
                         las = 2,
                         cex.names = 0.8,
                         xlab = "Country of Origin",
                         ylab = "Percentage of Registered Vehicle",
                         ylim = c(0, max(percent2022) * 1.15),
                         main = "Total Vehicle Registered by Country of Origin (January-December 2022)",
                         col=rainbow(length(country2022)))

text(x = bpCountry2022, y = percent2022, labels = paste0(percent2022, "%"), pos = 3, cex = 0.5)

bpCountry2023 <- barplot(percent2023, 
                         names.arg=names(country2023),
                         las = 2,
                         cex.names = 0.8,
                         xlab = "Country of Origin",
                         ylab = "Percentage of Registered Vehicle",
                         ylim = c(0, max(percent2023) * 1.15),
                         main = "Total Vehicle Registered by Country of Origin (January-December 2023)",
                         col=rainbow(length(country2023)))

text(x = bpCountry2023, y = percent2023, labels = paste0(percent2023, "%"), pos = 3, cex = 0.5)

bpCountry2024 <- barplot(percent2024, 
                         names.arg=names(country2024),
                         las = 2,
                         cex.names = 0.8,
                         xlab = "Country of Origin",
                         ylab = "Percentage of Registered Vehicle",
                         ylim = c(0, max(percent2024) * 1.15),
                         main = "Total Vehicle Registered by Country of Origin (January-December 2024)",
                         col=rainbow(length(country2024)))

text(x = bpCountry2024, y = percent2024, labels = paste0(percent2024, "%"), pos = 3, cex = 0.5)


bpCountry2025 <- barplot(percent2025, 
                         names.arg=names(country2025),
                         las = 2,
                         cex.names = 0.8,
                         xlab = "Country of Origin",
                         ylab = "Percentage of Registered Vehicle",
                         ylim = c(0, max(percent2025) * 1.15),
                         main = "Total Vehicle Registered by Country of Origin (January-December 2025)",
                         col=rainbow(length(country2025)))

text(x = bpCountry2025, y = percent2025, labels = paste0(percent2025, "%"), pos = 3, cex = 0.5)


bpCountry2026 <- barplot(percent2026, 
                         names.arg=names(country2026),
                         las = 2,
                         cex.names = 0.8,
                         xlab = "Country of Origin",
                         ylab = "Percentage of Registered Vehicle",
                         ylim = c(0, max(percent2026) * 1.15),
                         main = "Total Vehicle Registered by Country of Origin (January-October 2026)",
                         col=rainbow(length(country2026)))

text(x = bpCountry2026, y = percent2026, labels = paste0(percent2026, "%"), pos = 3, cex = 0.5)

# Temporary data frames to store country alongside the percentage of car registering originating from the country for 2019 and 2026

temp2019 <- data.frame(
  country = names(percent2019),
  percent_2019 = as.numeric(percent2019)
)

temp2026 <- data.frame(
  country = names(percent2026),
  percent_2026 = as.numeric(percent2026)
)

# Calculate the change from 2019 to 2026

change_2019_2026 <- full_join(temp2019, temp2026, by = "country") %>%
  replace_na(list(percent_2019 = 0, percent_2026 = 0)) %>%
  mutate(
    percent_change = round(percent_2026 - percent_2019, 4)
  ) %>%
  arrange((desc(percent_change)))

print(change_2019_2026)

# Determine which country has the largest gain and steep decline from 2019 to 2026

largest_gain <- max(change_2019_2026$percent_change)

steep_decline <- min(change_2019_2026$percent_change)

print(paste("Country with the largest percentage gain in the 2019 to 2026 period:", change_2019_2026$country[change_2019_2026$percent_change==largest_gain], ";",
            "Change:", largest_gain, "percentage points."))

print(paste("Country with steep decline in the 2019 to 2026 period: ", change_2019_2026$country[change_2019_2026$percent_change==steep_decline], ";",
            "Change:", steep_decline, "percentage points."))
