# Make sure every csv file is within the same folder
setwd("C:/Users/usedr/Documents/Year 3 Sem 1/CPC351/Assignment 2 Local")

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
par(mar = c(5, 7, 4, 2))
options(scipen = 999)

# 2019
state2019 <- sort(state_year_tbl[, "2019"])
bp1 <- barplot(state2019, horiz=TRUE, 
              xlab="Total Count",
              main="Registered Vehicles by States/Rakan Niaga in 2019",
              las=1,
              cex.names=0.8,
              col=rainbow(length(state2019)),
              xlim = c(0, max(state2019) * 1.15)
)
text(x = state2019,
     y = bp1,
     labels = state2019,
     pos = 4,
     cex = 0.8)

# 2020
state2020 <- sort(state_year_tbl[, "2020"])
bp2 <- barplot(state2020, horiz=TRUE, 
               xlab="Total Count",
               main="Registered Vehicles by States/Rakan Niaga in 2020",
               las=1,
               cex.names=0.8,
               col=rainbow(length(state2020)),
               xlim = c(0, max(state2020) * 1.15)
)
text(x = state2020,
     y = bp2,
     labels = state2020,
     pos = 4,
     cex = 0.8)

# 2021
state2021 <- sort(state_year_tbl[, "2021"])
bp3 <- barplot(state2021, horiz=TRUE, 
               xlab="Total Count",
               main="Registered Vehicles by States/Rakan Niaga in 2021",
               las=1,
               cex.names=0.8,
               col=rainbow(length(state2021)),
               xlim = c(0, max(state2021) * 1.15)
)
text(x = state2021,
     y = bp3,
     labels = state2021,
     pos = 4,
     cex = 0.8)

# 2022
state2022 <- sort(state_year_tbl[, "2022"])
bp4 <- barplot(state2022, horiz=TRUE, 
               xlab="Total Count",
               main="Registered Vehicles by States/Rakan Niaga in 2022",
               las=1,
               cex.names=0.8,
               col=rainbow(length(state2022)),
               xlim = c(0, max(state2022) * 1.15)
)
text(x = state2022,
     y = bp4,
     labels = state2022,
     pos = 4,
     cex = 0.8)

# 2023
state2023 <- sort(state_year_tbl[, "2023"])
bp5 <- barplot(state2023, horiz=TRUE, 
               xlab="Total Count",
               main="Registered Vehicles by States/Rakan Niaga in 2023",
               las=1,
               cex.names=0.8,
               col=rainbow(length(state2023)),
               xlim = c(0, max(state2023) * 1.15)
)
text(x = state2023,
     y = bp15
     labels = state2023,
     pos = 4,
     cex = 0.8)

# 2024
state2024 <- sort(state_year_tbl[, "2024"])
bp6 <- barplot(state2024, horiz=TRUE, 
               xlab="Total Count",
               main="Registered Vehicles by States/Rakan Niaga in 2024",
               las=1,
               cex.names=0.8,
               col=rainbow(length(state2024)),
               xlim = c(0, max(state2024) * 1.15)
)
text(x = state2024,
     y = bp6,
     labels = state2024,
     pos = 4,
     cex = 0.8)

# 2025
state2025 <- sort(state_year_tbl[, "2025"])
bp7 <- barplot(state2025, horiz=TRUE, 
               xlab="Total Count",
               main="Registered Vehicles by States/Rakan Niaga in 2025",
               las=1,
               cex.names=0.8,
               col=rainbow(length(state2025)),
               xlim = c(0, max(state2025) * 1.15)
)
text(x = state2025,
     y = bp7,
     labels = state2025,
     pos = 4,
     cex = 0.8)

# 2026
state2026 <- sort(state_year_tbl[, "2026"])
bp8 <- barplot(state2026, horiz=TRUE, 
               xlab="Total Count",
               main="Registered Vehicles by States/Rakan Niaga in 2026",
               las=1,
               cex.names=0.8,
               col=rainbow(length(state2026)),
               xlim = c(0, max(state2026) * 1.15)
)
text(x = state2026,
     y = bp8,
     labels = state2026,
     pos = 4,
     cex = 0.8)

# Question 2--------------------------------------------------------------------
# 2019
penangBrand2019 <- table(car_registration$maker[car_registration$state == "Pulau Pinang" & car_registration$year == 2019])
penangBrand2019 <- sort(penangBrand2019, decreasing = TRUE)
penangBrand2019 <- head(penangBrand2019, 5)

print(penangBrand2019)
label1 <- paste0("  ", names(penangBrand2019), "\n", penangBrand2019, "  ")
pie(penangBrand2019, labels = label1, radius = 0.9,
    main = "Top 5 Brand Registered in Penang by 2019")

# 2020
penangBrand2020 <- table(car_registration$maker[car_registration$state == "Pulau Pinang" & car_registration$year == 2020])
penangBrand2020 <- sort(penangBrand2020, decreasing = TRUE)
penangBrand2020 <- head(penangBrand2020, 5)

print(penangBrand2020)
label2 <- paste0("  ", names(penangBrand2020), "\n", penangBrand2020, "  ")
pie(penangBrand2020, labels = label2, radius = 0.9,
    main = "Top 5 Brand Registered in Penang by 2020")

# 2021
penangBrand2021 <- table(car_registration$maker[car_registration$state == "Pulau Pinang" & car_registration$year == 2021])
penangBrand2021 <- sort(penangBrand2021, decreasing = TRUE)
penangBrand2021 <- head(penangBrand2021, 5)

print(penangBrand2021)
label3 <- paste0("  ", names(penangBrand2021), "\n", penangBrand2021, "  ")
pie(penangBrand2021, labels = label3, radius = 0.9,
    main = "Top 5 Brand Registered in Penang by 2021")