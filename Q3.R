library(dplyr)
library(tidyr)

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

car_registration$state <- tolower(as.factor(car_registration$state))

#Take only the state
state_df <- car_registration[car_registration$state != "rakan niaga", ]

#Create new region column
state_df$region <- NA_character_

#naming each row region based on the state
state_df$region[state_df$state %in% c(
  "perlis", "kedah", "pulau pinang", "penang", "perak"
)] <- "Northern"

state_df$region[state_df$state %in% c(
  "selangor", "kuala lumpur", "putrajaya", "negeri sembilan"
)] <- "Central"

state_df$region[state_df$state %in% c(
  "pahang", "terengganu", "kelantan"
)] <- "East Coast"

state_df$region[state_df$state %in% c(
  "melaka", "johor"
)] <- "Southern"

state_df$region[state_df$state %in% c(
  "sarawak", "sabah", "labuan"
)] <- "East Malaysia"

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
        main = "Fav Colour for Central Region",
        xlab = "Colour",
        ylab = "Registration",
        ylim = c(0,max(x$registrations)*1.2),
        col = c("gray90","black", "grey", "#c0c0c0","red", "brown"),
        border = "black")
text(bp, x$registrations, labels = x$registrations, pos = 3)

x<-head(East_Coast, 6)
bp<-barplot(x$registrations, names.arg = x$colour,
            main = "Fav Colour for East Coast Region",
            xlab = "Colour",
            ylab = "Registration",
            ylim = c(0,max(x$registrations)*1.2),
            col = c("gray90","black", "grey","red","#c0c0c0", "blue"),
            border = "black")
text(bp, x$registrations, labels = x$registrations, pos = 3)

x<-head(East_Malaysia, 6)
bp<-barplot(x$registrations, names.arg = x$colour,
            main = "Fav Colour for East Malaysia Region",
            xlab = "Colour",
            ylab = "Registration",
            ylim = c(0,max(x$registrations)*1.2),
            col = c("gray90","black", "#c0c0c0","brown","grey", "red"),
            border = "black")
text(bp, x$registrations, labels = x$registrations, pos = 3)

x<-head(Northern, 6)
bp<-barplot(x$registrations, names.arg = x$colour,
            main = "Fav Colour for Northern Region",
            xlab = "Colour",
            ylab = "Registration",
            ylim = c(0,max(x$registrations)*1.2),
            col = c("gray90","black", "grey","#c0c0c0","red", "blue"),
            border = "black")
text(bp, x$registrations, labels = x$registrations, pos = 3)

x<-head(Southern, 6)
bp<-barplot(x$registrations, names.arg = x$colour,
            main = "Fav Colour for Southern Region",
            xlab = "Colour",
            ylab = "Registration",
            ylim = c(0,max(x$registrations)*1.2),
            col = c("gray90","black", "#c0c0c0","grey","red", "brown"),
            border = "black")
text(bp, x$registrations, labels = x$registrations, pos = 3)

