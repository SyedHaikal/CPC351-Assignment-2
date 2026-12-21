setwd("C:/Users/usedr/Documents/Year 3 Sem 1/CPC351/Assignment 2")

library(dplyr)
library(tidyr)

data2019 <- read.table("cars_2019.csv", header = TRUE, sep=",")
data2020 <- read.table("cars_2020.csv", header = TRUE, sep=",")
data2021 <- read.table("cars_2021.csv", header = TRUE, sep=",")
data2022 <- read.table("cars_2022.csv", header = TRUE, sep=",")
data2023 <- read.table("cars_2023.csv", header = TRUE, sep=",")
data2024 <- read.table("cars_2024.csv", header = TRUE, sep=",")
data2025 <- read.table("cars_2025.csv", header = TRUE, sep=",")
data2026 <- read.table("cars_2026.csv", header = TRUE, sep=",")
summary(data2019)
summary(data2020)
summary(data2021)
summary(data2022)
summary(data2023)
summary(data2024)
summary(data2025)
summary(data2026)

# Question 1--------------------------------------------------------------------
unique(data2019$state)
table(data2019$state)
as.numeric(table(data2019$state))

par(mar = c(5, 7, 4, 2))

states2019 <- c(table(data2019$state))
states2019 <- sort(states2019)

bp <- barplot(states2019, horiz=TRUE, 
              xlab="Total Count",
              main="Registered Vehicles by States/Rakan Niaga in 2019",
              las=1,
              cex.names=0.8,
              col=rainbow(length(states2019)),
              xlim = c(0, max(states2019) * 1.15)
              )

text(x = states2019,
     y = bp,
     labels = states2019,
     pos = 4,
     cex = 0.8)

states2020 <- c(table(data2020$state))
states2020 <- sort(states2020)

bp2 <- barplot(states2020, horiz=TRUE, 
              xlab="Total Count",
              main="Registered Vehicles by States/Rakan Niaga in 2020",
              las=1,
              cex.names=0.8,
              col=rainbow(length(states2020)),
              xlim = c(0, max(states2020) * 1.15)
)

text(x = states2020,
     y = bp2,
     labels = states2020,
     pos = 4,
     cex = 0.8)

states2021 <- c(table(data2021$state))
states2021 <- sort(states2021)

bp3 <- barplot(states2021, horiz=TRUE, 
               xlab="Total Count",
               main="Registered Vehicles by States/Rakan Niaga in 2021",
               las=1,
               cex.names=0.8,
               col=rainbow(length(states2021)),
               xlim = c(0, max(states2021) * 1.15)
)

text(x = states2021,
     y = bp3,
     labels = states2021,
     pos = 4,
     cex = 0.8)

states2022 <- c(table(data2022$state))
states2022 <- sort(states2022)

bp4 <- barplot(states2022, horiz=TRUE, 
               xlab="Total Count",
               main="Registered Vehicles by States/Rakan Niaga in 2022",
               las=1,
               cex.names=0.8,
               col=rainbow(length(states2022)),
               xlim = c(0, max(states2022) * 1.15)
)

text(x = states2022,
     y = bp4,
     labels = states2022,
     pos = 4,
     cex = 0.8)

states2023 <- c(table(data2023$state))
states2023 <- sort(states2023)

bp5 <- barplot(states2023, horiz=TRUE, 
               xlab="Total Count",
               main="Registered Vehicles by States/Rakan Niaga in 2023",
               las=1,
               cex.names=0.8,
               col=rainbow(length(states2023)),
               xlim = c(0, max(states2023) * 1.15)
)

text(x = states2023,
     y = bp5,
     labels = states2023,
     pos = 4,
     cex = 0.8)

states2024 <- c(table(data2024$state))
states2024 <- sort(states2024)

bp6 <- barplot(states2024, horiz=TRUE, 
               xlab="Total Count",
               main="Registered Vehicles by States/Rakan Niaga in 2024",
               las=1,
               cex.names=0.8,
               col=rainbow(length(states2024)),
               xlim = c(0, max(states2024) * 1.15)
)

text(x = states2024,
     y = bp6,
     labels = states2024,
     pos = 4,
     cex = 0.8)

states2025 <- c(table(data2025$state))
states2025 <- sort(states2025)

bp7 <- barplot(states2025, horiz=TRUE, 
               xlab="Total Count",
               main="Registered Vehicles by States/Rakan Niaga in 2025",
               las=1,
               cex.names=0.8,
               col=rainbow(length(states2025)),
               xlim = c(0, max(states2025) * 1.15)
)

text(x = states2025,
     y = bp7,
     labels = states2025,
     pos = 4,
     cex = 0.8)

states2026 <- c(table(data2026$state))
states2026 <- sort(states2026)

bp8 <- barplot(states2026, horiz=TRUE, 
               xlab="Total Count",
               main="Registered Vehicles by States/Rakan Niaga in 2026",
               las=1,
               cex.names=0.8,
               col=rainbow(length(states2026)),
               xlim = c(0, max(states2026) * 1.15)
)

text(x = states2026,
     y = bp8,
     labels = states2026,
     pos = 4,
     cex = 0.8)

# Question 2--------------------------------------------------------------------
penangBrand2019 <- table(data2019$maker[data2019$state=="Pulau Pinang"])
penangBrand2019 <- sort(penangBrand2019, decreasing=TRUE)
penangBrand2019 <- head(penangBrand2019, 5)

print(penangBrand2019)
label1 <- paste0("  ", names(penangBrand2019), "\n", penangBrand2019, "  ")
pie(penangBrand2019, labels = label1, radius = 0.9,
    main="Top 5 Brand Registered in Penang by 2019")

penangBrand2020 <- table(data2020$maker[data2020$state=="Pulau Pinang"])
penangBrand2020 <- sort(penangBrand2020, decreasing=TRUE)
penangBrand2020 <- head(penangBrand2020, 5)

print(penangBrand2020)
label2 <- paste0("  ", names(penangBrand2020), "\n", penangBrand2020, "  ")
pie(penangBrand2020, labels = label2, radius = 0.9,
    main="Top 5 Brand Registered in Penang by 2020")

penangBrand2021 <- table(data2021$maker[data2021$state=="Pulau Pinang"])
penangBrand2021 <- sort(penangBrand2021, decreasing=TRUE)
penangBrand2021 <- head(penangBrand2021, 5)

print(penangBrand2021)
label3 <- paste0("  ", names(penangBrand2021), "\n", penangBrand2021, "  ")
pie(penangBrand2021, labels = label3, radius = 0.9,
    main="Top 5 Brand Registered in Penang by 2021")

# Question 3--------------------------------------------------------------------
regionColor <- rbind(data2019[data2019$state != "Rakan Niaga",], 
                     data2019[data2019$state != "Rakan Niaga",],
                     data2020[data2020$state != "Rakan Niaga",],
                     data2021[data2021$state != "Rakan Niaga",],
                     data2022[data2022$state != "Rakan Niaga",],
                     data2023[data2023$state != "Rakan Niaga",],
                     data2024[data2024$state != "Rakan Niaga",],
                     data2025[data2025$state != "Rakan Niaga",],
                     data2026[data2026$state != "Rakan Niaga",])

region_mapping <- data.frame(state = c("Pulau Pinang", "Perlis", "Kedah", "Perak",
                                       "Selangor", "W.P. Kuala Lumpur", "W.P. Putrajaya",
                                       "Negeri Sembilan", "Pahang", "Terengganu", "Kelantan",
                                       "Melaka", "Johor", "Sabah", "Sarawak", "W.P. Labuan"),
                             region = c("Northern Peninsular", "Northern Peninsular", 
                                        "Northern Peninsular", "Northern Peninsular", 
                                        "Central Peninsular", "Central Peninsular", 
                                        "Central Peninsular", "Central Peninsular", 
                                        "East Coast", "East Coast", "East Coast", 
                                        "Southern Peninsular", "Southern Peninsular", 
                                        "East Malaysia", "East Malaysia", "East Malaysia"))
regionColor <- left_join(regionColor, region_mapping, by = "state")

northColour <- table(regionColor$colour[regionColor$region=="Northern Peninsular"])
northColour <- sort(northColour, decreasing=TRUE)
print(northColour)

centralColour <- table(regionColor$colour[regionColor$region=="Central Peninsular"])
centralColour <- sort(centralColour, decreasing=TRUE)
print(centralColour)

eastCoastColour <- table(regionColor$colour[regionColor$region=="East Coast"])
eastCoastColour <- sort(eastCoastColour, decreasing=TRUE)
print(eastCoastColour)

southColour <- table(regionColor$colour[regionColor$region=="Southern Peninsular"])
southColour <- sort(southColour, decreasing=TRUE)
print(southColour)

eastColour <- table(regionColor$colour[regionColor$region=="East Malaysia"])
eastColour <- sort(eastColour, decreasing=TRUE)
print(eastColour)

# Question 5--------------------------------------------------------------------

brand2019 <- data.frame(brand = c(tolower(data2019$maker)))

brand2020 <- data.frame(brand = c(tolower(data2020$maker)))

brand2021 <- data.frame(brand = c(tolower(data2021$maker)))

brand2022 <- data.frame(brand = c(tolower(data2022$maker)))

brand2023 <- data.frame(brand = c(tolower(data2023$maker)))

brand2024 <- data.frame(brand = c(tolower(data2024$maker)))

brand2025 <- data.frame(brand = c(tolower(data2025$maker)))

brand2026 <- data.frame(brand = c(tolower(data2026$maker)))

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
                             country_of_origin = c ("Italy", "Japan", "United Kingdom", "Italy", "France", "China",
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

brand2019_origin <- left_join(brand2019, origin_country, by = "brand")

brand2020_origin <- left_join(brand2020, origin_country, by = "brand")

brand2021_origin <- left_join(brand2021, origin_country, by = "brand")

brand2022_origin <- left_join(brand2022, origin_country, by = "brand")

brand2023_origin <- left_join(brand2023, origin_country, by = "brand")

brand2024_origin <- left_join(brand2024, origin_country, by = "brand")

brand2025_origin <- left_join(brand2025, origin_country, by = "brand")

brand2026_origin <- left_join(brand2026, origin_country, by = "brand")

country2019 <- c(table(brand2019_origin$country_of_origin))

country2020 <- c(table(brand2020_origin$country_of_origin))

country2021 <- c(table(brand2021_origin$country_of_origin))

country2022 <- c(table(brand2022_origin$country_of_origin))

country2023 <- c(table(brand2023_origin$country_of_origin))

country2024 <- c(table(brand2024_origin$country_of_origin))

country2025 <- c(table(brand2025_origin$country_of_origin))

country2026 <- c(table(brand2026_origin$country_of_origin))

percent2019 <- round(country2019/sum(country2019)*100, 4)

percent2020 <- round(country2020/sum(country2020)*100, 4)

percent2021 <- round(country2021/sum(country2021)*100, 4)

percent2022 <- round(country2022/sum(country2022)*100, 4)

percent2023 <- round(country2023/sum(country2023)*100, 4)

percent2024 <- round(country2024/sum(country2024)*100, 4)

percent2025 <- round(country2025/sum(country2025)*100, 4)

percent2026 <- round(country2026/sum(country2026)*100, 4)

par(mar = c(8, 4, 4, 2))

bpCountry2019 <- barplot(percent2019, 
                         names.arg=names(country2019),
                         las = 2,
                         cex.names = 0.8,
                         xlab = "Country of Origin",
                         ylab = "Percentage of Registered Vehicle",
                         ylim = c(0, max(percent2019) * 1.15),
                         main = "Total Vehicle Registered by Country of Origin in 2019",
                         col=rainbow(length(country2019)))

text(x = bpCountry2019, y = percent2019, labels = paste0(percent2019, "%"), pos = 3, cex = 0.5)

bpCountry2020 <- barplot(percent2020, 
                         names.arg=names(country2020),
                         las = 2,
                         cex.names = 0.8,
                         xlab = "Country of Origin",
                         ylab = "Percentage of Registered Vehicle",
                         ylim = c(0, max(percent2020) * 1.15),
                         main = "Total Vehicle Registered by Country of Origin in 2020",
                         col=rainbow(length(country2020)))

text(x = bpCountry2020, y = percent2020, labels = paste0(percent2020, "%"), pos = 3, cex = 0.5)

bpCountry2021 <- barplot(percent2021, 
                         names.arg=names(country2021),
                         las = 2,
                         cex.names = 0.8,
                         xlab = "Country of Origin",
                         ylab = "Percentage of Registered Vehicle",
                         ylim = c(0, max(percent2021) * 1.15),
                         main = "Total Vehicle Registered by Country of Origin in 2021",
                         col=rainbow(length(country2021)))

text(x = bpCountry2021, y = percent2021, labels = paste0(percent2021, "%"), pos = 3, cex = 0.5)

bpCountry2022 <- barplot(percent2022, 
                         names.arg=names(country2022),
                         las = 2,
                         cex.names = 0.8,
                         xlab = "Country of Origin",
                         ylab = "Percentage of Registered Vehicle",
                         ylim = c(0, max(percent2022) * 1.15),
                         main = "Total Vehicle Registered by Country of Origin in 2022",
                         col=rainbow(length(country2022)))

text(x = bpCountry2022, y = percent2022, labels = paste0(percent2022, "%"), pos = 3, cex = 0.5)

bpCountry2023 <- barplot(percent2023, 
                         names.arg=names(country2023),
                         las = 2,
                         cex.names = 0.8,
                         xlab = "Country of Origin",
                         ylab = "Percentage of Registered Vehicle",
                         ylim = c(0, max(percent2023) * 1.15),
                         main = "Total Vehicle Registered by Country of Origin in 2023",
                         col=rainbow(length(country2023)))

text(x = bpCountry2023, y = percent2023, labels = paste0(percent2023, "%"), pos = 3, cex = 0.5)

bpCountry2024 <- barplot(percent2024, 
                         names.arg=names(country2024),
                         las = 2,
                         cex.names = 0.8,
                         xlab = "Country of Origin",
                         ylab = "Percentage of Registered Vehicle",
                         ylim = c(0, max(percent2024) * 1.15),
                         main = "Total Vehicle Registered by Country of Origin in 2024",
                         col=rainbow(length(country2024)))

text(x = bpCountry2024, y = percent2024, labels = paste0(percent2024, "%"), pos = 3, cex = 0.5)


bpCountry2025 <- barplot(percent2025, 
                         names.arg=names(country2025),
                         las = 2,
                         cex.names = 0.8,
                         xlab = "Country of Origin",
                         ylab = "Percentage of Registered Vehicle",
                         ylim = c(0, max(percent2025) * 1.15),
                         main = "Total Vehicle Registered by Country of Origin in 2025",
                         col=rainbow(length(country2025)))

text(x = bpCountry2025, y = percent2025, labels = paste0(percent2025, "%"), pos = 3, cex = 0.5)


bpCountry2026 <- barplot(percent2026, 
                         names.arg=names(country2026),
                         las = 2,
                         cex.names = 0.8,
                         xlab = "Country of Origin",
                         ylab = "Percentage of Registered Vehicle",
                         ylim = c(0, max(percent2026) * 1.15),
                         main = "Total Vehicle Registered by Country of Origin in 2026",
                         col=rainbow(length(country2026)))

text(x = bpCountry2026, y = percent2026, labels = paste0(percent2026, "%"), pos = 3, cex = 0.5)

temp2019 <- data.frame(
  country = names(percent2019),
  percent_2019 = as.numeric(percent2019)
)

temp2026 <- data.frame(
  country = names(percent2026),
  percent_2026 = as.numeric(percent2026)
)

change_2019_2026 <- full_join(temp2019, temp2026, by = "country") %>%
  replace_na(list(percent_2019 = 0, percent_2026 = 0)) %>%
  mutate(
    percent_change = round(percent_2026 - percent_2019, 4)
  ) %>%
  arrange((desc(percent_change)))

largest_gain <- max(change_2019_2026$percent_change)

steep_decline <- min(change_2019_2026$percent_change)

print(paste("Country with the largest percentage gain in the 2019 to 2026 period: ", change_2019_2026$country[change_2019_2026$percent_change==largest_gain]))

print(paste("Country with steep decline in the 2019 to 2026 period: ", change_2019_2026$country[change_2019_2026$percent_change==steep_decline]))