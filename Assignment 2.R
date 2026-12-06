setwd("C:/Users/usedr/Documents/Year 3 Sem 1/CPC351/Assignment 2")

library(dplyr)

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