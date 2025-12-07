# Setting the directory
setwd("C:/Users/Saswata Dey/Downloads")
getwd()

# Reading the data, Loading the data into a data frame
ghg_df1 <- read.csv("GHG Emission Data.csv",stringsAsFactors = FALSE)
ghg_df1

dput(colnames(ghg_df1))
ghg_df1 <- ghg_df1 %>%
  rename(Emissions = `Emissions..MtCO.e.`)
colnames(ghg_df1)

#Structure of the data
str(ghg_df1)
#Summary of the data
summary(ghg_df1)

#Data Cleaning Methods
# Handling all the types of missing values
#1. Identifying Missing Values
colSums(is.na(ghg_df1))

#2. Checking for duplicates
sum(duplicated(ghg_df1))

#3. Filtering out Outlier
ghg_df1 <- ghg_df1[ghg_df$Emissions >= 0,]

## Analysis
# to understand the distribution structure of the sector, sub-sector and Gas 
table(ghg_df1$Sector)
table(ghg_df1$SubSector)
table(ghg_df1$Gas)

#Total Emissions by all the sectors 
total_emissions <- sum(ghg_df1$Emissions)
total_emissions #These are in Mtco2e (Million tonnes of Co2 equivalent)
#Emissions by each sector individually
Agri_emissions <- sum(ghg_df1$Emissions[ghg_df1$Sector == "Agriculture"])
Agri_emissions

Tra_emissions <- sum(ghg_df1$Emissions[ghg_df1$Sector == "Transport"])
Tra_emissions

En_emissions <- sum(ghg_df1$Emissions[ghg_df1$Sector == "Energy"])
En_emissions

Ind_emissions <- sum(ghg_df1$Emissions[ghg_df1$Sector == "Industry"])
Ind_emissions

waste_emissions <- sum(ghg_df1$Emissions[ghg_df1$Sector == "Waste"])
waste_emissions

#To check the names of the column
names(ghg_df1)

#The percentage of contribution for each sector
ghg_percent1 <- ghg_df1 %>%
  group_by(Sector) %>%
  summarise(total_emissions = sum(Emissions)) %>%
  mutate(Percentage = round((total_emissions / sum(total_emissions)) *100, 2))
ghg_percent1

# A bar graph to show the percentage of sector that contributed the most emission and the least 
barplot(
  ghg_percent1$total_emissions,
  names.arg = ghg_percent1$Sector, col = "red",main = "Total emissions by sector",
  ylab = "Emissions (MtCO2e)",
  las = 2
)
#The pie chart
pie(
  ghg_percent1$total_emissions,
  labels <- paste0(ghg_percent1$Sector, "(", ghg_percent1$Percentage, "%)"),
  col = c("skyblue","steelblue","royal blue","blue", "deep skyblue"),
  main = "Sector wise emissions"
)
#From the above analysis we understand that the Energy sector contributes to the highest emissions 
#throughout 5 years with 106550 Million Tonnes of CO2 equivalent which is almost 50.11% of emissions.

#Analysis 2: To understand the trend of energy emissions over the 5 years between 2020-2024
energy_df1 <- ghg_df1 %>%
  filter(Sector == "Energy")
energy_yearly1 <- energy_df1 %>%
  group_by(Year) %>%
  summarise(total_emissions = sum(Emissions))
energy_yearly1

##The line graph to understand 
ggplot(energy_yearly1, aes(x = Year, y = total_emissions)) +
  geom_line(color = "blue", size = 1.3) +
  geom_point(color = "darkblue", size = 3) +
  geom_text(aes(label = round(total_emissions, 1)),
            vjust = -0.7,      # moves label slightly above the point
            size = 4) +        # text size
  labs(
    title = "Energy Sector Emission Trend (2020–2024)",
    x = "Year",
    y = "Total Emissions (MtCO2e)"
  )

energy_ts <- ts(energy_yearly1$total_emissions, start = 2020, end = 2024, frequency = 1)
energy_ts

# A basic dashboard
install.packages("flexdashboard")
library(flexdashboard)
