# Load necessary libraries
library(ggplot2)
library(dplyr)
library(tidyr)


# Load in Data and Process for Analysis
#-------------------------------------------------------------------------------

latemen<- read.csv("Deaths by IMD 2001-2022 men.csv", skip=4)
latewomen<- read.csv("Deaths by IMD 2001-2022 women.csv", skip=4)

colnames(latewomen) <- c("Source", "ICD10", "Age", "2001", "2002", "2003", "2004", "2005", "2006", "2007", "2008", "2009", "2010","2011", "2012", "2013", "2014", "2015", "2016", "2017", "2018", "2019", "2020", "2021","2022")
colnames(latemen) <- c("Source", "ICD10", "Age", "2001", "2002", "2003", "2004", "2005", "2006", "2007", "2008", "2009", "2010","2011", "2012", "2013", "2014", "2015", "2016", "2017", "2018", "2019", "2020", "2021","2022")

longdataw<- latewomen %>% 
 pivot_longer(cols = starts_with("20"),names_to = "Year",values_to = "Deaths")
summaryw<- longdataw %>% 
  group_by(Source, Age, Year) %>% 
  summarise(Totaldeaths=sum(Deaths, na.rm=TRUE), .groups="drop")

summaryw<- summaryw %>% 
  filter(as.numeric(Age)>=50)

longdatam<- latemen %>% 
  pivot_longer(cols = starts_with("20"),names_to = "Year",values_to = "Deaths")
summarym<- longdatam %>% 
  group_by(Source, Age, Year) %>% 
  summarise(Totaldeaths=sum(Deaths, na.rm=TRUE), .groups="drop")

summarym<- summarym %>% 
  filter(as.numeric(Age)>=50)
#----------------------------------------------------------------------------------

# Load population data & combine --------------------------------------------------
popdata<- read.csv("populationbyageimdengland20012017.csv", skip=11)
popdata_male<- popdata %>% 
 filter(X.1<2)
popdata_female<- popdata %>% 
 filter(X.1>1)
popdata_female<- popdata_female %>% 
 filter(as.numeric(X.2)>= 50)
popdata_female <- popdata_female[, -c(2, 6)]
popdata_male<- popdata_male %>% 
 filter(as.numeric(X.2)>=50)
popdata_male <- popdata_male[, -c(2, 6)]
popdata_male <- popdata_male %>%
 rename(Age = X.2, Year = X, Source = X.3, Population= X.4)
 popdata_female <- popdata_female %>%
  rename(Age = X.2, Year = X, Source = X.3, Population= X.4)
 
 pop2018 <- read.csv("deathspopsimdengwal2018.csv", skip=1)
 colnames(pop2018) <- as.character(unlist(pop2018[1, ]))
 pop2018 <- pop2018[-1, ]
 male2018<- pop2018[1:11, c(2, 52:93)]
 female2018<- pop2018[c(1, 13:22), c(2, 53:92)]
 female2018<- female2018 %>% 
   rename(Source=1) %>% 
   pivot_longer( cols=-Source, names_to="Age", values_to="Population") %>% 
   mutate(Year=2018)
 male2018<- male2018 %>% 
   rename(Source=1) %>% 
   pivot_longer( cols=-Source, names_to="Age", values_to="Population") %>% 
   mutate(Year=2018)
 
 pop2019<- read.csv("2019population.csv", skip=2)
 
 colnames(pop2019) <- as.character(unlist(pop2019[1, ]))
 pop2019 <- pop2019[-1, ]
 male2019<- pop2019[1:11, c(2, 53:93)]
 female2019<- pop2019[c(1, 13:22), c(2, 53:92)]
 female2019<- female2019 %>% 
   rename(Source=1) %>% 
   pivot_longer( cols=-Source, names_to="Age", values_to="Population") %>% 
   mutate(Year=2019)
 male2019<- male2019 %>% 
   rename(Source=1) %>% 
   pivot_longer( cols=-Source, names_to="Age", values_to="Population") %>% 
   mutate(Year=2019)
 
 popdata_female<- rbind(female2018,popdata_female,female2019)
 popdata_male<- rbind(male2018,popdata_male, male2019)

summarym <- summarym %>%
   mutate(Age = as.numeric(Age),Age = ifelse(Age >= 90, "90+", Age)) %>%
   group_by(Year, Source, Age) %>%
   summarise(Totaldeaths = sum(as.numeric(Totaldeaths)), .groups = "drop")
summaryw <- summaryw %>%
   mutate(Age = as.numeric(Age),Age = ifelse(Age >= 90, "90+", Age)) %>%
   group_by(Year, Source, Age) %>%
      summarise(Totaldeaths = sum(as.numeric(Totaldeaths)), .groups = "drop")
summaryw <- summaryw %>%
  filter(Year <= 2019, Age<90)
summarym<- summarym %>% 
  filter(Year <= 2019, Age<90)


merged_female<- summaryw %>%  left_join(popdata_female, by=c("Age", "Year", "Source"))
merged_male<- summarym %>%  left_join(popdata_male, by=c("Age", "Year", "Source"))
# --------------------------------------------------------------------------------

# Calculate Death Rates ----------------------------------------------------------

merged_female <- merged_female %>%
  mutate(
    Population = gsub(",", "", Population),
    Population = as.numeric(Population)
  )
merged_female<- merged_female %>%  mutate(Totaldeaths=as.numeric(Totaldeaths), Population=as.numeric(Population),
                                     deathrate= Totaldeaths/Population*1000)

merged_male <- merged_male %>%
  mutate(
    Population = gsub(",", "", Population),
    Population = as.numeric(Population)
  )
merged_male<- merged_male %>%  mutate(Totaldeaths=as.numeric(Totaldeaths), Population=as.numeric(Population),
                                          deathrate= Totaldeaths/Population*1000)
#---------------------------------------------------------------------------------

#Plot illustrative figures for different ages ------------------------------------

merged_female %>%
  filter(as.numeric(Age) == 62) %>%
  ggplot(aes(x = Year, y = log(deathrate), color = as.factor(Source), group = Source)) +
  geom_line(size = 0.5) +
  labs(
    title = "Death Rate for Females Aged 62 by IMD Decile Over Time",
    x = "Year",
    y = "log(Death Rate per 1000)",
    color = "IMD Decile"
  ) 

merged_male %>%
  filter(as.numeric(Age) == 62) %>%
  ggplot(aes(x = Year, y = log(deathrate), color = as.factor(Source), group = Source)) +
  geom_line(size = 0.5) +
  labs(
    title = "Death Rate for Males Aged 62 by IMD Decile Over Time",
    x = "Year",
    y = "log(Death Rate per 1000)",
    color = "IMD Decile"
  )

merged_female %>%
  filter(as.numeric(Age) == 82) %>%
  ggplot(aes(x = Year, y = log(deathrate), color = as.factor(Source), group = Source)) +
  geom_line(size = 0.5) +
  labs(
    title = "Death Rate for Females Aged 82 by IMD Decile Over Time",
    x = "Year",
    y = "log(Death Rate per 1000)",
    color = "IMD Decile"
  )

merged_male %>%
  filter(as.numeric(Age) == 82) %>%
  ggplot(aes(x = Year, y = log(deathrate), color = as.factor(Source), group = Source)) +
  geom_line(size = 0.5) +
  labs(
    title = "Death Rate for Males Aged 82 by IMD Decile Over Time",
    x = "Year",
    y = "log(Death Rate per 1000)",
    color = "IMD Decile"
  )
esp<- read.csv("esp.csv")
importantesp<- dplyr::select(esp, Age, Weights)
#---------------------------------------------------------------------------------

# Calculate and plot ASMR --------------------------------------------------------
asmr_women <- merged_female %>%
  left_join(importantesp, by = "Age") %>%
  mutate(weightedrate = deathrate/10000 * Weights)
asmr_summary <- asmr_women %>%
   group_by(Year, Source) %>%
   summarise(
   asmr = sum(weightedrate) / sum(Weights),
     .groups = "drop") %>%
 mutate(asmr_per_100k = asmr * 100000)

ggplot(asmr_summary, aes(x = Year, y = log(asmr_per_100k), color = factor(Source), group = Source)) +
   geom_line(size = 1) +
labs(
  title = "Women by IMD Decile Over Time",
  x = "Year",
  y = "log(ASMR)",
  color = "IMD Decile"
)


asmr_men <- merged_male %>%
  left_join(importantesp, by = "Age") %>%
  mutate(weightedrate = deathrate/10000 * Weights)
asmr_summarymen <- asmr_men %>%
  group_by(Year, Source) %>%
  summarise(
    asmr = sum(weightedrate) / sum(Weights),
    .groups = "drop") %>%
  mutate(asmr_per_100k = asmr * 100000)

ggplot(asmr_summarymen, aes(x = Year, y = log(asmr_per_100k), color = factor(Source), group = Source)) +
  geom_line(size = 1) +
  labs(title = "Men by IMD Decile Over Time", x = "Year", y = "log(ASMR)", 
       color = "IMD Decile")

#---------------------------------------------------------------------------------