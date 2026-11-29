# The World Economic Outlook Challenge
# Group 8: Diogo Motta, Josef Rupp, Juan Casaus, Mohamed Anas Alali, Mostafa Elkadi
# RQ: How does government debt as a % of GDP vary by continent over time?
# •	GGXWDN_NGDP – Net government debt as % of GDP

library(foreign)
library(dplyr)
library(moments)
library(utils)
library(ggplot2)
library(tidyverse)
library(tidyr)

WEO <- read.dta("Economic Outlook.dta")
dir.create("images", showWarnings = FALSE) # the charts are saved here as PNG files
country_continent <- read.csv("WEO_Country-Continent_Mapping__Complete_.csv") # made with ChatGPT, iso3 -> continent database
WEO <- left_join(WEO, select(country_continent, iso3, continent_name), by = c("ISO" = "iso3")) # adding continents to WEO database
View(WEO)

#select(country_continent, iso3, continent_name) creates a new dataframe with two columns, iso3 and continent_nam. Then we join WEo to this dataset by ISO and iso3, renaming iso3 by ISO.
str(WEO)
names(WEO)
ncol(WEO)
nrow(WEO)
summary(WEO)
attributes(WEO)
View(WEO)

GGXWDN_NGDP_bycontinent <- summarise(group_by(WEO, Year, continent_name), mean(GGXWDN_NGDP, na.rm = TRUE))
View(GGXWDN_NGDP_bycontinent)
colnames(GGXWDN_NGDP_bycontinent) <- c("year", "continent_name", "mean_netdebt_percGDP")

africa <- filter(GGXWDN_NGDP_bycontinent, continent_name == "Africa")
asia <- filter(GGXWDN_NGDP_bycontinent, continent_name == "Asia")
europe <- filter(GGXWDN_NGDP_bycontinent, continent_name == "Europe")
north_america <- filter(GGXWDN_NGDP_bycontinent, continent_name == "North America")
oceania <- filter(GGXWDN_NGDP_bycontinent, continent_name == "Oceania")
south_america <- filter(GGXWDN_NGDP_bycontinent, continent_name == "South America")

p_simple <- ggplot(GGXWDN_NGDP_bycontinent, aes(x = year, y = mean_netdebt_percGDP, color = continent_name)) +
  geom_line(size = 1) +
  labs(title = "Government Net Debt (% of GDP) by Continent",
       x = "Year",
       y = "Net Debt (% of GDP)",
       color = "Continent") +
  theme_bw()
p_simple
ggsave("images/debt_by_continent.png", p_simple, width = 10, height = 5.625, dpi = 160)

#----------------------------------------
# Same chart, weighted by country size (teacher's feedback)
# The simple mean counts every country the same (Fiji = Australia). Here bigger economies count more:
# weighted mean = sum(weight * debt) / sum(weight)
# Weight = PPPSH (country's share of world GDP, PPP). NGDPD (GDP in USD) is missing for the largest economies
# in this dataset (USA, Japan, Germany...), while PPPSH is available for every country with net debt data.
GGXWDN_NGDP_weighted <- WEO %>%
  filter(!is.na(GGXWDN_NGDP), !is.na(PPPSH), !is.na(continent_name)) %>%
  group_by(Year, continent_name) %>%
  summarise(weighted_netdebt_percGDP = weighted.mean(GGXWDN_NGDP, w = PPPSH), .groups = "drop")
View(GGXWDN_NGDP_weighted)

p_weighted <- ggplot(GGXWDN_NGDP_weighted, aes(x = Year, y = weighted_netdebt_percGDP, color = continent_name)) +
  geom_line(linewidth = 1) +
  labs(title = "Government Net Debt (% of GDP) by Continent, weighted by GDP",
       subtitle = "Each country weighted by its share of world GDP (PPP)",
       x = "Year",
       y = "Net Debt (% of GDP)",
       color = "Continent") +
  theme_bw()
p_weighted
ggsave("images/debt_by_continent_weighted.png", p_weighted, width = 10, height = 5.625, dpi = 160)
#----------------------------------------
#Trying to get only the countries with highest debt

#Did not work
#highdebtcountries<- WEO1 %>% group_by(continent_name, Country) %>% summarise( debt = max(highestdebt = mean(GGXWDN_NGDP, na.rm = TRUE)),na.rm=TRUE)
#highdebtcountries
#highest<- highdebtcountries %>% group_by(continent_name) %>% filter(debt == max(debt, na.rm=TRUE), na.rm=TRUE)

#Did Work
library(dplyr)

top_debt_countries <- WEO %>%
  filter(Year<= 2023)%>%
  group_by(continent_name, Country) %>%
  summarise(mean_debt = mean(GGXWDN_NGDP, na.rm = TRUE)) %>%
  arrange(desc(mean_debt)) %>%
  group_by(continent_name) %>%
  slice_max(mean_debt, n = 1, with_ties = FALSE) #Asked chatgpt to extract 1 countrny per continent, the one with the highest Debt across years on average.  # one per continent
top_debt_countries


WEO %>%
  count(WEO_Country_Code) %>%
  filter(n > 1)
#196 observations

#---------------------------------------
# Choropleth map: net debt (% of GDP) by country in the latest year of the dataset (2028, IMF projection)
latest_year <- max(WEO$Year, na.rm = TRUE)
debt_latest <- WEO %>%
  filter(Year == latest_year) %>%
  select(ISO, GGXWDN_NGDP, continent_name) %>%
  rename(debt_pct_gdp = GGXWDN_NGDP)

#For all the upcoming codes, we consulted ChatGDP

library(sf)
library(rnaturalearth)
library(rnaturalearthdata)
library(viridis) 

# Load world map (without Antarctica, which has no data)
world <- ne_countries(scale = "medium", returnclass = "sf") %>% filter(continent != "Antarctica")
sf_use_s2(FALSE) # planar geometry, so the continent outlines do not draw stray lines across the map

# Merge map with your WEO data
# iso_a3_eh instead of iso_a3: Natural Earth codes France and Norway as "-99" in iso_a3
world_data <- left_join(world, debt_latest, by = c("iso_a3_eh" = "ISO"))


# Plot the map (we used ChatGDP for the code below)


p_map <- ggplot(data = world_data) +
  geom_sf(aes(fill = debt_pct_gdp), color = "black", size = 0.1) +
  geom_sf(data = world %>% group_by(continent) %>% summarise(), 
          fill = NA, color = "black", size = 0.5) +  # continent outlines
  scale_fill_gradient(
    name = "Net Debt (% GDP)",
    low = "#ffcccc",    # light red
    high = "#990000",   # dark red
    na.value = "lightgrey"
  ) +
  labs(title = paste("Net Government Debt (% of GDP) by Country —", latest_year),
       caption = "Source: IMF World Economic Outlook") +
  theme_minimal() +
  theme(legend.position = "bottom",
        legend.key.width = unit(2, "cm"), # wider colour bar so the labels do not overlap
        plot.title = element_text(size = 14, face = "bold"))
p_map
ggsave(paste0("images/debt_map_", latest_year, ".png"), p_map, width = 10, height = 5.625, dpi = 160)



# •	NGDP_R – Real GDP (constant prices, local currency)
# •	NGDP_RPCH – Real GDP growth rate (%)
# •	NGDP – Nominal GDP (current prices, local currency)
# •	NGDPD – Nominal GDP (current prices, USD)
# •	PPPGDP – GDP based on purchasing power parity (international dollars)
# •	NGDP_D – GDP deflator (price index, measure of inflation)
# •	NGDPRPC – Real GDP per capita (local currency)
# •	NGDPRPPPPC – Real GDP per capita (PPP-adjusted)
# •	NGDPPC – Nominal GDP per capita (local currency)
# •	NGDPDPC – Nominal GDP per capita (USD)
# •	PPPPC – GDP per capita based on PPP (intl. dollars)
# •	PCPI – CPI (average consumer prices over the year)
# •	PCPIPCH – Inflation rate (year-on-year %)
# •	PCPIE – CPI at end of period
# •	PCPIEPCH – End-of-period inflation rate (%)
# •	GGR – Government revenue (local currency)
# •	GGR_NGDP – Government revenue as % of GDP
# •	GGX – Government expenditure (local currency)
# •	GGX_NGDP – Government expenditure as % of GDP
# •	GGXCNL – Net lending/borrowing (local currency)
# •	GGXCNL_NGDP – Net lending/borrowing (% of GDP)
# •	GGSB – Structural balance (adjusted for business cycle, local currency)
# •	GGSB_NPGDP – Structural balance as % of potential GDP
# •	GGXONLB – Primary balance (excludes interest payments, local currency)
# •	GGXONLB_NGDP – Primary balance as % of GDP
# •	GGXWDG – Gross government debt (local currency)
# •	GGXWDG_NGDP – Gross government debt as % of GDP
# •	GGXWDN – Net government debt (local currency)
# •	GGXWDN_NGDP – Net government debt as % of GDP
# •	TM_RPCH – Import volume growth (%)
# •	TMG_RPCH – Import of goods volume growth (%)
# •	TX_RPCH – Export volume growth (%)
# •	TXG_RPCH – Export of goods volume growth (%)
# •	BCA – Current account balance (USD)
# •	BCA_NGDPD – Current account as % of GDP
# •	LUR – Unemployment rate (%)
# •	LE – Employment (millions of persons)
# •	LP – Total population (millions)
# •	NGAP_NPGDP – Output gap (% of potential GDP)
# •	NGDP_FY – GDP based on fiscal year (local currency)
# •	PPPSH – Country’s share of world GDP (PPP-based, %)
# •	PPPEX – Implied PPP exchange rate (local currency per intl. dollar)

