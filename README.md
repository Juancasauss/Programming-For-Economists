# Programming for Economists (IE University)

R projects from the Programming for Economists course.

## 1. Suez Canal blockage and vehicle imports into Turkey
Folder: `suez-canal-turkey-imports/`

**Research question:** How significantly were vehicle imports into Turkey affected by the March 2021 Suez Canal blockage?

- **Data:** `Dataset_EVDS.Rdata` (object `EVDS`): monthly vehicle imports into Turkey by country of origin, Jan 2020 – Dec 2021, from the Central Bank of the Republic of Turkey's EVDS database.
- **Method:** each month, the cross-country standard deviation of the monthly percentage change in imports, for all origin countries vs. a group of Middle East / North Africa origin countries, plotted over time.
- **Run:** open `Script_Suez.R`, set the working directory to this folder, then run the script.

## 2. The World Economic Outlook Challenge: government debt by continent
Folder: `weo-government-debt/`
Group 8: Diogo Motta, Josef Rupp, Juan Casaus, Mohamed Anas Alali, Mostafa Elkadi

**Research question:** How does net government debt (% of GDP) vary by continent over time?

- **Data:** `Economic Outlook.dta`: IMF World Economic Outlook, 1980–2028 (variable `GGXWDN_NGDP`), plus `WEO_Country-Continent_Mapping__Complete_.csv` (ISO3 code → continent).
- **Output:** continent-level time series of net debt, the highest-debt country in each continent, and choropleth world maps.
- **Run:** open `Group_8_Final_Project.R`, set the working directory to this folder, then run the script. Packages: `foreign`, `dplyr`, `tidyverse`, `ggplot2`, `moments`, `sf`, `rnaturalearth`, `rnaturalearthdata`, `viridis`.

![Net government debt by continent](weo-government-debt/images/debt_by_continent.png)

The simple average counts every country equally. The weighted version gives bigger economies more weight (weight = share of world GDP at PPP, `PPPSH`), so it approximates each continent's total net debt over its total GDP:

![Net government debt by continent, weighted by GDP](weo-government-debt/images/debt_by_continent_weighted.png)

![Net government debt by country, 2028 (IMF projection). Grey: no net-debt data](weo-government-debt/images/debt_map_2028.png)
