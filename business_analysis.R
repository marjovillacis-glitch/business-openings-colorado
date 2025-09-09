rm(list = ls())
#STEP #1: SET WORKING DIRECTORY
getwd()
setwd("C:/Users/mjvillacis/Desktop/R_EC_BUSINESSES")


#STEP #2: DOWLOAD LIBRARIES 
library(tidyverse)
library(lubridate)
library(janitor)
library(ggplot2)
library(stringr)


#STEP 3: IMPORT DATASET FRO EXCEL 

businesses <- read_csv("business_entities.csv")

#STEP 4: CHECK OUT THE DATA

glimpse(businesses)
colnames(businesses_raw)

businesses_raw <- businesses #always have a backup of the entire data set, just in case

####CLEAN UP 

# STEP 5 #Clean names to keep consistency and avoid mistakes in the future

businesses_wip <- businesses %>%
  clean_names()

#STEP 6: #Take only the columns that I will use 
businesses_wip <- businesses_wip %>%
  select(any_of(c(
    "entityid", 
    "entityname",
    "principalzipcode",
    "entitystatus",
    "entityformdate")))

#STEP 7: #CLEAN DATES: if we change variables to a date format, it is easier to filtrate per year/month in the future!

 #7.1: identify if there are variables that are "weird"
businesses%>%
  distinct(entityformdate)%>%
  slice_head(n=40)%>%
  pull(entityformdate)%>%
  print()

#7.2: take away spaces and convert blanks into NAs so that we can later use LIBRIDATE

businesses_wip <- businesses_wip%>%
  mutate(
    entityformdate = str_squish (entityformdate), 
    entityformdate = na_if(entityformdate, "")
  )

#7.3: Use ad.Date para convertir 

businesses_wip <- businesses_wip %>%
  mutate (
    entityformdate = as.Date (entityformdate, format = "%m/%d/%Y")
  )

#7.4: zipcodes as character

businesses_wip <- businesses_wip %>%
  mutate(
    principalzipcode = as.character (principalzipcode)
  )

#check how many invalid zip-codes 

businesses_wip %>% count(principalzipcode)


businesses_wip <- businesses_wip %>%
  mutate(
    zipcode_raw = principalzipcode,                       # guardamos original
    zipcode = str_replace_all(principalzipcode, "[^0-9]", ""),  # quitamos todo lo que no sea dígito
    zipcode = str_sub(zipcode, 1, 5),                     # nos quedamos con los primeros 5 dígitos
    zipcode = str_pad(zipcode, 5, pad = "0"),             # completamos con ceros si falta
    zipcode = na_if(zipcode, "00000"),                    # marcamos "00000" como NA
    zipcode_valid = str_detect(zipcode, "^[0-9]{5}$")     # flag de validez
  )

businesses_wip %>% 
  select(principalzipcode, zipcode_raw, zipcode, zipcode_valid) %>% 
  slice_head(n = 10)

#now that the zipcodes are clean, we can eliminate the unecessary columns with dirty zipcodes

business_clean <- businesses_wip %>%
  select(entityid,entityname, zipcode, entitystatus, entityformdate)


# NAs críticos
business_clean %>% summarise(
  na_name = sum(is.na(entityname)),
  na_date = sum(is.na(entityformdate)),
  na_zip  = sum(is.na(zipcode)),
  na_status = sum(is.na(entityid))
)

business_clean %>%
  filter(is.na(zipcode)) %>%
  slice_head(n = 10)


#STEP 8: FILTER PER ZIPCODES OF INTEREST 
#in this case, we create a vector that specifies the zipcodes of interest 

target_zips <- c("80207", "80220", "80230", "80010", "80238", "80206", "80218", "80012")

#here we use the created vector to filtrate from our clean dataset 

business_focus <- business_clean %>%
  filter(zipcode %in% target_zips)

#check how many businesses per selected zipcode we have. 
business_focus %>% count(zipcode)


#STEP 9 : CREATE A NEW COLUMN FOR YEAR (so that we can later filter per year)

business_focus <- business_focus %>%
  mutate(year = year(entityformdate))    #year() en LUBRIDATE extracts the year from a date :) 


#STEP 10: COUNT BUSINESSES PER YEAR 

business_by_year <- business_focus %>%
  filter(year >= 2020) %>%  # solo desde 2020
  group_by(zipcode, year) %>%
  summarise(n_businesses = n(), .groups = "drop") %>%
  arrange(zipcode, year)



#GRAPH?
business_total_by_year <- business_focus %>%
  filter(year >= 2020) %>%           # solo desde 2020
  group_by(year) %>%                 # agrupamos solo por año
  summarise(n_businesses = n(), .groups = "drop") %>%
  arrange(year)


ggplot(business_total_by_year, aes(x = year, y = n_businesses)) +
  geom_line(color = "steelblue", size = 1.2) +       # línea principal
  geom_point(color = "steelblue", size = 3) +        # puntos en cada año
  geom_text(aes(label = n_businesses),               # etiqueta con número
            vjust = -0.5,                           # ajuste vertical
            size = 4) +
  scale_x_continuous(breaks = business_total_by_year$year) +  # mostrar todos los años
  labs(title = "Negocios nuevos por año (ZIP combinados)",
       x = "Año",
       y = "Número de negocios") +
  theme_minimal(base_size = 12)


# línea de tus ZIP codes seleccionados
business_selected <- business_clean %>%
  filter(zipcode %in% target_zips, year(entityformdate) >= 2020) %>%
  mutate(year = year(entityformdate)) %>%
  group_by(year) %>%
  summarise(n_businesses = n(), .groups = "drop") %>%
  mutate(group = "Selected ZIPs")

# línea de los demás ZIP codes
business_others <- business_clean %>%
  filter(!zipcode %in% target_zips, year(entityformdate) >= 2020) %>%
  mutate(year = year(entityformdate)) %>%
  group_by(year) %>%
  summarise(n_businesses = n(), .groups = "drop") %>%
  mutate(group = "Other ZIPs")

# combinamos en un solo dataset
business_compare <- bind_rows(business_selected, business_others)


ggplot(business_compare, aes(x = year, y = n_businesses, color = group)) +
  geom_line(size = 1.2) +
  geom_point(size = 3) +
  geom_text(aes(label = n_businesses), vjust = -0.5, size = 3) +
  scale_x_continuous(breaks = unique(business_compare$year)) +
  scale_color_manual(values = c("Selected ZIPs" = "steelblue", "Other ZIPs" = "grey50")) +
  labs(title = "Negocios nuevos por año: Selected ZIPs vs Other ZIPs",
       x = "Año",
       y = "Número de negocios",
       color = "") +
  theme_minimal(base_size = 12)



#######++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++


business_clean <- business_clean %>%
  mutate(year = year(entityformdate))

# tus ZIPs
business_selected <- business_clean %>%
  filter(zipcode %in% target_zips, year >= 2020) %>%
  group_by(year) %>%
  summarise(n_businesses = n(), .groups = "drop") %>%
  mutate(group = "Selected ZIPs")

# otros ZIPs
business_others <- business_clean %>%
  filter(!zipcode %in% target_zips, year >= 2020) %>%
  group_by(year) %>%
  summarise(n_businesses = n(), .groups = "drop") %>%
  mutate(group = "Other ZIPs")


business_compare <- bind_rows(business_selected, business_others) %>%
  group_by(group) %>%
  mutate(index_2020 = n_businesses / n_businesses[year == 2020] * 100) %>%
  ungroup()

ggplot(business_compare, aes(x = year, y = index_2020, color = group)) +
  geom_line(size = 1.2) +
  geom_point(size = 3) +
  geom_text(aes(label = round(index_2020,0)), vjust = -0.5, size = 3) +
  scale_x_continuous(breaks = unique(business_compare$year)) +
  scale_color_manual(values = c("Selected ZIPs" = "steelblue", "Other ZIPs" = "grey50")) +
  labs(title = "Business Openings in Selected ZIP Codes vs. Rest of City - Index 2020 = 100)",
       x = "Year",
       y = "Index (2020 = 100)",
       color = "") +
  theme_minimal(base_size = 12)

# Guardar como PNG
ggsave("business_trend_plot.png", plot = last_plot(), width = 8, height = 5, dpi = 300)

# Guardar como PDF
ggsave("business_trend_plot.pdf", plot = last_plot(), width = 8, height = 5)
write_csv(business_compare, "business_compare_clean.csv")

# R
rm(list = ls())


