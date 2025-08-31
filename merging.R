library(dplyr)
library(stringr)
library(janitor)
library(readr)
library(tidyr)
library(lubridate)
library(readxl)


# Read crash and population (Table 3) data 
crash<- read_csv('~/Desktop/Crash_data.csv', show_col_types = FALSE)
pop_r<- read_excel('~/Desktop/population.xlsx',sheet = 'Table 3',skip = 6,col_names = FALSE) %>%
  remove_empty('cols')
  
# Clean and transform population data
population<- pop_r %>%
  select(1:12) %>%
  setNames(c('Region','Year','age0_14','age15_39','age40_64','age_65plus','Total',
             'percent0_14','percent15_39','percent40_64','percent_65plus','Median_age')) %>%
  mutate(
    Year= as.numeric(str_remove(as.character(Year),'\\s*P$')),
    across(c(age0_14,age15_39,age40_64,age_65plus,Total,percent0_14,percent15_39,percent40_64,percent_65plus,Median_age),
           ~ suppressWarnings(as.numeric(.))),
    Region= str_squish(Region)
  ) %>%
  filter(!is.na(Year)) %>%
  clean_names()

write_csv(population,'~/Desktop/Population by region.csv')

# Clean, choose and transform crash data
region_col<- 'region'
severity_col<- 'crashSeverity'
year_col<- 'crashYear'
date_col<- NA
id_col<- NA

seve<- function(x) {
  y<- str_to_lower(str_trim(as.character(x)))
  y<- str_replace_all(y,'[-_]+',' ')
  y<- str_replace_all(y,'\\s+',' ')
  case_when(
    str_detect(y,'fatal') ~ 'Fatal crash',
    str_detect(y,'non\\s*injur|noninjury') ~ 'Non-injury crash',
    str_detect(y,'serious') ~ 'Serious crash',
    str_detect(y,'minor') ~ 'Minor crash',
    TRUE                  ~ NA_character_
  )
}
norm_reg<- function(x) str_squish(as.character(x))
years<- c(2018,2023,2024)

if (!is.na(year_col) && year_col %in% names(crash)) {
  based<- tibble(
    Region= norm_reg(crash[[region_col]]),
    Year= suppressWarnings(as.integer(crash[[year_col]])),
    Severity= seve(crash[[severity_col]]),
    Crash_id= if (!is.na(id_col) && id_col %in% names(crash)) crash[[id_col]] else NA
  )
} else {
  stopifnot(!is.na(date_col),date_col %in% names(crash))
  based<- tibble(
    Region= norm_reg(crash[[region_col]]),
    Year= lubridate::year(suppressWarnings(as_date(crash[[date_col]]))),
    Severity= seve(crash[[severity_col]]),
    Crash_id= if (!is.na(id_col) && id_col %in% names(crash)) crash[[id_col]] else NA
  )
}

based<- based %>% 
  filter(!is.na(Region),!is.na(Year), Year %in% years, !is.na(Severity))

if (!is.na(id_col) && id_col %in% names(crash)) {
  counts <- based %>%
    group_by(Region, Year, Severity) %>%
    summarise(n= n_distinct(Crash_id),.groups = 'drop')
} else {
  counts<- based %>%
    count(Region,Year,Severity,name = 'n')
}

crash_new<- counts %>%
  tidyr::pivot_wider(
    names_from = Severity,
    values_from = n,
    values_fill = 0
  ) %>%
  mutate(
    across(
      any_of(c('Fatal crash','Serious crash','Minor crash','Non-injury crash')),
      ~coalesce(as.integer(.),0L)
    )
  ) %>%
  mutate(
    `Total crash` = rowSums(across(any_of(c('Fatal crash','Serious crash','Minor crash','Non-injury crash'))),na.rm = TRUE) |> as.integer()
  ) %>%
  arrange(Region,Year)

crash_new<- crash_new %>%
  select(Region,Year,`Fatal crash`,`Serious crash`,`Minor crash`,`Non-injury crash`,`Total crash`)

write_csv(crash_new,'~/Desktop/Crash data by region.csv')
# Merging data
crash_new<- crash_new %>%
  mutate(
    Region=tolower(Region),
    Region= gsub(' region$','',Region)
  )
population<- population %>%
  mutate(
    region=tolower(region),
    region=gsub(' region$','',region)
  )

merged_df<- crash_new %>%
  inner_join(population,by=c('Region'='region','Year'='year'))


write_csv(merged_df,'~/Desktop/Complete merging dataset.csv')
  