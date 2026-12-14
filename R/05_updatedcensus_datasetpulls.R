year_acs   <- 2023
geo_level  <- "block group"
state_name <- "HI"
county_name <- "Honolulu"

tables_needed <- c(
  hh_type   = "B11001",
  hh_size   = "B25010",
  hh_income = "B19001",
  tenure    = "B25003"
)

vars_2023 <- load_variables(year_acs, "acs5", cache = TRUE)

acs_raw <- lmap(tables_needed, function(tbl, nm) {
  get_acs(
    geography = geo_level,
    state     = state_name,
    county    = county_name,
    table     = tbl,
    year      = year_acs,
    survey    = "acs5"
  ) %>%
    left_join(vars_2023 %>% select(name, label),
              by = c("variable" = "name")) %>%
    mutate(table_id = tbl, dataset = nm)
})

list2env(acs_raw, envir = .GlobalEnv)

#Clean up ACS Income dataset 
#Keep only columns we need
hh_income <- hh_income[, c("GEOID", "NAME", "estimate", "label")]

#Split NAME column into tract and block group columns
hh_income <- hh_income %>%
  mutate(
    block_group = str_extract(NAME, "(?<=Block Group )\\d+"),
    tract       = str_extract(NAME, "(?<=Census Tract )[\\d.]+")
  )

#Move tract and block group up, rename geoid column, and remove NAME 
hh_income <- hh_income %>%
  rename(geoid20 = GEOID) %>%
  select(geoid20, tract, block_group, everything(), -NAME)

#Start pivot wide for income
inc_lookup <- tibble::tribble(
  ~label_clean,           ~col_name,
  "Total:",               "total_hh",
  "Less than $10,000",    "inc0_10k",
  "$10,000 to $14,999",   "inc10_15k",
  "$15,000 to $19,999",   "inc15_20k",
  "$20,000 to $24,999",   "inc20_25k",
  "$25,000 to $29,999",   "inc25_30k",
  "$30,000 to $34,999",   "inc30_35k",
  "$35,000 to $39,999",   "inc35_40k",
  "$40,000 to $44,999",   "inc40_45k",
  "$45,000 to $49,999",   "inc45_50k",
  "$50,000 to $59,999",   "inc50_60k",
  "$60,000 to $74,999",   "inc60_75k",
  "$75,000 to $99,999",   "inc75_100k",
  "$100,000 to $124,999", "inc100_125k",
  "$125,000 to $149,999", "inc125_150k",
  "$150,000 to $199,999", "inc150_200k",
  "$200,000 or more",     "inc200k_plus"
)

hh_income_wide <- hh_income %>%
  mutate(label_clean = label %>%
           str_remove("^Estimate!!") %>%
           str_remove("^Total:!!")) %>%
  left_join(inc_lookup, by = "label_clean") %>%
  select(geoid20, tract, block_group, col_name, estimate) %>%
  pivot_wider(names_from = col_name, values_from = estimate)

#Clean ACS dataset for average household size
#Keep only columns we need
hh_size <- hh_size[, c("GEOID", "NAME", "estimate", "label")]

#Split NAME column into tract and block group columns
hh_size <- hh_size %>%
  mutate(
    block_group = str_extract(NAME, "(?<=Block Group )\\d+"),
    tract       = str_extract(NAME, "(?<=Census Tract )[\\d.]+")
  )

#Move tract and block group up, rename geoid column, and remove NAME 
hh_size <- hh_size %>%
  rename(geoid20 = GEOID) %>%
  select(geoid20, tract, block_group, everything(), -NAME)

#Remove renter and owner labels 
hh_size_total <- hh_size %>%
  filter(label == "Estimate!!Average household size --!!Total:")

#Rename column
hh_size_total <- hh_size_total %>%
  select(geoid20, tract, block_group, avg_hh_size = estimate)

#Round household size 
hh_size_total <- hh_size_total %>%
  mutate(hh_size_rounded = floor(avg_hh_size + 0.5))

#Clean ACS dataset for tenure by block group
#Keep only columns we need
hh_tenure <- tenure[, c("GEOID", "NAME", "estimate", "label")]

#Split NAME column into tract and block group columns
hh_tenure <- hh_tenure %>%
  mutate(
    block_group = str_extract(NAME, "(?<=Block Group )\\d+"),
    tract       = str_extract(NAME, "(?<=Census Tract )[\\d.]+")
  )

#Move tract and block group up, rename geoid column, and remove NAME 
hh_tenure <- hh_tenure %>%
  rename(geoid20 = GEOID) %>%
  select(geoid20, tract, block_group, everything(), -NAME)

#Rename values to read better and drop the total estimate since we already have it 
hh_tenure <- hh_tenure %>%
  filter(label != "Estimate!!Total:") %>%
  mutate(label = case_match(label,
                            "Estimate!!Total:!!Owner occupied" ~ "owner_occ",
                            "Estimate!!Total:!!Renter occupied" ~ "renter_occ"
  ))

#Pivot tenure dataframe wide 
hh_tenure_wide <- hh_tenure %>%
  select(geoid20, tract, block_group, label, estimate) %>%
  pivot_wider(names_from = label, values_from = estimate)

#Clean ACS household type dataframe
#Keep only columns we need
hh_type <- hh_type[, c("GEOID", "NAME", "estimate", "label")]

#Split NAME column into tract and block group columns
hh_type <- hh_type %>%
  mutate(
    block_group = str_extract(NAME, "(?<=Block Group )\\d+"),
    tract       = str_extract(NAME, "(?<=Census Tract )[\\d.]+")
  )

#Move tract and block group up, rename geoid column, and remove NAME 
hh_type <- hh_type %>%
  rename(geoid20 = GEOID) %>%
  select(geoid20, tract, block_group, everything(), -NAME)

#Filter to keep only the following values
hh_type <- hh_type %>%
  filter(label %in% c(
    "Estimate!!Total:!!Family households:",
    "Estimate!!Total:!!Nonfamily households:!!Householder living alone",
    "Estimate!!Total:!!Nonfamily households:!!Householder not living alone"
  ))

#Rename the values
hh_type <- hh_type %>%
  mutate(label = case_match(label,
                            "Estimate!!Total:!!Family households:" ~ "family_hh",
                            "Estimate!!Total:!!Nonfamily households:!!Householder living alone" ~ "alone",
                            "Estimate!!Total:!!Nonfamily households:!!Householder not living alone" ~ "multi_nonfam",
  ))

#Pivot wide
hh_type_wide <- hh_type %>%
  select(geoid20, tract, block_group, label, estimate) %>%
  pivot_wider(names_from = label, values_from = estimate)

#Add family and multi non_family together
hh_type_wide <- hh_type_wide %>%
  mutate(multi_hh = family_hh + multi_nonfam)

#Clean up dataframe, rename alone_hh and remove columns I added together to avoid confusion 
hh_type_wide <- hh_type_wide %>%
  rename(single_hh = alone) %>%
  select(geoid20, tract, block_group, multi_hh, single_hh)

#Add all census datasets together 
acs_clean <- hh_income_wide %>%
  left_join(hh_size_total  %>% select(-tract, -block_group), by = "geoid20") %>%
  left_join(hh_tenure_wide %>% select(-tract, -block_group), by = "geoid20") %>%
  left_join(hh_type_wide   %>% select(-tract, -block_group), by = "geoid20")

# ---- Save processed data ------------------------------------------
write_csv(acs_clean, here("data", "processed", "census_data", "updated_acsclean_alldatasets.csv"))
