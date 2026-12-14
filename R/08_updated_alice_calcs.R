#Estimate ALICE data using interpolation instead of cumsum, also adding a household of 6 
thresholds <- c(`1` = 37344, `2` = 51864, `3` = 73464,
                `4` = 88825, `5` = 114264, `6` = 133494)


#Set up income bins for interpolation 
inc_cols <- names(acs_clean)[startsWith(names(acs_clean), "inc")]
lo <- c(0, 10000, 15000, 20000, 25000, 30000, 35000, 40000,
        45000, 50000, 60000, 75000, 100000, 125000, 150000, 200000)
hi <- c(lo[-1], Inf)
inc_mat <- as.matrix(acs_clean[inc_cols])

# Households that fall below a threshold, interpolating within the bracket
below_threshold <- function(T) {
  frac <- sweep(outer(T, lo, "-"), 2, hi - lo, "/")
  frac[frac < 0] <- 0
  frac[frac > 1] <- 1
  rowSums(inc_mat * frac)
}

#Calculate estimated percentage of ALICE households per blockgroup 
acs_clean <- acs_clean %>%
  mutate(
    multi_avg_size = if_else(multi_hh == 0, NA_real_,
                             (avg_hh_size * total_hh - single_hh) / multi_hh),
    multi_size     = pmin(pmax(floor(multi_avg_size + 0.5), 2), 6),
    t_single       = thresholds[["1"]],
    t_multi        = unname(thresholds[as.character(multi_size)])
  )

acs_clean <- acs_clean %>%
  mutate(
    below_single = below_threshold(t_single),
    below_multi  = below_threshold(t_multi),
    alice_single_count = (single_hh / total_hh) * below_single,
    alice_multi_count  = if_else(multi_hh == 0, 0,
                                 (multi_hh / total_hh) * below_multi),
    alice_count = alice_single_count + alice_multi_count,
    alice_pct   = if_else(total_hh == 0, NA_real_, alice_count / total_hh)
  )

#Calculate number of CE parcels per block group 
parcel_bg <- county_capped_updated %>%
  mutate(geoid20 = as.character(geoid20)) %>%
  count(geoid20, name = "parcel_count")

#Join parcel count to acs dataframe
alice_buyouts <- parcel_bg %>%
  left_join(
    acs_clean %>% select(geoid20, tract, block_group, total_hh,
                         owner_occ, renter_occ, alice_count, alice_pct),
    by = "geoid20"
  ) %>%
  mutate(
    pct_owner = if_else(total_hh == 0, NA_real_, owner_occ / total_hh),
    
    est_owner_parcels       = parcel_count * pct_owner,
    est_alice_owner_parcels = est_owner_parcels * alice_pct,
    
    # share of ALL hazard parcels in the block group expected to be eligible
    pct_hazard_eligible = 100 * est_alice_owner_parcels / parcel_count
  )
