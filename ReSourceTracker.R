
# --- Environment Setup -------------------------------------------------------
rm(list = ls())

# --- Libraries ---------------------------------------------------------------
library(tidyverse)
library(readxl)
library(leaflet)
library(sf)
library(shiny)
library(tigris)
library(viridisLite)

# --- Constants ---------------------------------------------------------------
mon_codes    <- sprintf("%02d", 1:12)          # "01"–"12"
month_labels <- setNames(month.name, mon_codes)  # names "01".."12" → "January"...

# --- Load Datasets -----------------------------------------------------------

# Drinking water treatment plants
geocoded_dwtp <- read.csv(
  '/Users/kylieboenischoakes/Library/CloudStorage/OneDrive-UCB-O365/General/Boenisch-Oakes, Kylie/Research/Chapter 4/filtereddwtpCOFinal.csv'
) %>%
  rename(
    `PWS Name`          = PWS.Name,
    `Population Served` = Population.Served,
    `Primary Source`    = Primary.Source
  )

# CEJST data
cejst <- read_excel(
  '/Users/kylieboenischoakes/Library/CloudStorage/OneDrive-UCB-O365/General/Boenisch-Oakes, Kylie/Research/Chapter 4/ColoradoCEJSTData.xlsx'
) %>%
  rename(
    GEOID          = `Census tract 2010 ID`,
    wastewater_pct = `Wastewater discharge (percentile)`,
    low_income     = `Is low income?`
  ) %>%
  mutate(
    GEOID  = sprintf("%011.0f", GEOID),
    status = case_when(
      wastewater_pct > 90 & low_income ~ "Both",
      wastewater_pct > 90              ~ "High Wastewater",
      low_income                       ~ "Low Income",
      TRUE                             ~ NA_character_
    )
  )

# ------------------ 2010 TRACTS + DENSITY-BASED RURALITY --------------------
options(tigris_use_cache = TRUE)

# 2010 tracts for Colorado, equal-area CRS for area
tracts10 <- tracts(state = "08", year = 2010, class = "sf") %>%
  st_make_valid() %>%
  st_collection_extract("POLYGON") %>%
  st_transform(5070) %>%
  mutate(
    GEOID10 = sprintf("%011s", as.character(GEOID10))
  )

# Area per tract (km^2)
tract_area <- tracts10 %>%
  mutate(area_km2 = as.numeric(st_area(geometry)) / 1e6) %>%
  st_drop_geometry() %>%
  group_by(GEOID10) %>%
  summarise(
    area_km2 = sum(area_km2, na.rm = TRUE),
    .groups  = "drop"
  )

# CEJST population aligned to GEOID10
cejst_pop <- cejst %>%
  mutate(GEOID10 = sprintf("%011s", as.character(GEOID))) %>%
  select(GEOID10, total_pop = `Total population`)

# Density-based rurality classification
#   Rural    : pop_km2 <  50
#   Suburban : 50 ≤ pop_km2 < 1000
#   Urban    : pop_km2 ≥ 1000
ru_base <- tract_area %>%
  left_join(cejst_pop, by = "GEOID10") %>%
  mutate(
    pop_km2 = ifelse(is.finite(total_pop) & area_km2 > 0, total_pop / area_km2, NA_real_),
    rurality = case_when(
      is.finite(pop_km2) & pop_km2 < 50    ~ "Rural",
      is.finite(pop_km2) & pop_km2 < 1000  ~ "Suburban",
      is.finite(pop_km2) & pop_km2 >= 1000 ~ "Urban",
      TRUE                                 ~ NA_character_
    )
  ) %>%
  select(GEOID10, rurality)

# Attach rurality back to CEJST tract table
cejst <- cejst %>%
  mutate(GEOID10 = sprintf("%011s", as.character(GEOID))) %>%
  left_join(ru_base, by = "GEOID10") %>%
  select(-GEOID10)

# 2010 tracts + CEJST (including rurality), in WGS84 for app
tracts_sf <- tracts10 %>%
  st_transform(4326) %>%
  left_join(
    cejst %>%
      mutate(GEOID10 = sprintf("%011s", as.character(GEOID))) %>%
      select(GEOID10, GEOID, everything()),
    by = "GEOID10"
  )

# ------------------------- DMR (WW) mean ± SD (monthly) ----------------------
# DMR monthly flows matched to NHDPlus COMIDs
matched_dmr <- read_csv(
  "/Users/kylieboenischoakes/Library/CloudStorage/OneDrive-UCB-O365/General/Boenisch-Oakes, Kylie/Research/Chapter 4/matchedDMRwwtpupdated6.csv",
  col_types = cols(.default = col_guess(), geometry = col_skip(), `...1` = col_skip()),
  show_col_types = FALSE
)

dmr_monthly <- matched_dmr %>%
  mutate(
    matched_COMID = as.character(matched_COMID),
    mon_code      = sprintf("%02d", as.integer(mon_code))
  ) %>%
  filter(mon_code %in% mon_codes)

# 1) Average within Facility–COMID–month to collapse duplicate outfalls
#    (mean across outfalls; combine SDs conservatively by averaging SD field as you did)
dmr_monthly_fac <- dmr_monthly %>%
  group_by(Facility, matched_COMID, mon_code) %>%
  summarise(
    mean_dmr_cfs_fac = mean(mean_dmr_cfs, na.rm = TRUE),
    sd_dmr_cfs_fac   = mean(sd_dmr_cfs,   na.rm = TRUE),
    .groups = "drop"
  )

# 2) Sum across facilities per COMID-month
#    IMPORTANT: carry variance (sd^2) so we can accumulate uncertainty downstream correctly
dmr_monthly_comid <- dmr_monthly_fac %>%
  mutate(var_dmr_cfs_fac = sd_dmr_cfs_fac^2) %>%
  group_by(matched_COMID, mon_code) %>%
  summarise(
    WW_mean = sum(mean_dmr_cfs_fac, na.rm = TRUE),
    WW_var  = sum(var_dmr_cfs_fac,  na.rm = TRUE),
    .groups = "drop"
  )

# Wide format: keep mean + variance (NOT low/high yet)
dmr_monthly_wide <- dmr_monthly_comid %>%
  pivot_wider(
    names_from  = mon_code,
    values_from = c(WW_mean, WW_var),
    names_sep   = "_"
  )

# --- WWTP design data (for popups, markers) ----------------------------------
wwtp_df <- read_excel(
  '/Users/kylieboenischoakes/Library/CloudStorage/OneDrive-UCB-O365/General/Boenisch-Oakes, Kylie/Research/Chapter 4/PermittedPOTW.xlsx'
) %>%
  filter(!is.na(LATITUDE83), !is.na(LONGITUDE83)) %>%
  rename(
    Facility   = FACILITY_NAME,
    Latitude   = LATITUDE83,
    Longitude  = LONGITUDE83,
    DesignFlow = TOTAL_DESIGN_FLOW_NMBR
  )

# Flowlines
flowlines <- st_read(
  "/Users/kylieboenischoakes/Library/CloudStorage/OneDrive-UCB-O365/General/Boenisch-Oakes, Kylie/Research/Chapter 4/Flowlines_Colorado_Filtered.gpkg"
)

# --- WWTP to Flowline Mapping ------------------------------------------------
wwtp_pts <- st_as_sf(wwtp_df, coords = c("Longitude", "Latitude"), crs = 4326)
wwtp_pts <- st_transform(wwtp_pts, st_crs(flowlines))
wwtp_pts$matched_COMID <- flowlines$COMID[st_nearest_feature(wwtp_pts, flowlines)]

# Join:
#   (1) DMR monthly WW mean + variance (COMID-level)
#   (2) a single representative Facility name per COMID (for contributor labels)
flowlines <- flowlines %>%
  mutate(COMID = as.character(COMID)) %>%
  left_join(dmr_monthly_wide, by = c("COMID" = "matched_COMID")) %>%
  left_join(
    wwtp_pts %>%
      st_drop_geometry() %>%
      distinct(matched_COMID, .keep_all = TRUE) %>%
      select(Facility, matched_COMID) %>%
      mutate(matched_COMID = as.character(matched_COMID)),
    by = c("COMID" = "matched_COMID")
  )

# --- Downstream WW Flow & Contributor Accumulation (monthly) -----------------
flowlines$Hydroseq   <- as.character(flowlines$Hydroseq)
flowlines$DnHydroseq <- as.character(flowlines$DnHydroseq)

# Reduced routing table: Hydroseq, DnHydroseq, and WW mean/var by month
flow_map <- flowlines %>%
  st_drop_geometry() %>%
  select(
    Hydroseq, DnHydroseq,
    starts_with("WW_mean_"),
    starts_with("WW_var_")
  ) %>%
  mutate(across(starts_with("WW_"), as.numeric)) %>%
  arrange(desc(as.numeric(Hydroseq)))

# Aggregate any duplicated Hydroseq rows
# (sum mean and sum variance across duplicates)
flow_map <- flow_map %>%
  group_by(Hydroseq) %>%
  summarise(
    DnHydroseq = first(DnHydroseq),
    across(starts_with("WW_mean_"), ~sum(.x, na.rm = TRUE)),
    across(starts_with("WW_var_"),  ~sum(.x, na.rm = TRUE)),
    .groups = "drop"
  ) %>%
  arrange(desc(as.numeric(Hydroseq)))

# ------------------- CONTRIBUTORS (DMR-seeded) + MONTH-SPECIFIC HTML -------------------

# COMID -> Hydroseq lookup
comid_hseq <- flowlines %>%
  st_drop_geometry() %>%
  transmute(COMID = as.character(COMID), Hydroseq = as.character(Hydroseq)) %>%
  distinct()

# Facility "source" discharge table from DMR:
# Each facility enters the network at its matched_COMID's Hydroseq.
facility_src <- dmr_monthly_fac %>%
  mutate(matched_COMID = as.character(matched_COMID)) %>%
  left_join(comid_hseq, by = c("matched_COMID" = "COMID")) %>%
  filter(!is.na(Hydroseq), mon_code %in% mon_codes) %>%
  group_by(Hydroseq, Facility, mon_code) %>%
  summarise(WW_fac = sum(mean_dmr_cfs_fac, na.rm = TRUE), .groups = "drop")

# Hydroseq -> facilities list (seed contributors only where DMR actually has flow)
fac_list_by_hseq <- facility_src %>%
  filter(is.finite(WW_fac), WW_fac > 0) %>%
  group_by(Hydroseq) %>%
  summarise(facs = list(unique(Facility)), .groups = "drop")

fac_lookup <- setNames(fac_list_by_hseq$facs, fac_list_by_hseq$Hydroseq)

# Initialize contributors list-column on flow_map
flow_map$contributors <- lapply(flow_map$Hydroseq, function(hseq) {
  if (!is.na(hseq) && hseq %in% names(fac_lookup)) fac_lookup[[hseq]] else character(0)
})

# Hydroseq → row index, and downstream neighbor index vector
idx    <- setNames(seq_len(nrow(flow_map)), flow_map$Hydroseq)
dn_idx <- idx[flow_map$DnHydroseq]

# Initialize cumulative mean + variance
for (mm in mon_codes) {
  flow_map[[paste0("WW_cum_mean_", mm)]] <- dplyr::coalesce(flow_map[[paste0("WW_mean_", mm)]], 0)
  flow_map[[paste0("WW_cum_var_",  mm)]] <- dplyr::coalesce(flow_map[[paste0("WW_var_",  mm)]],  0)
}

# Accumulate wastewater downstream:
# for each segment, add its cumulative mean+var to its downstream neighbor
for (i in seq_len(nrow(flow_map))) {
  j <- dn_idx[i]
  if (!is.na(j)) {
    for (mm in mon_codes) {
      flow_map[[paste0("WW_cum_mean_", mm)]][j] <- flow_map[[paste0("WW_cum_mean_", mm)]][j] +
        flow_map[[paste0("WW_cum_mean_", mm)]][i]
      
      flow_map[[paste0("WW_cum_var_", mm)]][j] <- flow_map[[paste0("WW_cum_var_", mm)]][j] +
        flow_map[[paste0("WW_cum_var_", mm)]][i]
    }
    # Union contributor facility names along the downstream path
    flow_map$contributors[[j]] <- union(flow_map$contributors[[j]], flow_map$contributors[[i]])
  }
}

# Now compute cumulative SD, low, high downstream (derived from mean+var)
for (mm in mon_codes) {
  sd_col <- paste0("WW_cum_sd_", mm)
  flow_map[[sd_col]] <- sqrt(pmax(flow_map[[paste0("WW_cum_var_", mm)]], 0))
  
  flow_map[[paste0("WW_cum_low_",  mm)]] <- pmax(flow_map[[paste0("WW_cum_mean_", mm)]] - flow_map[[sd_col]], 0)
  flow_map[[paste0("WW_cum_high_", mm)]] <-       flow_map[[paste0("WW_cum_mean_", mm)]] + flow_map[[sd_col]]
}

# Build a fast lookup for facility monthly discharge for all months
facility_month_lookup <- facility_src %>%
  filter(is.finite(WW_fac), WW_fac > 0) %>%
  group_by(mon_code, Facility) %>%
  summarise(WW_fac = sum(WW_fac, na.rm = TRUE), .groups = "drop")

# Create month-specific contributor HTML for each Hydroseq
for (mm in mon_codes) {
  ww_tot_col <- paste0("WW_cum_mean_", mm)
  out_col    <- paste0("contributors_html_", mm)
  
  m_lut <- facility_month_lookup %>%
    filter(mon_code == mm) %>%
    { setNames(.$WW_fac, .$Facility) }
  
  flow_map[[out_col]] <- vapply(seq_len(nrow(flow_map)), function(i) {
    ww_total <- flow_map[[ww_tot_col]][i]
    if (!is.finite(ww_total) || ww_total <= 0) return("")
    
    contribs <- flow_map$contributors[[i]]
    if (length(contribs) == 0) return("")
    
    ww_fac <- unname(m_lut[contribs])
    ww_fac[is.na(ww_fac)] <- 0
    
    keep <- is.finite(ww_fac) & ww_fac > 0
    if (!any(keep)) return("")
    
    facs <- contribs[keep]
    ww   <- ww_fac[keep]
    
    ord <- order(ww, decreasing = TRUE)
    facs <- facs[ord]
    ww   <- ww[ord]
    
    pct <- round(100 * ww / ww_total, 1)
    
    top_n <- min(3, length(facs))
    lines <- character(length(facs))
    
    lines[seq_len(top_n)] <- paste0("<b>", facs[seq_len(top_n)], ": ", pct[seq_len(top_n)], "%</b>")
    if (length(facs) > top_n) {
      lines[(top_n + 1):length(facs)] <- paste0(facs[(top_n + 1):length(facs)], ": ", pct[(top_n + 1):length(facs)], "%")
    }
    
    paste(lines, collapse = "<br>")
  }, FUN.VALUE = character(1))
}

# Optional: a simple comma-separated list of all upstream contributors
flow_map$contributors_all_str <- vapply(flow_map$contributors, function(x) {
  paste(unique(na.omit(x)), collapse = ", ")
}, FUN.VALUE = character(1))

# Join cumulative WW bands + contributors back to flowlines
flowlines <- flowlines %>%
  left_join(
    flow_map %>%
      select(
        Hydroseq,
        contributors_all_str,
        starts_with("contributors_html_"),
        starts_with("WW_cum_mean_"),
        starts_with("WW_cum_sd_"),
        starts_with("WW_cum_low_"),
        starts_with("WW_cum_high_")
      ) %>%
      distinct(),
    by = "Hydroseq"
  )

# Also keep a "contributors_str" column so existing helper doesn't break
if (!"contributors_str" %in% names(flowlines)) flowlines$contributors_str <- ""
flowlines$contributors_str <- flowlines$contributors_all_str

# --- Load and Process Gage Flow Data (monthly) -------------------------------
# Monthly gage stats (mean/low/high) for each USGS site
monthly_flows <- read_csv(
  "/Users/kylieboenischoakes/Library/CloudStorage/OneDrive-UCB-O365/General/Boenisch-Oakes, Kylie/Research/Chapter 4/CO_Seasonal_Flow_Summary_Nov2025.csv",
  show_col_types = FALSE
)

# Rename columns to Qgage_* pattern for easier handling
gage_monthlies <- monthly_flows %>%
  select(
    site_no,
    starts_with("mean_cfs_"),
    starts_with("low_cfs_"),
    starts_with("high_cfs_"),
    start_year, end_year, n_obs
  ) %>%
  rename_with(~ gsub("mean_cfs_", "Qgage_",      .x), starts_with("mean_cfs_")) %>%
  rename_with(~ gsub("low_cfs_",  "Qgage_low_",  .x), starts_with("low_cfs_")) %>%
  rename_with(~ gsub("high_cfs_", "Qgage_high_", .x), starts_with("high_cfs_"))

# Gage-to-COMID spatial mapping (done previously, saved as gages_sf GPKG)
gages_sf <- st_read(
  "/Users/kylieboenischoakes/Library/CloudStorage/OneDrive-UCB-O365/General/Boenisch-Oakes, Kylie/Research/Chapter 4/processed_gages_sf_combinedV4.gpkg",
  layer = "gages_sf"
)

gages_sf$best_COMID <- as.character(gages_sf$best_COMID)

# Ensure flowlines IDs are character
flowlines$Hydroseq   <- as.character(flowlines$Hydroseq)
flowlines$DnHydroseq <- as.character(flowlines$DnHydroseq)
flowlines$COMID      <- as.character(flowlines$COMID)

# Join gage monthly stats to each COMID (via best_COMID)
gages_joined <- gages_sf %>%
  st_drop_geometry() %>%
  select(site_no, best_COMID) %>%
  left_join(gage_monthlies, by = "site_no")

# Deduplicate: pick 1 best gage per COMID (prioritize longer and more recent records)
gages_per_comid <- gages_joined %>%
  group_by(best_COMID) %>%
  arrange(desc(n_obs), desc(end_year), .by_group = TRUE) %>%
  slice(1) %>%
  ungroup()

# Attach gage stats to flowlines
flowlines <- flowlines %>%
  left_join(
    gages_per_comid %>% rename(COMID = best_COMID),
    by = "COMID"
  )

# --- Build flow order data for propagation (monthly) -------------------------
# Set up a flow_order table used for gage propagation down the network
flow_order <- flowlines %>%
  st_drop_geometry() %>%
  select(
    Hydroseq, DnHydroseq, site_no, QE_MA,
    starts_with("Qgage_")
  ) %>%
  arrange(as.numeric(Hydroseq))

# Low-flow screen: ignore gages where all monthly flows are < 0.5 cfs
flow_order <- flow_order %>%
  mutate(
    low_flow = if_all(all_of(paste0("Qgage_", mon_codes)), ~ . < 0.5), #changed to if_all on 1/28/26
    site_no  = if_else(low_flow, NA_character_, site_no)
  )

# Blank out Qgage_* where low_flow is TRUE
for (mm in mon_codes) {
  mcol <- paste0("Qgage_", mm)
  lcol <- paste0("Qgage_low_", mm)
  hcol <- paste0("Qgage_high_", mm)
  flow_order[[mcol]] <- ifelse(flow_order$low_flow, NA_real_, flow_order[[mcol]])
  flow_order[[lcol]] <- ifelse(flow_order$low_flow, NA_real_, flow_order[[lcol]])
  flow_order[[hcol]] <- ifelse(flow_order$low_flow, NA_real_, flow_order[[hcol]])
}
flow_order <- flow_order %>% select(-low_flow)

# One row per Hydroseq
flow_order <- flow_order %>%
  group_by(Hydroseq) %>%
  slice(1) %>%
  ungroup()

# --- Manual overrides for segments where NHDPlus is clearly wrong ----------
# These Hydroseqs will always accept propagated gage flows (force_gage = TRUE)
forced_hseq <- c("550025960", "550020503")  # add more Hydroseq IDs here if needed

flow_order <- flow_order %>%
  mutate(
    force_gage = Hydroseq %in% forced_hseq
  ) 

# Donor gage Hydroseq: segments with a direct gage know their own Hydroseq
flow_order <- flow_order %>%
  mutate(
    gage_hseq = if_else(!is.na(site_no), Hydroseq, NA_character_)
  )

# Precompute downstream index in flow_order for fast propagation
dn_index <- match(flow_order$DnHydroseq, flow_order$Hydroseq)

# Initialize propagation columns
flow_order$gage_used <- flow_order$site_no
for (mm in mon_codes) {
  mcol <- paste0("Qgage_", mm)
  lcol <- paste0("Qgage_low_", mm)
  hcol <- paste0("Qgage_high_", mm)
  flow_order[[paste0(mcol, "_prop")]] <- as.numeric(flow_order[[mcol]])
  flow_order[[paste0(lcol, "_prop")]] <- as.numeric(flow_order[[lcol]])
  flow_order[[paste0(hcol, "_prop")]] <- as.numeric(flow_order[[hcol]])
}

# Mark confluences: any Hydroseq that appears as DnHydroseq more than once
flow_order$is_confluence <- flow_order$Hydroseq %in% flow_order$DnHydroseq[duplicated(flow_order$DnHydroseq)]

# Propagate downstream (monthly) where flows are similar
known <- which(rowSums(is.finite(as.matrix(flow_order[, paste0("Qgage_", mon_codes)]))) > 0)
queue <- known

# visited = this row has already been assigned propagated flows
visited <- rep(FALSE, nrow(flow_order))

while (length(queue) > 0) {
  i <- queue[1]
  queue <- queue[-1]
  
  j <- dn_index[i]
  if (is.na(j)) next
  
  # If downstream segment has a direct gage, never overwrite; treat as "done"
  if (!is.na(flow_order$site_no[j])) {
    visited[j] <- TRUE
    next
  }
  
  # If we've already assigned propagated flows to j, don't try again
  if (visited[j]) next
  
  # Similarity check (modeled mean annual flow)
  flow_i <- flow_order$QE_MA[i]
  flow_j <- flow_order$QE_MA[j]
  flows_similar <- is.finite(flow_i) && is.finite(flow_j) &&
    abs(flow_i - flow_j) / pmax(flow_j, 1e-6) < 0.5
  
  allow_propagate <- flows_similar || isTRUE(flow_order$force_gage[j])
  
  if (!allow_propagate) {
    next
  }
  
  # Copy monthly mean/low/high from i → j
  for (mm in mon_codes) {
    mcol <- paste0("Qgage_", mm)
    lcol <- paste0("Qgage_low_", mm)
    hcol <- paste0("Qgage_high_", mm)
    
    flow_order[[paste0(mcol, "_prop")]][j] <- flow_order[[paste0(mcol, "_prop")]][i]
    flow_order[[paste0(lcol, "_prop")]][j] <- flow_order[[paste0(lcol, "_prop")]][i]
    flow_order[[paste0(hcol, "_prop")]][j] <- flow_order[[paste0(hcol, "_prop")]][i]
  }
  
  # Inherit gage provenance
  flow_order$gage_used[j] <- flow_order$gage_used[i]
  if (is.na(flow_order$gage_hseq[j])) {
    flow_order$gage_hseq[j] <- flow_order$gage_hseq[i]
  }
  
  # Now lock j as assigned and continue downstream from it
  visited[j] <- TRUE
  queue <- c(queue, j)
}

# Confluence handling:
# For Hydroseqs with ≥2 upstream branches that each carry gage info,
# sum upstream flows to create a combined gage signal and propagate downstream.
confluence_hseqs <- flow_order %>% filter(is_confluence) %>% pull(Hydroseq)
for (hseq in confluence_hseqs) {
  upstream_idxs <- which(flow_order$DnHydroseq == hseq & !is.na(flow_order$gage_used))
  if (length(upstream_idxs) >= 2) {
    # Sum mean/low/high over upstream branches for each month
    summed_means <- sapply(mon_codes, function(mm)
      sum(flow_order[[paste0("Qgage_", mm, "_prop")]][upstream_idxs], na.rm = TRUE))
    summed_lows  <- sapply(mon_codes, function(mm)
      sum(flow_order[[paste0("Qgage_low_", mm, "_prop")]][upstream_idxs], na.rm = TRUE))
    summed_highs <- sapply(mon_codes, function(mm)
      sum(flow_order[[paste0("Qgage_high_", mm, "_prop")]][upstream_idxs], na.rm = TRUE))
    
    # Store IDs of all upstream gages used in the combined branch
    combined_gages <- paste(flow_order$gage_used[upstream_idxs], collapse = "+")
    
    # Walk downstream from the confluence, applying the combined gage until a new gage is encountered
    current_hseq <- hseq
    repeat {
      idx <- which(flow_order$Hydroseq == current_hseq)
      if (length(idx) == 0 || !is.na(flow_order$site_no[idx])) break
      
      for (k in seq_along(mon_codes)) {
        mm <- mon_codes[k]
        flow_order[[paste0("Qgage_", mm, "_prop")]][idx]      <- summed_means[k]
        flow_order[[paste0("Qgage_low_", mm, "_prop")]][idx]  <- summed_lows[k]
        flow_order[[paste0("Qgage_high_", mm, "_prop")]][idx] <- summed_highs[k]
      }
      flow_order$gage_used[idx]  <- combined_gages
      flow_order$gage_hseq[idx]  <- NA_character_  # multiple gages → no single donor
      
      current_hseq <- flow_order$DnHydroseq[idx]
      if (is.na(current_hseq)) break
    }
  }
}

# Finalize columns:
# QE_mm_final / QE_mm_low_final / QE_mm_high_final are the gage-based denominators
for (mm in mon_codes) {
  flow_order[[paste0("QE_", mm, "_final")]]      <- flow_order[[paste0("Qgage_", mm, "_prop")]]
  flow_order[[paste0("QE_", mm, "_low_final")]]  <- flow_order[[paste0("Qgage_low_", mm, "_prop")]]
  flow_order[[paste0("QE_", mm, "_high_final")]] <- flow_order[[paste0("Qgage_high_", mm, "_prop")]]
}

# Join assigned gage flows & IDs to flowlines
flowlines <- flowlines %>%
  select(-site_no, -starts_with("Qgage_")) %>%
  left_join(
    flow_order %>%
      select(
        Hydroseq, site_no, gage_used, gage_hseq,
        matches("^QE_\\d{2}_final$"),
        matches("^QE_\\d{2}_low_final$"),
        matches("^QE_\\d{2}_high_final$")
      ),
    by = "Hydroseq"
  ) %>%
  mutate(
    # Flow source flag: direct gage, propagated gage, or NHDPlus-only
    flow_source = case_when(
      !is.na(site_no)                    ~ "gage_direct",
      is.na(site_no) & !is.na(gage_used) ~ "gage_propagated",
      TRUE                               ~ "nhd_only"
    )
  )

# --- % Wastewater using monthly bands (gage-based + NHDPlus-based) ----------
# Helper: compute %WW, but return NA if denom or ww is NA; cap at 100%.
compute_pct <- function(ww, denom) {
  ifelse(
    is.na(denom) | is.na(ww) | denom <= 0,
    NA_real_,
    pmin(100, pmax(0, 100 * ww / denom))
  )
}

# NHDPlus monthly denominators 
# QE_mm_nhd is the original NHDPlus monthly flow
for (mm in mon_codes) {
  flowlines[[paste0("QE_", mm, "_nhd")]] <- as.numeric(flowlines[[paste0("QE_", mm)]])
}

# Gage-based %WW for each month:
#   - pct_mean_mm: new WW-aware denominator (gage + added WW between gage & segment)
#   - pct_mean_mm_base: legacy %WW = WW / QE_mm_final (no WW added)
#   - pct_min_mm, pct_max_mm: bands using WW_low/WW_high and Q_high/Q_low
for (mm in mon_codes) {
  ww_mean <- paste0("WW_cum_mean_", mm)
  ww_low  <- paste0("WW_cum_low_",  mm)
  ww_high <- paste0("WW_cum_high_", mm)
  
  q_mean  <- paste0("QE_", mm, "_final")
  q_low   <- paste0("QE_", mm, "_low_final")
  q_high  <- paste0("QE_", mm, "_high_final")
  
  pct_mean_col      <- paste0("pct_mean_",      mm)
  pct_min_col       <- paste0("pct_min_",       mm)   # WW_low / Q_high
  pct_max_col       <- paste0("pct_max_",       mm)   # WW_high / Q_low
  pct_mean_base_col <- paste0("pct_mean_", mm, "_base")  # OLD method
  
  WW_seg <- flowlines[[ww_mean]]
  Q_seg  <- flowlines[[q_mean]]         # original denominator (no WW adjustment)
  
  # --- BASELINE: old %WW using Q_seg only -----------------------------------
  flowlines[[pct_mean_base_col]] <- compute_pct(WW_seg, Q_seg)
  
  # --- NEW: WW-aware denominators (mean + bands) -----------------------------
  g_hseq <- flowlines$gage_hseq
  idx_g  <- match(g_hseq, flowlines$Hydroseq)
  valid_g <- !is.na(idx_g)
  
  # WW at segment (mean/low/high)
  WW_seg_mean <- flowlines[[ww_mean]]
  WW_seg_low  <- flowlines[[ww_low]]
  WW_seg_high <- flowlines[[ww_high]]
  
  # WW at donor gage Hydroseq (mean/low/high)
  WW_gage_mean <- rep(NA_real_, length(WW_seg_mean))
  WW_gage_low  <- rep(NA_real_, length(WW_seg_mean))
  WW_gage_high <- rep(NA_real_, length(WW_seg_mean))
  
  WW_gage_mean[valid_g] <- flowlines[[ww_mean]][idx_g[valid_g]]
  WW_gage_low[valid_g]  <- flowlines[[ww_low ]][idx_g[valid_g]]
  WW_gage_high[valid_g] <- flowlines[[ww_high]][idx_g[valid_g]]
  
  # incremental WW between donor gage and segment (mean/low/high), floored at 0
  dWW_mean <- pmax(WW_seg_mean - WW_gage_mean, 0)
  dWW_low  <- pmax(WW_seg_low  - WW_gage_low,  0)
  dWW_high <- pmax(WW_seg_high - WW_gage_high, 0)
  
  dWW_mean[!is.finite(dWW_mean)] <- 0
  dWW_low[ !is.finite(dWW_low) ] <- 0
  dWW_high[!is.finite(dWW_high)] <- 0
  
  # Base gage denominators (unadjusted)
  Q_mean <- flowlines[[q_mean]]
  Q_low  <- flowlines[[q_low]]
  Q_high <- flowlines[[q_high]]
  
  # WW-aware denominators
  Q_tot_mean <- Q_mean + dWW_mean
  Q_tot_low  <- Q_low  + dWW_low
  Q_tot_high <- Q_high + dWW_high
  
  # Use WW-aware denominators only when there is a clean single-donor gage_hseq
  use_adj <- !is.na(g_hseq)
  
  denom_mean <- ifelse(use_adj & is.finite(Q_tot_mean), Q_tot_mean, Q_mean)
  denom_low  <- ifelse(use_adj & is.finite(Q_tot_low),  Q_tot_low,  Q_low)
  denom_high <- ifelse(use_adj & is.finite(Q_tot_high), Q_tot_high, Q_high)
  
  # Mean (WW_mean / denom_mean)
  flowlines[[pct_mean_col]] <- compute_pct(WW_seg_mean, denom_mean)
  
  # Bands consistent with the same denominator logic:
  #   min: WW_low / denom_high   (low numerator, high denominator)
  #   max: WW_high / denom_low   (high numerator, low denominator)
  flowlines[[pct_min_col]]  <- compute_pct(WW_seg_low,  denom_high)
  flowlines[[pct_max_col]]  <- compute_pct(WW_seg_high, denom_low)
}
# NHDPlus-based %WW (parallel to the gage-based %WW, but using NHDPlus denominators)
for (mm in mon_codes) {
  ww_mean <- paste0("WW_cum_mean_", mm)
  ww_low  <- paste0("WW_cum_low_",  mm)
  ww_high <- paste0("WW_cum_high_", mm)
  
  q_nhd   <- paste0("QE_", mm, "_nhd")
  
  flowlines[[paste0("pct_mean_", mm, "_nhd")]] <- compute_pct(flowlines[[ww_mean]], flowlines[[q_nhd]])
  flowlines[[paste0("pct_min_",  mm, "_nhd")]] <- compute_pct(flowlines[[ww_low]],  flowlines[[q_nhd]])
  flowlines[[paste0("pct_max_",  mm, "_nhd")]] <- compute_pct(flowlines[[ww_high]], flowlines[[q_nhd]])
}

# Drop Z/M dimensions from geometry (if present)
flowlines <- st_zm(flowlines, drop = TRUE, what = "ZM")

# --- UI ----------------------------------------------------------------------
ui <- navbarPage(
  "ReSource Tracker",
  
  # ========================= TAB 1: MAP ======================================
  tabPanel(
    "Map",
    fluidPage(
      fluidRow(
        column(
          width = 3,
          
          # --- MAP CONTROLS ---------------------------------------------------
          h4("Map Controls"),
          helpText(
            "Explore how much of streamflow is contributed by upstream ",
            "wastewater discharges. Choose the denominator source and month."
          ),
          radioButtons(
            "src", "Denominator source",
            choices  = c("Gage-based", "NHDPlus-based"),
            selected = "Gage-based", inline = FALSE
          ),
          selectInput(
            "month", "Month (flow conditions)",
            choices  = setNames(mon_codes, month_labels),
            selected = "06"   # June default
          ),
          
          actionButton(
            "reset_map",
            label = "Reset Map View",
            icon = icon("refresh"),
            width = "100%"
          ),
          
          tags$hr(),
          
          # --- QUICK GUIDE ----------------------------------------------------
          h4("Quick guide"),
          tags$small(
            "Hover over a stream and click to see:",
            tags$br(),
            "• Selected month wastewater flow (cfs)",
            tags$br(),
            "• % wastewater for the chosen denominator",
            tags$br(),
            "• Upstream WWTP contributors and gage info",
            tags$br(), tags$br(),
            "For equity analysis using Climate and Economic Justice Screening Tool (CEJST) indicators, use the 'Equity' tab."
          )
        ),
        
        column(
          width = 9,
          leafletOutput("map", height = "900px")
        )
      )
    )
  ),
  
  # ====================== TAB 2: HOW TO USE =================================
  tabPanel(
    "How to Use",
    fluidPage(
      fluidRow(
        column(
          width = 8,
          h3("How to use ReSource Tracker"),
          p(
            "This tool estimates the fraction of streamflow composed of ",
            "treated wastewater effluent for each NHDPlus flowline in Colorado."
          ),
          h4("1. Choose a denominator source (Map tab)"),
          tags$ul(
            tags$li(
              strong("Gage-based: "),
              "USGS stream gage data are processed into monthly means ",
              "and propagated downstream along hydrologically similar segments. ",
              "This is the preferred denominator where available."
            ),
            tags$li(
              strong("NHDPlus-based: "),
              "Uses NHDPlus mean monthly flows (original NHDPlus volumes). ",
              "These provide statewide coverage but can overestimate flows in ",
              "regulated or drought-impacted streams."
            )
          ),
          h4("2. Select a month (Map tab)"),
          p(
            "Use the Month selector to switch between January–December. ",
            "All wastewater flows and percent wastewater values are computed ",
            "for the selected month."
          ),
          h4("3. Interpret the stream colors (Map tab)"),
          p(
            "Stream colors show the estimated percent wastewater for the ",
            "selected month and denominator source."
          ),
          tags$ul(
            tags$li("Dark colors ≈ low % wastewater (near 0%)."),
            tags$li("Bright colors ≈ high % wastewater (approaching 100%).")
          ),
          h4("4. Explore equity impacts (Equity tab)"),
          p(
            "The Equity tab links the stream network to Climate and Economic Justice Screening Tool (CEJST) census tracts. ",
            "For each tract, it summarizes the distribution of % wastewater across ",
            "all intersecting stream segments and compares those exposures across ",
            "bins of tract-level CEJST indicators (for example, ranges of percent Black)."
          ),
          h4("5. Reading the popups (Map tab)"),
          p(
            "Click on a stream segment to see a popup with:"
          ),
          tags$ul(
            tags$li("The NHDPlus Hydroseq ID (unique segment identifier)."),
            tags$li("Monthly wastewater flow (mean, low, high) in cfs."),
            tags$li("% wastewater (mean/min/max) for the selected month."),
            tags$li("Which gage(s) are used for the denominator."),
            tags$li("Whether flow comes from a direct gage, propagated gage, or NHDPlus only."),
            tags$li("Top contributing wastewater treatment plants on that segment.")
          ),
          h4("6. Exporting data"),
          p(
            "A future update will add downloads in the 'Downloads & Methods' tab ",
            "to share curated tables (gage summaries, CEJST summaries, etc.)."
          )
        )
      )
    )
  ),
  
  # ==================== TAB 3: EQUITY ================================
  tabPanel(
    "Equity",
    fluidPage(
      fluidRow(
        column(
          width = 3,
          h4("CEJST & Exposure Settings"),
          helpText(
            "Summarize % wastewater exposure by tract-level CEJST indicators. ",
            "Each tract aggregates all intersecting stream segments."
          ),
          radioButtons(
            "cejst_src", "Denominator source",
            choices  = c("Gage-based", "NHDPlus-based"),
            selected = "Gage-based", inline = FALSE
          ),
          selectInput(
            "cejst_month", "Month (flow conditions)",
            choices  = setNames(mon_codes, month_labels),
            selected = "06"
          ),
          selectInput(
            "rurality",
            "Rurality category",
            choices  = c("All", "Urban", "Suburban", "Rural"),
            selected = "All"
          ),
          tags$hr(),
          h4("Boxplot variable"),
          helpText(
            "Choose a CEJST numeric indicator (e.g., percent Black, percent low income, ",
            "health, climate, or pollution indicator), or Rurality. Tracts are binned into ",
            "value ranges of this variable; the boxplot shows the distribution ",
            "of tract-level % wastewater in each bin (or by Rurality category).",
            tags$br(), tags$br(),
            strong("To compare Urban / Suburban / Rural exposures:"),
            tags$br(),
            HTML("&bull; Set <b>Rurality category</b> to <b>All</b>"),
            tags$br(),
            HTML("&bull; Set <b>Boxplot variable</b> to <b>Rurality</b>")
          ),
          selectInput(
            "cejst_var_box",
            "CEJST variable for boxplot",
            choices = NULL  # populated in server
          ),
          sliderInput(
            "cejst_nbins",
            "Number of bins (numeric variables only)",
            min = 2, max = 6, value = 4, step = 1
          )
        ),
        column(
          width = 9,
          h3("Boxplot: % Wastewater by CEJST Indicator or Rurality"),
          plotOutput("cejst_boxplot", height = "500px"),
          tags$hr(),
          h4("Statistical comparison between groups"),
          verbatimTextOutput("cejst_stats")
        )
      )
    )
  ),
  
  # ================== TAB 4: DATA SOURCES ===================================
  tabPanel(
    "Data Sources",
    fluidPage(
      fluidRow(
        column(
          width = 8,
          h3("Core input datasets"),
          p(
            "This tab documents the main input datasets used to build the ",
            "ReSource Tracker. Where possible, links point to ",
            "public, externally maintained sources. Processed versions (e.g., ",
            "Colorado-only subsets, network-joined tables) are distributed via ",
            "the accompanying manuscript / repository."
          ),
          
          h4("1. Stream network and base hydrology"),
          tags$ul(
            tags$li(
              strong("NHDPlus flowlines: "),
              "National Hydrography Dataset Plus (NHDPlus) flowlines and ",
              "associated attributes (e.g., COMID, Hydroseq, mean annual flow). ",
              "Used as the base river network and for routing wastewater and ",
              "streamflow downstream."
            ),
            tags$li(
              strong("NHDPlus mean monthly flows: "),
              "NHDPlus-supplied mean monthly flows are used as an alternative ",
              "denominator when USGS gage data are unavailable."
            )
          ),
          
          h4("2. USGS stream gage records"),
          tags$ul(
            tags$li(
              strong("USGS NWIS daily streamflow: "),
              "Daily discharge (cfs) time series for Colorado gages, retrieved ",
              "from the USGS National Water Information System (NWIS). These ",
              "records are aggregated to monthly means and propagated along the ",
              "NHDPlus network to estimate contemporary streamflow conditions."
            ),
            tags$li(
              strong("Gage–COMID linkage: "),
              "Each gage is spatially matched to its nearest NHDPlus COMID; ",
              "only one gage per COMID is retained, favoring the longest and ",
              "most recent record."
            )
          ),
          
          h4("3. Wastewater treatment plants and discharges"),
          tags$ul(
            tags$li(
              strong("WWTP locations: "),
              "Facility coordinates and design flows for municipal wastewater ",
              "treatment plants discharging to surface waters in Colorado. ",
              "Used to place outfalls on the map and assign them to NHDPlus ",
              "flowlines."
            ),
            tags$li(
              strong("Discharge Monitoring Report (DMR) data: "),
              "Monthly-average effluent flows are compiled from publicly ",
              "reported DMR data. Flows are converted to cfs, aggregated by ",
              "facility–COMID–month, and then accumulated downstream along the ",
              "river network."
            )
          ),
          
          h4("4. Drinking water systems and intakes"),
          tags$ul(
            tags$li(
              strong("Drinking water treatment plants (DWTPs): "),
              "Geocoded locations of community drinking water systems, including ",
              "population served and primary source type (e.g., surface water, ",
              "groundwater, mixed). These points are displayed as map markers."
            )
          ),
          
          h4("5. Climate and Economic Justice Screening Tool (CEJST)"),
          tags$ul(
            tags$li(
              strong("CEJST tract-level indicators: "),
              "Census-tract–level CEJST data, including demographic, economic, ",
              "health, climate, and pollution burden indicators. These fields ",
              "are joined to each tract and then intersected with the stream ",
              "network to summarize wastewater exposure by community."
            ),
          ),
          
          h4("6. Processed intermediate tables"),
          p(
            "The following intermediate tables are generated within the analysis ",
            "workflow and are not standalone external datasets, but are important ",
            "for reproducibility:"
          ),
          tags$ul(
            tags$li(
              strong("Seasonal gage summary: "),
              "Per-gage monthly mean, standard deviation, and low / high flow ",
              "estimates used in the map popups."
            ),
            tags$li(
              strong("WWTP monthly flows: "),
              "Facility–COMID–month tables of effluent discharge (cfs) before ",
              "downstream accumulation."
            ),
            tags$li(
              strong("Tract-level exposure summary: "),
              "For each tract, the median, 90th percentile, and maximum % ",
              "wastewater across all intersecting stream segments for each ",
              "month and denominator source."
            )
          ),
          
          h4("Accessing the inputs"),
          p(
            "Public links and permanent DOIs for the processed inputs (e.g., ",
            "Colorado-only flowlines, gage summaries, CEJST-joined tables) will ",
            "be provided in the associated manuscript, data repository, or ",
            "project website. This tab serves as a living data dictionary for ",
            "interpreting those files."
          )
        )
      )
    )
  ),
  
  # ================== TAB 5: DOWNLOADS & METHODS =============================
  tabPanel(
    "Downloads & Methods",
    fluidPage(
      fluidRow(
        column(
          width = 8,
          h3("Data & Methods"),
          p(
            "This tab will be updated to allow downloading of data for users to conduct their own analysis."
          ),
          h4("Flow estimation and propagation (summary)"),
          tags$ul(
            tags$li(
              "USGS daily streamflow records (post–2001) are aggregated to ",
              "monthly means, with variability stored as standard deviation ",
              "and 10th/90th percentile bands."
            ),
            tags$li(
              "Each gage is mapped to its closest NHDPlus flowline (COMID); ",
              "only one gage per COMID is retained, favoring the longest and ",
              "most recent record."
            ),
            tags$li(
              "Monthly flows are propagated downstream along hydrologically ",
              "similar segments (based on modeled mean annual flow), stopping ",
              "at large changes in flow or at new gages."
            ),
            tags$li(
              "At confluences, flows from multiple upstream gaged branches ",
              "are summed to represent the combined segment."
            )
          ),
          h4("Wastewater accumulation (summary)"),
          tags$ul(
            tags$li(
              "DMR-reported effluent flows are converted to cfs and averaged ",
              "by facility, COMID, and month, collapsing multiple outfalls per ",
              "facility–COMID combination."
            ),
            tags$li(
              "Wastewater flows are summed for all WWTPs mapped to the same ",
              "COMID and accumulated downstream using the NHDPlus flow network."
            ),
            tags$li(
              "For each segment and month, % wastewater is computed using ",
              "either the gage-based or NHDPlus-based denominator."
            )
          )
        )
      )
    )
  )
)

# --- SERVER ------------------------------------------------------------------
server <- function(input, output, session) {
  # ---- CEJST TRACTS are already prepared globally (tracts_sf, 2010 + CEJST) -
  
  # ---- GAGES (markers; monthly stats) ---------------------------------------
  usgs_gages <- readr::read_csv(
    '/Users/kylieboenischoakes/Library/CloudStorage/OneDrive-UCB-O365/General/Boenisch-Oakes, Kylie/Research/Chapter 4/CO_Seasonal_Flow_Summary_Nov2025.csv',
    show_col_types = FALSE
  )
  
  safe_round <- function(x) ifelse(is.finite(x), round(x, 1), "NA")
  pal        <- colorNumeric(palette = "plasma", domain = c(0, 100), na.color = "transparent")
  
  # Build popup string per gage with monthly mean±sd and low/high
  usgs_gages$popup_str <- sapply(seq_len(nrow(usgs_gages)), function(i) {
    lines <- sapply(mon_codes, function(mm) {
      paste0(
        month_labels[mm], " mean±sd: ",
        safe_round(usgs_gages[[paste0("mean_cfs_", mm)]][i]), " cfs ",
        "(sd ",  safe_round(usgs_gages[[paste0("sd_cfs_",   mm)]][i]), "; ",
        "low ", safe_round(usgs_gages[[paste0("low_cfs_",  mm)]][i]), ", ",
        "high ",safe_round(usgs_gages[[paste0("high_cfs_", mm)]][i]), ")"
      )
    })
    paste0(
      "<b>", usgs_gages$station_nm[i], "</b> (", usgs_gages$site_no[i], ")<br>",
      paste(lines, collapse = "<br>"), "<br><br>",
      "<i>Years: ", usgs_gages$start_year[i], "–", usgs_gages$end_year[i],
      ", N = ", usgs_gages$n_obs[i], "</i>"
    )
  })
  
  usgs_gages_sf <- sf::st_as_sf(usgs_gages, coords = c("dec_long_va", "dec_lat_va"), crs = 4326)
  
  # Ensure contributors_str exists
  if (!"contributors_str" %in% names(flowlines)) flowlines$contributors_str <- ""
  
  # Helper: wrap WWTP contributor labels in a collapsible <details> block
  contrib_block <- function(x) {
    ifelse(!is.na(x) & nzchar(x),
           paste0(
             "<details><summary style='cursor:pointer; color:#1E90FF; font-weight:bold; text-decoration:underline;'>",
             "Show WWTP Contributors</summary>",
             "<div style='margin-left:10px;'>", x, "</div></details><br>"
           ),
           ""
    )
  }
  
  # Column selector for map: which %WW column to use based on denominator source
  cols_for <- reactive({
    m <- input$month
    if (input$src == "Gage-based") {
      list(pct = paste0("pct_mean_", m))
    } else {
      list(pct = paste0("pct_mean_", m, "_nhd"))
    }
  })
  
  # Filtered flowlines (Map tab: keep full set)
  filtered_flowlines <- reactive({
    flowlines
  })
  
  # ---- Precompute flowlines–CEJST join for equity tab ----------------------
  flowlines_4326 <- sf::st_transform(flowlines, 4326)
  fl_cejst_sf <- sf::st_join(
    flowlines_4326,
    tracts_sf,   # includes GEOID, rurality, and all CEJST variables
    left = TRUE
  )
  fl_cejst <- fl_cejst_sf %>% sf::st_drop_geometry()
  
  # Populate CEJST variable choices (numeric, non-percentile) + rurality
  observe({
    cejst_num_all <- names(cejst)[sapply(cejst, is.numeric)]
    
    # keep only "raw" numeric variables (no percentile-like names)
    cejst_num_raw <- cejst_num_all[!grepl("percentile", cejst_num_all, ignore.case = TRUE) &
                                     !grepl("pct_", cejst_num_all, ignore.case = TRUE) &
                                     !grepl("_pct$", cejst_num_all, ignore.case = TRUE)]
    # explicitly drop wastewater_pct if present (it's a percentile)
    cejst_num_raw <- setdiff(cejst_num_raw, "wastewater_pct")
    
    if (length(cejst_num_raw) == 0) {
      cejst_num_raw <- cejst_num_all  # fallback, just in case
    }
    
    # Build values + labels (Rurality gets a capital R)
    if ("rurality" %in% names(cejst)) {
      var_values <- c("rurality", cejst_num_raw)
      var_labels <- c("Rurality", cejst_num_raw)
    } else {
      var_values <- cejst_num_raw
      var_labels <- cejst_num_raw
    }
    
    updateSelectInput(
      session, "cejst_var_box",
      choices  = stats::setNames(var_values, var_labels),
      selected = var_values[1]
    )
  })
  
  # ---- BASE MAP (Map tab) ----------------------------------------------------
  output$map <- renderLeaflet({
    leaflet(options = leafletOptions(preferCanvas = TRUE)) %>%
      addProviderTiles(providers$CartoDB.Positron, group = "Base") %>%
      
      # Static markers
      addCircleMarkers(
        data  = geocoded_dwtp,
        lng   = ~Longitude, lat = ~Latitude,
        popup = ~paste0("<b>", `PWS Name`, "</b><br>Pop: ", `Population Served`,
                        "<br>Source: ", `Primary Source`),
        radius = 6, color = "blue", fillOpacity = 0.8, group = "DWTP"
      ) %>%
      addCircleMarkers(
        data  = wwtp_pts,
        popup = ~paste0("<b>", Facility, "</b><br>Design Flow: ", DesignFlow, " MGD"),
        radius = 6, color = "brown", fillOpacity = 0.8, group = "WWTP"
      ) %>%
      addCircleMarkers(
        data   = usgs_gages_sf,
        radius = 5, color = "black", fillOpacity = 1, stroke = TRUE, weight = 1,
        label  = ~station_nm,
        popup  = ~popup_str,
        group  = "USGS Gages"
      ) %>%
      
      addLayersControl(
        overlayGroups = c("Streams","DWTP","WWTP","USGS Gages"),
        options = layersControlOptions(collapsed = TRUE, autoZIndex = TRUE)
      ) %>%
      addControl(
        position = "bottomright",
        html = HTML('
          <div style="background: white; padding: 4px; border-radius: 4px;
                      box-shadow: 0 0 2px rgba(0,0,0,0.2); font-size: 13px;
                      width: 200px; margin-top:6px;">
            <div style="font-weight: bold; margin-bottom: 3px;">Infrastructure</div>
            <div><span style="display:inline-block;width:10px;height:10px;background:blue;
                              margin-right:6px;border-radius:50%;"></span>Drinking Water Plant</div>
            <div><span style="display:inline-block;width:10px;height:10px;background:brown;
                              margin-right:6px;border-radius:50%;"></span>Wastewater Outfall</div>
            <div><span style="display:inline-block;width:10px;height:10px;background:black;
                              margin-right:6px;border-radius:50%;"></span>USGS Gage</div>
          </div>')
      ) %>%
      addControl(
        position = "bottomright",
        html = HTML('
          <div style="background: white; padding: 4px; border-radius: 4px;
                      box-shadow: 0 0 2px rgba(0,0,0,0.2); font-size: 13px;
                      width: 160px; margin-top:6px;">
            <div style="font-weight: bold; margin-bottom: 3px;">% Wastewater</div>
            <div style="display: flex; align-items: center;">
              <div style="flex-grow: 1; height: 8px;
                          background: linear-gradient(to right, black, purple, red, orange, yellow);"></div>
            </div>
            <div style="display: flex; justify-content: space-between; margin-top: 2px;">
              <span>0</span><span>20</span><span>40</span><span>60</span><span>80</span><span>100</span>
            </div>
          </div>')
      )
  })
  
  # ---- RESET MAP VIEW -------------------------------------------------------
  observeEvent(input$reset_map, {
    bb <- sf::st_bbox(flowlines)
    leafletProxy("map") %>%
      fitBounds(
        lng1 = bb["xmin"],
        lat1 = bb["ymin"],
        lng2 = bb["xmax"],
        lat2 = bb["ymax"]
      )
  })
  
  # ---- STREAMS LAYER UPDATE (Map tab) --------------------------------------
  observeEvent(list(input$src, input$month), {
    spec <- cols_for()
    dat  <- filtered_flowlines()
    m    <- input$month                  # "01"–"12"
    mlab <- month_labels[m]              # "January", ...
    
    vals <- dat[[spec$pct]]
    
    dat$._color <- ifelse(
      is.na(vals),
      "#d9d9d9",         # light gray for NA
      pal(vals)
    )
    
    if (input$src == "Gage-based") {
      ww_mean_col <- paste0("WW_cum_mean_", m)
      ww_low_col  <- paste0("WW_cum_low_",  m)
      ww_high_col <- paste0("WW_cum_high_", m)
      sd_col      <- paste0("WW_cum_sd_",   m)
      
      pct_mean_col <- paste0("pct_mean_", m)
      pct_min_col  <- paste0("pct_min_",  m)
      pct_max_col  <- paste0("pct_max_",  m)
      
      dat$popup_tmp <- paste0(
        "<b>Hydroseq:</b> ", dat$Hydroseq, "<br><br>",
        "<b>", mlab, " WW Flow (mean±sd):</b> ",
        safe_round(dat[[ww_mean_col]]), " cfs",
        " (sd ", safe_round(dat[[sd_col]]),
        "; low ",  safe_round(dat[[ww_low_col]]),
        ", high ", safe_round(dat[[ww_high_col]]), ")<br><br>",
        "<b>", mlab, " % Wastewater (Gage-based):</b><br>",
        "mean/min/max: ",
        safe_round(dat[[pct_mean_col]]), "% / ",
        safe_round(dat[[pct_min_col]]),  "% / ",
        safe_round(dat[[pct_max_col]]),  "%<br><br>",
        ifelse(!is.na(dat$start_year),
               paste0("<i>Gage years: ", dat$start_year, "–", dat$end_year,
                      ", N = ", dat$n_obs, "</i><br>"), ""),
        ifelse(!is.na(dat$gage_used),
               paste0("<b>Gage used:</b> ", dat$gage_used, "<br>"), ""),
        ifelse(!is.na(dat$flow_source),
               paste0("<b>Flow source:</b> ", dat$flow_source, "<br>"), ""),
        contrib_block(dat[[paste0("contributors_html_", m)]])
      )
    } else {
      q_nhd_col    <- paste0("QE_", m, "_nhd")
      pct_mean_nhd <- paste0("pct_mean_", m, "_nhd")
      
      dat$popup_tmp <- paste0(
        "<b>Hydroseq:</b> ", dat$Hydroseq, "<br><br>",
        "<b>", mlab, " NHDPlus flow:</b> ",
        safe_round(dat[[q_nhd_col]]), " cfs<br><br>",
        "<b>", mlab, " % Wastewater (NHDPlus-based):</b><br>",
        "mean: ", safe_round(dat[[pct_mean_nhd]]), "%<br><br>",
        contrib_block(dat[[paste0("contributors_html_", m)]])
      )
    }
    
    leafletProxy("map") %>%
      clearGroup("Streams") %>%
      addPolylines(
        data   = dat,
        weight = ~scales::rescale(log1p(QE_MA), to = c(0.2, 4)),
        color  = ~._color,
        opacity = 0.85,
        popup   = dat$popup_tmp,
        popupOptions = popupOptions(maxWidth = 600),
        group   = "Streams"
      )
  })
  
  # ================= CEJST & EQUITY TAB LOGIC ===============================
  # Summarize tract-level exposure for selected month & source (with rurality filter)
  cejst_summary <- reactive({
    req(input$cejst_month, input$cejst_src)
    
    m <- input$cejst_month
    colname <- if (input$cejst_src == "Gage-based") {
      paste0("pct_mean_", m)
    } else {
      paste0("pct_mean_", m, "_nhd")
    }
    
    dat <- fl_cejst
    if (!colname %in% names(dat)) return(NULL)
    
    # Apply rurality filter if requested
    if (!is.null(input$rurality) && input$rurality != "All") {
      if ("rurality" %in% names(dat)) {
        dat <- dat %>% dplyr::filter(rurality == input$rurality)
      } else {
        dat <- dat %>% dplyr::filter(FALSE)
      }
    }
    
    dat <- dat %>%
      dplyr::mutate(pct = .data[[colname]]) %>%
      dplyr::filter(is.finite(pct), !is.na(GEOID))
    
    cejst_num_cols <- names(cejst)[sapply(cejst, is.numeric)]
    
    summarised <- dat %>%
      dplyr::group_by(GEOID) %>%
      dplyr::summarise(
        n_segments = dplyr::n(),
        median_pct = stats::median(pct, na.rm = TRUE),
        p90_pct    = stats::quantile(pct, 0.9, na.rm = TRUE),
        max_pct    = max(pct, na.rm = TRUE),
        dplyr::across(
          dplyr::all_of(cejst_num_cols),
          ~ dplyr::first(.x),
          .names = "{.col}"
        ),
        rurality   = dplyr::first(rurality),
        .groups    = "drop"
      )
    
    summarised
  })
  
  # Build binned data for boxplot + stats (shared logic)
  cejst_binned <- reactive({
    tab <- cejst_summary()
    req(tab)
    
    var <- input$cejst_var_box
    req(!is.null(var), var %in% names(tab) | var == "rurality")
    
    # ---- Case 1: rurality as the "variable" (categorical) -------------------
    if (identical(var, "rurality")) {
      df <- tab %>%
        dplyr::select(GEOID, median_pct, rurality) %>%
        dplyr::filter(!is.na(rurality))
      
      # treat rurality as the grouping variable directly
      # use a consistent order if possible
      df$var_bin <- factor(
        df$rurality,
        levels = c("Urban", "Suburban", "Rural")
      )
      
      med_df <- df %>%
        dplyr::group_by(var_bin) %>%
        dplyr::summarise(
          med_pct = stats::median(median_pct, na.rm = TRUE),
          .groups = "drop"
        )
      
      return(list(df = df, med_df = med_df))
    }
    
    # ---- Case 2: numeric CEJST variable, binned into ranges -----------------
    df <- tab %>%
      dplyr::select(GEOID, median_pct, !!var := .data[[var]]) %>%
      dplyr::filter(is.finite(.data[[var]]))
    
    req(nrow(df) > 0)
    
    # Number of bins
    nb <- input$cejst_nbins
    nb <- max(2, min(6, nb))
    
    # If variable is constant, just one bin "All tracts"
    if (length(unique(df[[var]])) == 1) {
      df$var_bin <- factor("All tracts")
    } else {
      probs  <- seq(0, 1, length.out = nb + 1)
      brks   <- stats::quantile(df[[var]], probs = probs, na.rm = TRUE)
      brks   <- unique(brks)
      
      if (length(brks) <= 2) {
        df$var_bin <- factor("All tracts")
      } else {
        k <- length(brks) - 1
        
        # Build labels "[a, b]" with numeric ranges
        lefts  <- brks[-length(brks)]
        rights <- brks[-1]
        bin_labels <- paste0("[", round(lefts, 2), ", ", round(rights, 2), "]")
        
        # Tag lowest / highest bins to help interpretation
        if (k >= 1) bin_labels[1] <- paste0(bin_labels[1], " (lowest)")
        if (k >= 2) bin_labels[k] <- paste0(bin_labels[k], " (highest)")
        
        df$var_bin <- cut(
          df[[var]],
          breaks = brks,
          include.lowest = TRUE,
          labels = bin_labels
        )
      }
    }
    
    # Compute median %WW per bin for labeling
    med_df <- df %>%
      dplyr::group_by(var_bin) %>%
      dplyr::summarise(
        med_pct = stats::median(median_pct, na.rm = TRUE),
        .groups = "drop"
      )
    
    list(df = df, med_df = med_df)
  })
  
  
  # Boxplot of tract-level median %WW by bins of chosen CEJST variable
  output$cejst_boxplot <- renderPlot({
    binned <- cejst_binned()
    df     <- binned$df
    med_df <- binned$med_df
    
    var <- input$cejst_var_box
    
    # ---- Plot when rurality is chosen --------------------------------------
    if (identical(var, "rurality")) {
      ggplot(df, aes(x = var_bin, y = median_pct, fill = var_bin)) +
        geom_boxplot() +
        geom_text(
          data = med_df,
          aes(
            x = var_bin,
            y = med_pct,
            label = paste0("Median: ", round(med_pct, 1), "%")
          ),
          vjust = -0.6,
          size  = 4.2,
          fontface = "bold"
        ) +
        labs(
          x = "Rurality category",
          y = "% wastewater (median of intersecting segments)",
          title = paste0(
            "Tract-level % wastewater by Rurality (",
            month_labels[input$cejst_month], ", ",
            ifelse(input$cejst_src == "Gage-based", "gage-based", "NHDPlus-based"),
            " denominator)"
          )
        ) +
        theme_minimal(base_size = 15) +
        theme(
          legend.position = "none",
          axis.text.x = element_text(
            angle = 0, hjust = 0.5,
            size  = 13,
            face  = "bold"
          ),
          axis.text.y = element_text(size = 13, face = "bold"),
          axis.title  = element_text(size = 15, face = "bold"),
          plot.title  = element_text(size = 16, face = "bold")
        )
    } else {
      # ---- Plot for numeric CEJST variables (binned) -----------------------
      ggplot(df, aes(x = var_bin, y = median_pct, fill = var_bin)) +
        geom_boxplot() +
        geom_text(
          data = med_df,
          aes(
            x = var_bin,
            y = med_pct,
            label = paste0("Median: ", round(med_pct, 1), "%")
          ),
          vjust = -0.6,
          size  = 4.2,
          fontface = "bold"
        ) +
        labs(
          x = paste0(
            "Bins of ", var,
            " (tract-level CEJST indicator; labels are value ranges)"
          ),
          y = "% wastewater (median of intersecting segments)",
          title = paste0(
            "Tract-level % wastewater by binned ",
            var, " (",
            month_labels[input$cejst_month], ", ",
            ifelse(input$cejst_src == "Gage-based", "gage-based", "NHDPlus-based"),
            " denominator)"
          )
        ) +
        theme_minimal(base_size = 15) +
        theme(
          legend.position = "none",
          axis.text.x = element_text(
            angle = 25, hjust = 1,
            size  = 13,
            face  = "bold"
          ),
          axis.text.y = element_text(size = 13, face = "bold"),
          axis.title  = element_text(size = 15, face = "bold"),
          plot.title  = element_text(size = 16, face = "bold")
        )
    }
  })
  
  # Stats output: are CEJST bins significantly different?
  output$cejst_stats <- renderPrint({
    binned <- cejst_binned()
    df <- binned$df
    
    # drop any unused levels
    df$var_bin <- droplevels(df$var_bin)
    
    # need at least 2 bins with some data
    if (length(levels(df$var_bin)) < 2) {
      cat("Only one bin contains data; cannot compare bins statistically.\n")
      return(invisible(NULL))
    }
    
    # If some bins have very few tracts, warn but still run
    counts <- table(df$var_bin)
    
    cat("Number of tracts per bin:\n")
    print(counts)
    cat("\n")
    
    # Kruskal–Wallis test (nonparametric ANOVA)
    kw <- try(kruskal.test(median_pct ~ var_bin, data = df), silent = TRUE)
    if (inherits(kw, "try-error")) {
      cat("Could not compute Kruskal–Wallis test.\n")
      return(invisible(NULL))
    }
    
    cat("Kruskal–Wallis test for differences in % wastewater between bins:\n")
    cat(sprintf("  chi-squared = %.3f, df = %d, p-value = %.3e\n\n",
                kw$statistic, kw$parameter, kw$p.value))
    
    if (kw$p.value < 0.05) {
      cat("Result: p < 0.05 → at least one bin differs significantly in % wastewater.\n")
      cat("Pairwise comparisons (Wilcoxon, BH-adjusted p-values):\n\n")
      
      pw <- try(
        pairwise.wilcox.test(df$median_pct, df$var_bin, p.adjust.method = "BH"),
        silent = TRUE
      )
      
      if (!inherits(pw, "try-error")) {
        pmat <- pw$p.value
        
        # format p-values in scientific notation
        fmt_pmat <- pmat
        if (!is.null(pmat)) {
          fmt_pmat[] <- ifelse(
            is.na(pmat),
            NA,
            formatC(pmat, format = "e", digits = 2)
          )
        }
        
        print(fmt_pmat, quote = FALSE)
      } else {
        cat("  Could not compute pairwise Wilcoxon tests.\n")
      }
    } else {
      cat("Result: p ≥ 0.05 → no strong evidence that bins differ in % wastewater.\n")
    }
  })
}

# --- Launch App -------------------------------------------------------------
shinyApp(ui = ui, server = server)

