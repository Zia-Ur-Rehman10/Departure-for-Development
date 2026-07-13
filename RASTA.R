# ══════════════════════════════════════════════════════════════════════════
# RASTA.R — Data preparation
# Pakistan Overseas Labour Emigration & Workers Remittances: 1971–2026
#
# DEPLOYMENT NOTES:
# All paths are relative to the app directory (the folder containing app.R
# and RASTA.R). For shinyapps.io deployment the folder structure must be:
#
#   <app_dir>/
#     app.R
#     RASTA.R
#     BEOE Data/
#         Occupation Wise Emigrationsxls.xls
#         Category Wise Emigrations.xls
#         Coutnry Wise Emigrations.xls
#         District Wise Emigrations.xls
#         Province Wise Emigrations.xls
#         Protectorate Wise Emigrations.xls
#     Remittances Data/
#         Country wise Workers Remittances Clean.csv
#     data/
#       gadm/
#         pak_prov.rds   ← run save_gadm.R once locally to create these
#         pak_dist.rds
#
# Run save_gadm.R ONCE locally to create pak_prov.rds and pak_dist.rds,
# then include them in the data/gadm/ folder before deploying.
# ══════════════════════════════════════════════════════════════════════════

library(tidyverse)
library(readxl)
library(lubridate)
library(zoo)
library(scales)
library(sf)
library(RColorBrewer)

# ══════════════════════════════════════════════════════════════════════════
# RESOLVE APP DIRECTORY (works locally and on shinyapps.io)
# ══════════════════════════════════════════════════════════════════════════

resolve_app_dir <- function() {
  candidates <- character()
  
  if (exists("rasta_app_dir") && nzchar(rasta_app_dir)) {
    candidates <- c(candidates, normalizePath(rasta_app_dir, winslash = "/", mustWork = FALSE))
  }
  
  wd <- normalizePath(getwd(), winslash = "/", mustWork = FALSE)
  if (nzchar(wd)) candidates <- c(candidates, wd)
  
  
  
  src_file <- tryCatch(sys.frames()[[1]]$ofile, error = function(e) NULL)
  if (!is.null(src_file) && nzchar(src_file)) {
    candidates <- c(candidates, normalizePath(dirname(src_file), winslash = "/", mustWork = FALSE))
  }
  
  candidates <- unique(candidates[nzchar(candidates)])
  for (cand in candidates) {
    if (file.exists(file.path(cand, "app.R")) || file.exists(file.path(cand, "RASTA.R")) || dir.exists(file.path(cand, "data"))) {
      return(cand)
    }
  }
  
  wd
}

app_dir <- resolve_app_dir()

# Helper — build path relative to app dir
p <- function(...) file.path(app_dir, ...)

beoe_path <- p("BEOE Data")
rem_path  <- p("Remittances Data")
gadm_path <- p("data", "gadm")

safe_rescale <- function(x, to = c(0, 100)) {
  x <- as.numeric(x)
  rng <- range(x, na.rm = TRUE)
  if (!all(is.finite(rng)) || diff(rng) == 0) {
    return(rep(mean(to), length(x)))
  }
  scales::rescale(x, to = to, from = rng)
}

gini_from_vec <- function(x) {
  x <- sort(as.numeric(x))
  x <- x[is.finite(x) & x >= 0]
  n <- length(x)
  if (n < 2 || sum(x) <= 0) return(NA_real_)
  sum((2 * seq_len(n) - n - 1) * x) / (n * sum(x))
}

top_share_pct <- function(x, n) {
  x <- sort(as.numeric(x), decreasing = TRUE)
  x <- x[is.finite(x) & x >= 0]
  if (length(x) == 0 || sum(x) <= 0) return(NA_real_)
  sum(head(x, min(n, length(x)))) / sum(x) * 100
}

cagr_from_vec <- function(x) {
  x <- as.numeric(x)
  x <- x[is.finite(x) & x > 0]
  if (length(x) < 2) return(NA_real_)
  (tail(x, 1) / head(x, 1))^(1 / (length(x) - 1)) - 1
}

# ══════════════════════════════════════════════════════════════════════════
# SECTION 1: OCCUPATION-WISE DATA
# ══════════════════════════════════════════════════════════════════════════

occ_raw <- read_excel(
  file.path(beoe_path, "Occupation Wise Emigrationsxls.xls"),
  sheet     = "Occupation Wise 1971-2026",
  skip      = 4,
  col_names = c("year", "channel", "highly_qualified", "highly_skilled",
                "skilled", "semi_skilled", "unskilled", "total")
)

occ_clean <- occ_raw %>%
  mutate(year_num = suppressWarnings(as.numeric(year))) %>%
  fill(year_num, .direction = "down") %>%
  filter(!is.na(year_num)) %>%
  mutate(
    year    = as.integer(year_num),
    channel = case_when(
      is.na(channel)               ~ "Total",
      str_detect(channel, "BE&OE") ~ "BE&OE",
      str_detect(channel, "OEC")   ~ "OEC",
      str_detect(channel, "Total") ~ "Total",
      TRUE                         ~ "Total"
    )
  ) %>%
  filter(!str_detect(as.character(year), "^NA$")) %>%
  mutate(across(highly_qualified:total, ~suppressWarnings(as.numeric(.)))) %>%
  select(-year_num)

occ_totals <- occ_clean %>%
  filter(channel == "Total") %>%
  select(-channel)

occ_long <- occ_totals %>%
  pivot_longer(highly_qualified:unskilled,
               names_to = "skill_group", values_to = "workers") %>%
  mutate(
    skill_label = recode(skill_group,
                         "highly_qualified" = "Highly Qualified",
                         "highly_skilled"   = "Highly Skilled",
                         "skilled"          = "Skilled",
                         "semi_skilled"     = "Semi-Skilled",
                         "unskilled"        = "Unskilled"),
    skill_label = factor(skill_label,
                         levels = c("Highly Qualified","Highly Skilled",
                                    "Skilled","Semi-Skilled","Unskilled"))
  )

# ══════════════════════════════════════════════════════════════════════════
# SECTION 2: PROVINCE LABELS
# ══════════════════════════════════════════════════════════════════════════

province_labels <- c(
  "federal"          = "Federal",
  "punjab"           = "Punjab",
  "sindh"            = "Sindh",
  "kpk"              = "KPK",
  "baluchistan"      = "Baluchistan",
  "ajk"              = "AJK",
  "gilgit_baltistan" = "Gilgit-Baltistan",
  "tribal_area"      = "Tribal Area"
)

# ══════════════════════════════════════════════════════════════════════════
# SECTION 3: REMITTANCES DATA
# ══════════════════════════════════════════════════════════════════════════

rem_raw <- read_csv(
  file.path(rem_path, "Country wise Workers Remittances Clean.csv"),
  show_col_types = FALSE
)
colnames(rem_raw)[1] <- "ITEMS"
rem_raw <- rem_raw %>%
  filter(!is.na(ITEMS), str_squish(ITEMS) != "", str_squish(ITEMS) != "nan")

rem_classified <- rem_raw %>%
  mutate(
    leading_dots = nchar(str_extract(ITEMS, "^\\.+")) %>% replace_na(0),
    row_type = case_when(
      str_squish(ITEMS) == "Total" ~ "total",
      leading_dots <= 6            ~ "level1",
      TRUE                         ~ "level2"
    ),
    country_raw = ITEMS %>%
      str_remove_all("^\\.+\\s*") %>%
      str_remove("^\\d+\\s+") %>%
      str_squish(),
    country = country_raw %>%
      str_replace("^U\\.K\\.$",            "United Kingdom") %>%
      str_replace("^U\\.A\\.E\\.$",        "UAE")            %>%
      str_replace("^Other GCC Countries$", "Other GCC")      %>%
      str_replace("^Netherland$",          "Netherlands")    %>%
      str_squish()
  ) %>%
  mutate(country = if_else(
    country == "Others" & row_type == "level2", "UAE Other", country))

region_lookup <- tribble(
  ~country,          ~region,
  "Saudi Arabia",    "GCC",   "UAE",            "GCC",
  "Dubai",           "GCC",   "Abu Dhabi",      "GCC",
  "Sharjah",         "GCC",   "UAE Other",      "GCC",
  "Other GCC",       "GCC",   "Bahrain",        "GCC",
  "Kuwait",          "GCC",   "Qatar",          "GCC",
  "Oman",            "GCC",   "EU Countries",   "EU",
  "Germany",         "EU",    "France",         "EU",
  "Netherlands",     "EU",    "Spain",          "EU",
  "Italy",           "EU",    "Greece",         "EU",
  "Sweden",          "EU",    "Denmark",        "EU",
  "Ireland",         "EU",    "Belgium",        "EU",
  "United Kingdom",  "Europe","Norway",         "Europe",
  "Switzerland",     "Europe","USA",            "North America",
  "Canada",          "North America",
  "Malaysia",        "Asia",  "Japan",          "Asia",
  "South Korea",     "Asia",  "Australia",      "Oceania",
  "South Africa",    "Africa","Other Countries","Other"
)

rem_long <- rem_classified %>%
  pivot_longer(
    cols      = -c(ITEMS, leading_dots, row_type, country_raw, country),
    names_to  = "period",
    values_to = "remittance_musd"
  ) %>%
  mutate(
    remittance_musd = suppressWarnings(as.numeric(remittance_musd)),
    date            = my(period),
    cal_year        = year(date),
    month_num       = month(date),
    month_abbr      = as.character(month(date, label = TRUE, abbr = TRUE)),
    fiscal_year     = if_else(month_num >= 7L, cal_year + 1L, cal_year)
  ) %>%
  left_join(region_lookup, by = "country")

rem_annual_level1 <- rem_long %>%
  filter(row_type == "level1") %>%
  group_by(country, region, fiscal_year) %>%
  summarise(remittance_musd = sum(remittance_musd, na.rm = TRUE),
            n_months = n(), .groups = "drop")

rem_annual_total <- rem_long %>%
  filter(row_type == "total") %>%
  group_by(fiscal_year) %>%
  summarise(total_musd = sum(remittance_musd, na.rm = TRUE),
            n_months = n(), .groups = "drop") %>%
  mutate(total_billion_usd = round(total_musd / 1000, 4),
         partial_fy = n_months < 12)

remittance_clean <- rem_annual_level1 %>%
  mutate(partial_fy = n_months < 12) %>%
  select(fiscal_year, country, region, remittance_musd, n_months, partial_fy) %>%
  arrange(fiscal_year, region, country)

rem_heatmap_data <- rem_long %>%
  filter(row_type == "total", fiscal_year >= 2000) %>%
  mutate(fy_month = if_else(month_num >= 7L, month_num - 6L, month_num + 6L)) %>%
  group_by(fiscal_year, month_num, month_abbr, fy_month) %>%
  summarise(remittance_musd = sum(remittance_musd, na.rm = TRUE), .groups = "drop") %>%
  arrange(fy_month)

# ══════════════════════════════════════════════════════════════════════════
# SECTION 4: BEOE DIMENSION DATASETS
# ══════════════════════════════════════════════════════════════════════════

build_colnames_typeA <- function(header_row, subheader_row, id_cols) {
  cols <- character(length(header_row))
  current_year <- NA_character_
  for (i in seq_len(id_cols)) cols[i] <- c("serial","entity")[i]
  for (i in (id_cols + 1):length(header_row)) {
    h <- ifelse(is.na(header_row[i]),"",str_squish(as.character(header_row[i])))
    h <- str_replace(h,"^(\\d{4})\\.0$","\\1")
    if (h != "" && h != "NA" && h != "nan") current_year <- str_squish(h)
    s <- ifelse(is.na(subheader_row[i]),"",str_squish(as.character(subheader_row[i])))
    sub_label <- case_when(
      str_detect(s,"(?i)BE.*OE") ~ "beoec",
      str_detect(s,"(?i)^OEC$")  ~ "oec",
      TRUE                       ~ "total")
    cols[i] <- paste0(current_year,"__",sub_label)
  }
  make.unique(cols, sep = "_")
}

clean_typeA <- function(filepath, sheet, hrow, srow, dstart,
                        ecol, skip_last = 1) {
  raw  <- read_excel(filepath, sheet = sheet,
                     col_names = FALSE, col_types = "text")
  cns  <- build_colnames_typeA(
    as.character(unlist(raw[hrow,])),
    as.character(unlist(raw[srow,])), id_cols = 2)
  data <- raw %>% slice(dstart:(n() - skip_last))
  colnames(data) <- cns
  data %>%
    select(-starts_with("Total")) %>%
    mutate(across(everything(), as.character)) %>%
    filter(!is.na(entity),
           !str_detect(entity,"(?i)^total|^NA$|^nan$"),
           !is.na(serial)) %>%
    mutate(entity = str_squish(entity),
           serial = suppressWarnings(as.integer(serial))) %>%
    filter(!is.na(serial)) %>% select(-serial) %>%
    pivot_longer(-entity, names_to = "yc", values_to = "workers") %>%
    separate(yc, c("year_raw","channel"), sep = "__", fill = "right") %>%
    mutate(workers  = suppressWarnings(as.numeric(workers)),
           year_raw = str_squish(year_raw),
           channel  = replace_na(channel,"total")) %>%
    filter(!is.na(workers)) %>%
    rename(!!ecol := entity)
}

clean_province <- function(filepath, sheet) {
  raw <- read_excel(filepath, sheet = sheet, col_names = FALSE)
  cns <- c("year","drop","federal","punjab","sindh","kpk",
           "baluchistan","ajk","gilgit_baltistan","tribal_area","total")
  raw %>%
    slice(7:n()) %>% set_names(cns) %>% select(-drop) %>%
    filter(!str_detect(as.character(year),"(?i)^total|^NA$"), !is.na(year)) %>%
    mutate(
      channel = case_when(
        str_detect(as.character(year),"(?i)BE.*OE") ~ "beoec",
        str_detect(as.character(year),"(?i)OEC")    ~ "oec",
        TRUE                                         ~ "total"),
      year_num = suppressWarnings(as.integer(year))
    ) %>%
    fill(year_num, .direction = "down") %>%
    mutate(across(federal:total, ~suppressWarnings(as.numeric(.)))) %>%
    filter(!is.na(total)) %>%
    select(year = year_num, channel, federal:total) %>%
    pivot_longer(federal:tribal_area, names_to = "province", values_to = "workers")
}

cat_long <- clean_typeA(
  file.path(beoe_path,"Category Wise Emigrations.xls"),
  "CAT-WISE-1971-2026", 4,5,6,"category",1)

country_raw  <- read_excel(
  file.path(beoe_path,"Coutnry Wise Emigrations.xls"),
  sheet = "Country-wise 1971-2026", col_names = FALSE, col_types = "text")
col_names_cw <- build_colnames_typeA(
  as.character(unlist(country_raw[5,])),
  as.character(unlist(country_raw[6,])), id_cols = 2)

country_long <- country_raw %>%
  slice(7:(n()-41)) %>% setNames(col_names_cw) %>%
  select(-starts_with("Total")) %>%
  mutate(across(everything(), as.character)) %>%
  filter(!is.na(entity),!str_detect(entity,"(?i)^total|^NA$|^nan$"),
         !is.na(serial),serial != "NA",serial != "nan") %>%
  mutate(entity = str_squish(entity),
         serial = suppressWarnings(as.integer(serial))) %>%
  filter(!is.na(serial)) %>% select(-serial) %>%
  pivot_longer(-entity, names_to = "yc", values_to = "workers") %>%
  separate(yc, c("year_raw","channel"), sep = "__", fill = "right") %>%
  mutate(workers  = suppressWarnings(as.numeric(workers)),
         year_raw = str_squish(year_raw),
         channel  = replace_na(channel,"total")) %>%
  filter(!is.na(workers)) %>% rename(country = entity)

district_long <- clean_typeA(
  file.path(beoe_path,"District Wise Emigrations.xls"),
  "1981-2026", 2,3,4,"district",1)

province_long <- clean_province(
  file.path(beoe_path,"Province Wise Emigrations.xls"),
  "Province Wise 1981-2026")

# Totals
cat_totals <- cat_long %>%
  filter(channel=="total",!str_detect(year_raw,"-")) %>%
  mutate(year=as.integer(year_raw)) %>% filter(!is.na(year))

country_totals <- country_long %>%
  filter(channel %in% c("total", "total_1"),
         !str_detect(year_raw, "-")) %>%
  group_by(country, year_raw) %>%
  summarise(
    workers = max(workers, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(year = as.integer(year_raw)) %>%
  filter(!is.na(year))

district_totals <- district_long %>%
  filter(channel=="total",!str_detect(year_raw,"-")) %>%
  mutate(year=as.integer(year_raw)) %>% filter(!is.na(year))

# Current latest completed year in the BEOE dataset
Latest <- 2025

# Exclude incomplete future year
if (Latest > as.integer(format(Sys.Date(), "%Y"))) {
  Latest <- Latest - 1
}
# ════════════════════════════════════════════════════════════════════════
# DISTRICT MAP DATA
# Reconstructed after map refactor
# ════════════════════════════════════════════════════════════════════════

latest_year <- max(
  district_totals$year[district_totals$year < 2026],
  na.rm = TRUE
)
district_map_data <- district_totals %>%
  group_by(district) %>%
  summarise(
    total_workers  = sum(workers, na.rm = TRUE),
    
    workers_2019   = sum(workers[year == 2019], na.rm = TRUE),
    workers_2020   = sum(workers[year == 2020], na.rm = TRUE),
    
    recent_workers = sum(workers[year >= 2019], na.rm = TRUE),
    
    workers_latest = sum(workers[year == latest_year], na.rm = TRUE),
    
    .groups = "drop"
  ) %>%
  mutate(
    covid_drop_pct =
      if_else(workers_2019 > 0,
              (workers_2020 - workers_2019) /
                workers_2019 * 100,
              NA_real_),
    
    recovery_idx =
      if_else(workers_2019 > 0,
              workers_latest /
                workers_2019 * 100,
              NA_real_),
    
    growth_pct =
      if_else(workers_2019 > 0,
              (workers_latest - workers_2019) /
                workers_2019 * 100,
              NA_real_)
  ) %>%
  mutate(
    covid_drop_pct =
      ifelse(
        workers_2019 > 0,
        (workers_2020 - workers_2019) /
          workers_2019 * 100,
        NA_real_
      ),
    
    recovery_idx =
      ifelse(
        workers_2019 > 0,
        workers_latest / workers_2019 * 100,
        NA_real_
      ),
    
    growth_pct =
      ifelse(
        workers_2019 > 0,
        (workers_latest - workers_2019) /
          workers_2019 * 100,
        NA_real_
      )
  )
province_totals <- province_long %>%
  filter(channel=="total") %>%
  mutate(province_label = recode(province, !!!province_labels))

# ══════════════════════════════════════════════════════════════════════════
# SECTION 5: COUNTRY MATCH
# ══════════════════════════════════════════════════════════════════════════

country_match <- tribble(
  ~emig_country, ~rem_country,     ~region,
  "Saudi Arabia","Saudi Arabia",   "GCC",
  "U.A.E",       "UAE",            "GCC",
  "Kuwait",      "Kuwait",         "GCC",
  "Qatar",       "Qatar",          "GCC",
  "Bahrain",     "Bahrain",        "GCC",
  "Oman",        "Oman",           "GCC",
  "U.K",         "United Kingdom", "Europe",
  "U.S.A",       "USA",            "North America",
  "Malaysia",    "Malaysia",       "Asia",
  "Japan",       "Japan",          "Asia",
  "South Korea", "South Korea",    "Asia",
  "Canada",      "Canada",         "North America",
  "Germany",     "Germany",        "EU",
  "Norway",      "Norway",         "Europe",
  "Australia",   "Australia",      "Oceania"
)

# ══════════════════════════════════════════════════════════════════════════
# SECTION 6: MASTER PANEL
# ══════════════════════════════════════════════════════════════════════════

master_panel <- occ_totals %>%
  select(year, total_emigrants = total,
         highly_qualified, highly_skilled, skilled, semi_skilled, unskilled) %>%
  mutate(
    skilled_workers = highly_qualified + highly_skilled + skilled,
    skilled_share   = skilled_workers / total_emigrants * 100,
    unskilled_share = (semi_skilled + unskilled) / total_emigrants * 100
  ) %>%
  left_join(
    rem_annual_total %>% filter(!partial_fy) %>%
      select(fiscal_year, total_musd, total_billion_usd),
    by = c("year"="fiscal_year")
  ) %>%
  filter(!is.na(total_musd)) %>%
  arrange(year) %>%
  mutate(
    rem_per_emigrant = (total_musd * 1e6) / total_emigrants,
    yoy_emig = (total_emigrants-lag(total_emigrants))/lag(total_emigrants)*100,
    yoy_rem  = (total_musd-lag(total_musd))/lag(total_musd)*100,
    decade = case_when(
      year<1985~"1973-1984", year<1995~"1985-1994",
      year<2005~"1995-2004", year<2015~"2005-2014", TRUE~"2015-2025"),
    era = case_when(
      year<=1990~"Gulf Boom (1974-1990)",
      year<=2001~"Consolidation (1991-2001)",
      year<=2010~"Post-9/11 Growth (2002-2010)",
      year<=2019~"Acceleration (2011-2019)",
      TRUE~"COVID & Recovery (2020-2025)")
  )

# ══════════════════════════════════════════════════════════════════════════
# SECTION 7: REMITTANCE DECOMPOSITION
# ══════════════════════════════════════════════════════════════════════════

rem_decomp <- master_panel %>%
  arrange(year) %>%
  mutate(
    d_emig     = total_emigrants - lag(total_emigrants),
    d_intens   = rem_per_emigrant - lag(rem_per_emigrant),
    volume_eff = d_emig   * lag(rem_per_emigrant) / 1e6,
    intens_eff = d_intens * lag(total_emigrants)  / 1e6,
    total_chg  = total_musd - lag(total_musd)
  ) %>%
  filter(!is.na(volume_eff))

# ══════════════════════════════════════════════════════════════════════════
# SECTION 8: COUNTRY PANEL
# ══════════════════════════════════════════════════════════════════════════

country_panel <- country_totals %>%
  inner_join(country_match, by = c("country"="emig_country")) %>%
  rename(emigrants = workers, emig_country = country) %>%
  left_join(
    remittance_clean %>% filter(!partial_fy) %>%
      select(fiscal_year, rem_country=country, remittance_musd),
    by = c("year"="fiscal_year","rem_country")
  ) %>%
  filter(!is.na(remittance_musd), emigrants>0) %>%
  mutate(rem_per_emigrant = (remittance_musd*1e6)/emigrants)


# ══════════════════════════════════════════════════════════════════════════
# SECTION 8.5: DISTRICT TYPOLOGY & POLICY PRIORITY
# ══════════════════════════════════════════════════════════════════════════

district_typology_base <- district_map_data %>%
  filter(!is.na(recent_workers), recent_workers > 0, !is.na(recovery_idx)) %>%
  mutate(
    recovery_idx_display = pmin(recovery_idx, 300)
  )

district_x_med <- median(district_typology_base$recent_workers, na.rm = TRUE)
district_y_med <- median(district_typology_base$recovery_idx, na.rm = TRUE)

district_typology <- district_typology_base %>%
  mutate(
    volume_score   = safe_rescale(log10(recent_workers), to = c(0, 100)),
    recovery_score = safe_rescale(recovery_idx_display, to = c(0, 100)),
    priority_score = round(0.5 * volume_score + 0.5 * recovery_score, 1),
    typology = case_when(
      recent_workers >= district_x_med & recovery_idx >= district_y_med ~ "High Volume / High Recovery",
      recent_workers >= district_x_med & recovery_idx <  district_y_med ~ "High Volume / Low Recovery",
      recent_workers <  district_x_med & recovery_idx >= district_y_med ~ "Low Volume / High Recovery",
      TRUE ~ "Low Volume / Low Recovery"
    ),
    typology = factor(
      typology,
      levels = c(
        "High Volume / High Recovery",
        "High Volume / Low Recovery",
        "Low Volume / High Recovery",
        "Low Volume / Low Recovery"
      )
    ),
    priority_rank = dense_rank(desc(priority_score))
  ) %>%
  arrange(desc(priority_score))

# ══════════════════════════════════════════════════════════════════════════
# SECTION 8.6: CORRIDOR INTELLIGENCE & STABILITY
# ══════════════════════════════════════════════════════════════════════════

corridor_intel <- country_panel %>%
  group_by(rem_country, region) %>%
  summarise(
    years = n_distinct(year),
    start_year = min(year, na.rm = TRUE),
    end_year   = max(year, na.rm = TRUE),
    total_emigrants   = sum(emigrants, na.rm = TRUE),
    total_remittances = sum(remittance_musd, na.rm = TRUE),
    avg_emigrants   = mean(emigrants, na.rm = TRUE),
    avg_remittances = mean(remittance_musd, na.rm = TRUE),
    avg_yield       = mean(rem_per_emigrant, na.rm = TRUE),
    sd_emigrants    = sd(emigrants, na.rm = TRUE),
    sd_remittances  = sd(remittance_musd, na.rm = TRUE),
    sd_yield        = sd(rem_per_emigrant, na.rm = TRUE),
    latest_year     = max(year, na.rm = TRUE),
    latest_emigrants   = emigrants[which.max(year)],
    latest_remittances = remittance_musd[which.max(year)],
    base2019_emigrants   = emigrants[year == 2019][1],
    base2019_remittances = remittance_musd[year == 2019][1],
    .groups = "drop"
  ) %>%
  mutate(
    cv_emigrants   = sd_emigrants   / avg_emigrants,
    cv_remittances = sd_remittances / avg_remittances,
    cv_yield       = sd_yield       / avg_yield,
    volatility_score = rowMeans(
      cbind(cv_emigrants, cv_remittances, cv_yield),
      na.rm = TRUE
    ),
    stability_score = 100 - safe_rescale(volatility_score, to = c(0, 100)),
    volume_score    = safe_rescale(log10(avg_emigrants), to = c(0, 100)),
    value_score     = safe_rescale(log10(avg_remittances), to = c(0, 100)),
    yield_score     = safe_rescale(log10(avg_yield), to = c(0, 100)),
    recovery_idx    = if_else(
      !is.na(base2019_remittances) & base2019_remittances > 0,
      latest_remittances / base2019_remittances * 100,
      NA_real_
    ),
    emigrant_recovery_idx = if_else(
      !is.na(base2019_emigrants) & base2019_emigrants > 0,
      latest_emigrants / base2019_emigrants * 100,
      NA_real_
    ),
    trend_remittances = if_else(
      !is.na(base2019_remittances) & base2019_remittances > 0,
      (latest_remittances - base2019_remittances) / base2019_remittances * 100,
      NA_real_
    ),
    trend_emigrants = if_else(
      !is.na(base2019_emigrants) & base2019_emigrants > 0,
      (latest_emigrants - base2019_emigrants) / base2019_emigrants * 100,
      NA_real_
    ),
    priority_score = round(
      0.30 * volume_score +
        0.35 * value_score +
        0.20 * yield_score +
        0.15 * stability_score,
      1
    ),
    regime = case_when(
      avg_emigrants >= median(avg_emigrants, na.rm = TRUE) &
        avg_yield >= median(avg_yield, na.rm = TRUE) &
        volatility_score <= median(volatility_score, na.rm = TRUE) ~ "Stable high-value",
      avg_emigrants >= median(avg_emigrants, na.rm = TRUE) &
        avg_yield < median(avg_yield, na.rm = TRUE) ~ "High volume / low yield",
      avg_emigrants < median(avg_emigrants, na.rm = TRUE) &
        avg_yield >= median(avg_yield, na.rm = TRUE) ~ "Niche high-yield",
      TRUE ~ "Volatile / emerging"
    ),
    corridor_rank = dense_rank(desc(priority_score))
  ) %>%
  arrange(desc(priority_score))

# ══════════════════════════════════════════════════════════════════════════
# SECTION 8.7: POLICY PRIORITIZATION INDEX
# ══════════════════════════════════════════════════════════════════════════

district_policy_index <- district_typology %>%
  mutate(
    growth_score = safe_rescale(pmax(growth_pct, -100), to = c(0, 100)),
    policy_priority_index = round(
      0.30 * volume_score +
        0.30 * recovery_score +
        0.20 * growth_score +
        0.20 * safe_rescale(priority_score, to = c(0, 100)),
      1
    ),
    policy_band = case_when(
      policy_priority_index >= 75 ~ "Core priority",
      policy_priority_index >= 60 ~ "High priority",
      policy_priority_index >= 45 ~ "Watchlist",
      TRUE ~ "Lower priority"
    ),
    policy_band = factor(
      policy_band,
      levels = c("Core priority", "High priority", "Watchlist", "Lower priority")
    )
  )

district_policy_table <- district_policy_index %>%
  arrange(desc(policy_priority_index)) %>%
  slice_head(n = 20) %>%
  select(
    district,
    policy_band,
    typology,
    recent_workers,
    recovery_idx,
    growth_pct,
    priority_score,
    policy_priority_index
  )

# ══════════════════════════════════════════════════════════════════════════
# SECTION 8.8: INEQUALITY AND CONCENTRATION REPORTING
# ══════════════════════════════════════════════════════════════════════════

district_concentration_base <- district_map_data %>%
  filter(!is.na(total_workers), total_workers > 0) %>%
  arrange(total_workers)

district_gini <- gini_from_vec(district_concentration_base$total_workers)

district_top5_share  <- top_share_pct(district_concentration_base$total_workers, 5)
district_top10_share <- top_share_pct(district_concentration_base$total_workers, 10)
district_top20_share <- top_share_pct(district_concentration_base$total_workers, 20)

corridor_concentration_base <- corridor_intel %>%
  filter(!is.na(total_remittances), total_remittances > 0) %>%
  arrange(total_remittances)

corridor_gini <- gini_from_vec(corridor_concentration_base$total_remittances)

corridor_top3_share  <- top_share_pct(corridor_concentration_base$total_remittances, 3)
corridor_top5_share  <- top_share_pct(corridor_concentration_base$total_remittances, 5)
corridor_top10_share <- top_share_pct(corridor_concentration_base$total_remittances, 10)

concentration_report <- tibble(
  Series = c(
    rep("District emigration", 4),
    rep("Corridor remittances", 4)
  ),
  Metric = c(
    "Gini coefficient",
    "Top 5 districts share",
    "Top 10 districts share",
    "Top 20 districts share",
    "Gini coefficient",
    "Top 3 corridors share",
    "Top 5 corridors share",
    "Top 10 corridors share"
  ),
  Value = c(
    district_gini,
    district_top5_share,
    district_top10_share,
    district_top20_share,
    corridor_gini,
    corridor_top3_share,
    corridor_top5_share,
    corridor_top10_share
  )
) %>%
  mutate(
    Value = case_when(
      str_detect(Metric, "Gini") ~ sprintf("%.3f", Value),
      TRUE ~ sprintf("%.1f%%", Value)
    )
  )

district_concentration_report <- concentration_report

concentration_share_table <- tibble(
  Series = c(
    rep("District emigration", 3),
    rep("Corridor remittances", 3)
  ),
  Group = c(
    "Top 5 districts",
    "Top 10 districts",
    "Top 20 districts",
    "Top 3 corridors",
    "Top 5 corridors",
    "Top 10 corridors"
  ),
  Share = c(
    district_top5_share,
    district_top10_share,
    district_top20_share,
    corridor_top3_share,
    corridor_top5_share,
    corridor_top10_share
  )
)

# ══════════════════════════════════════════════════════════════════════════
# SECTION 8.9: DECOMPOSITION, SHOCK ANALYSIS & SCENARIOS
# ══════════════════════════════════════════════════════════════════════════

rem_decomp_ext <- rem_decomp %>%
  arrange(year) %>%
  mutate(
    cumulative_volume   = cumsum(replace_na(volume_eff, 0)),
    cumulative_intens   = cumsum(replace_na(intens_eff, 0)),
    cumulative_net      = cumsum(replace_na(total_chg, 0)),
    shock_flag = case_when(
      year %in% c(2008, 2020, 2022) ~ "Shock year",
      TRUE ~ "Other"
    )
  )

shock_events <- tibble(
  event_year = c(2008, 2020, 2022),
  event_label = c(
    "Global financial crisis",
    "COVID-19 shock",
    "Post-pandemic adjustment"
  )
)

shock_analysis <- map2_dfr(shock_events$event_year, shock_events$event_label, function(event_year, event_label) {
  pre  <- master_panel %>% filter(year %in% (event_year - 2):(event_year - 1))
  post <- master_panel %>% filter(year %in% (event_year + 1):(event_year + 2))
  
  if (nrow(pre) == 0 || nrow(post) == 0) {
    return(tibble(
      Event = event_label,
      `Event year` = event_year,
      `Pre period` = paste0(event_year - 2, "-", event_year - 1),
      `Post period` = paste0(event_year + 1, "-", event_year + 2),
      `Emigrants change %` = NA_real_,
      `Remittances change %` = NA_real_,
      `Yield change %` = NA_real_
    ))
  }
  
  pre_emig  <- mean(pre$total_emigrants, na.rm = TRUE)
  post_emig <- mean(post$total_emigrants, na.rm = TRUE)
  pre_rem   <- mean(pre$total_musd, na.rm = TRUE)
  post_rem  <- mean(post$total_musd, na.rm = TRUE)
  pre_yield  <- mean(pre$rem_per_emigrant, na.rm = TRUE)
  post_yield <- mean(post$rem_per_emigrant, na.rm = TRUE)
  
  tibble(
    Event = event_label,
    `Event year` = event_year,
    `Pre period` = paste0(event_year - 2, "-", event_year - 1),
    `Post period` = paste0(event_year + 1, "-", event_year + 2),
    `Emigrants change %` = if_else(pre_emig > 0, (post_emig - pre_emig) / pre_emig * 100, NA_real_),
    `Remittances change %` = if_else(pre_rem > 0, (post_rem - pre_rem) / pre_rem * 100, NA_real_),
    `Yield change %` = if_else(pre_yield > 0, (post_yield - pre_yield) / pre_yield * 100, NA_real_)
  )
})

shock_series <- master_panel %>%
  filter(year >= 1995) %>%
  mutate(
    emigrants_index = total_emigrants / total_emigrants[year == 2019][1] * 100,
    remittances_index = total_musd / total_musd[year == 2019][1] * 100
  )

forecast_base_year <- max(master_panel$year, na.rm = TRUE)
forecast_years <- seq(forecast_base_year + 1, forecast_base_year + 5)

forecast_hist <- master_panel %>%
  filter(year <= forecast_base_year) %>%
  arrange(year)

forecast_start_emig <- tail(forecast_hist$total_emigrants, 1)
forecast_start_rem  <- tail(forecast_hist$total_musd, 1)

base_emig_growth <- cagr_from_vec(tail(forecast_hist$total_emigrants, 5))
base_rem_growth  <- cagr_from_vec(tail(forecast_hist$total_musd, 5))

if (!is.finite(base_emig_growth)) base_emig_growth <- 0
if (!is.finite(base_rem_growth))  base_rem_growth  <- 0

scenario_assumptions <- tibble(
  scenario = c("Conservative", "Baseline", "Optimistic"),
  emig_growth = pmax(c(base_emig_growth - 0.02, base_emig_growth, base_emig_growth + 0.02), -0.50),
  rem_growth  = pmax(c(base_rem_growth - 0.02, base_rem_growth, base_rem_growth + 0.02), -0.50)
)
scenario_assumptions <- scenario_assumptions %>% mutate(scenario = factor(scenario, levels = c("Conservative", "Baseline", "Optimistic")))

forecast_scenarios <- crossing(
  year = forecast_years,
  scenario = scenario_assumptions$scenario
) %>%
  left_join(scenario_assumptions, by = "scenario") %>%
  group_by(scenario) %>%
  arrange(year, .by_group = TRUE) %>%
  mutate(
    step = row_number(),
    forecast_emigrants = forecast_start_emig * (1 + emig_growth)^step,
    forecast_remittances = forecast_start_rem * (1 + rem_growth)^step
  ) %>%
  ungroup()
forecast_scenarios <- forecast_scenarios %>% mutate(scenario = factor(scenario, levels = c("Conservative", "Baseline", "Optimistic")))

forecast_summary_table <- forecast_scenarios %>%
  group_by(scenario) %>%
  summarise(
    `Emigrant CAGR %` = round(first(emig_growth) * 100, 2),
    `Remittance CAGR %` = round(first(rem_growth) * 100, 2),
    `2026 emigrants` = round(forecast_emigrants[which.min(year)], 0),
    `2030 emigrants` = round(forecast_emigrants[which.max(year)], 0),
    `2026 remittances (M USD)` = round(forecast_remittances[which.min(year)], 1),
    `2030 remittances (M USD)` = round(forecast_remittances[which.max(year)], 1),
    .groups = "drop"
  )

# ══════════════════════════════════════════════════════════════════════════
# SECTION 9: DISTRICT MAP
# GADM province and district RDS files are optional at runtime.
# If they are present in data/gadm/, the map loads fully.
# If they are missing or unreadable, the dashboard still starts and
# regenerates them from geodata when possible.
# ══════════════════════════════════════════════════════════════════════════

safe_read_rds <- function(path) {
  if (!file.exists(path)) return(NULL)
  tryCatch(readRDS(path), error = function(e) NULL)
}

load_gadm_sf <- function(level, filename, gadm_path) {
  dir.create(gadm_path, recursive = TRUE, showWarnings = FALSE)
  
  candidate <- c(
    file.path(gadm_path, filename),
    file.path(dirname(gadm_path), filename),
    file.path(dirname(dirname(gadm_path)), "data", "gadm", filename)
  )
  candidate <- candidate[file.exists(candidate)][1]
  
  if (!is.na(candidate) && nzchar(candidate)) {
    obj <- safe_read_rds(candidate)
    if (inherits(obj, "sf") && nrow(obj) > 0) return(obj)
  }
  
  if (requireNamespace("geodata", quietly = TRUE)) {
    obj <- tryCatch(
      sf::st_as_sf(geodata::gadm(country = "PAK", level = level, path = gadm_path)),
      error = function(e) NULL
    )
    if (inherits(obj, "sf") && nrow(obj) > 0) {
      try(saveRDS(obj, file.path(gadm_path, filename)), silent = TRUE)
      return(obj)
    }
  }
  
  NULL
}

prov_rds <- file.path(gadm_path, "pak_prov.rds")
dist_rds <- file.path(gadm_path, "pak_dist.rds")

pak_prov_sf <- tryCatch(
  load_gadm_sf(1, "pak_prov.rds", gadm_path),
  error = function(e) NULL
)

pak_sf3 <- tryCatch(
  load_gadm_sf(2, "pak_dist.rds", gadm_path),
  error = function(e) NULL
)

# Guarantee objects exist
if (is.null(pak_prov_sf)) {
  pak_prov_sf <- sf::st_sf(
    geometry = sf::st_sfc(),
    crs = 4326
  )
}

if (is.null(pak_sf3)) {
  pak_sf3 <- sf::st_sf(
    geometry = sf::st_sfc(),
    crs = 4326
  )
}

district_map_ready <- nrow(pak_sf3) > 0

message(
  "pak_sf3 rows = ", nrow(pak_sf3),
  " | pak_prov_sf rows = ", nrow(pak_prov_sf)
)

if (!district_map_ready) {
  warning(
    "GADM district geometry could not be loaded from data/gadm/ and could not be rebuilt. ",
    "The dashboard will load, but the district map tab will show a fallback message."
  )
}

# Build district map join table after geometry is loaded
norm_district_name <- function(x) {
  x <- as.character(x)
  x[is.na(x)] <- ""
  x <- stringr::str_to_lower(x)
  x <- stringr::str_replace_all(x, "[^a-z0-9]+", " ")
  x <- stringr::str_squish(x)
  x
}

district_map_joined <- sf::st_sf(geometry = sf::st_sfc(), crs = 4326)

if (inherits(pak_sf3, "sf") && nrow(pak_sf3) > 0) {
  geom_name_candidates <- c(
    "NAME_3", "NAME_2", "NAME_1", "NAME_0",
    "district", "District", "NAME"
  )
  geom_name_col <- intersect(geom_name_candidates, names(pak_sf3))[1]
  
  if (!is.na(geom_name_col) && nzchar(geom_name_col)) {
    lookup <- if (exists("manual_lookup_full", inherits = FALSE)) {
      manual_lookup_full
    } else {
      tibble(
        emig_district = district_map_data$district,
        shp_district  = district_map_data$district
      )
    }
    
    rebuilt_map <- district_map_data %>%
      left_join(lookup, by = c("district" = "emig_district")) %>%
      mutate(
        shp_district = coalesce(shp_district, district),
        .district_key = norm_district_name(shp_district)
      )
    
    district_map_joined <- pak_sf3 %>%
      dplyr::rename(district_name_raw = !!rlang::sym(geom_name_col)) %>%
      mutate(.district_key = norm_district_name(district_name_raw)) %>%
      left_join(rebuilt_map, by = ".district_key")
  } else {
    district_map_joined <- pak_sf3
  }
}

# ══════════════════════════════════════════════════════════════════════════
# SECTION 10: ADVANCED ANALYTICS PRE-COMPUTATIONS
# ══════════════════════════════════════════════════════════════════════════

# Rolling 8-year correlation
roll_corr_data <- master_panel %>%
  arrange(year) %>%
  filter(total_emigrants>0, total_musd>0) %>%
  mutate(
    log_emig  = log(total_emigrants),
    log_rem   = log(total_musd),
    roll_corr = zoo::rollapply(
      cbind(log_emig, log_rem), width=8,
      FUN=function(x) cor(x[,1],x[,2]),
      by.column=FALSE, fill=NA, align="right")
  ) %>%
  filter(!is.na(roll_corr))

# Country bubble (emigrants vs remittances vs yield)
country_bubble <- country_panel %>%
  filter(year >= 2019) %>%
  group_by(emig_country, rem_country, region) %>%
  summarise(
    total_emigrants   = sum(emigrants, na.rm = TRUE),
    total_remittances = sum(remittance_musd, na.rm = TRUE),
    avg_emigrants     = mean(emigrants, na.rm = TRUE),
    avg_remittances   = mean(remittance_musd, na.rm = TRUE),
    avg_yield         = if_else(total_emigrants > 0,
                                (total_remittances * 1e6) / total_emigrants,
                                NA_real_),
    .groups = "drop"
  ) %>%
  filter(avg_emigrants > 0, is.finite(avg_yield))
# District Lorenz curve source data
district_cumulative <- district_map_data %>%
  filter(!is.na(total_workers), total_workers > 0)

district_lorenz <- district_cumulative %>%
  arrange(total_workers) %>%
  mutate(
    cum_districts_pct = row_number()/n()*100,
    cum_workers_pct   = cumsum(total_workers) /
      sum(total_workers) * 100
  )

# Top recovering districts (recent vol >= 1000 to exclude tiny ones)
district_recovery_top <- district_map_data %>%
  filter(
    !is.na(recovery_idx),
    workers_2019 >= 20,
    recent_workers >= 100
  ) %>%
  arrange(desc(recovery_idx)) %>%
  slice_head(n = 20)
# Remittance country ranking by year
rem_ranked <- remittance_clean %>%
  filter(!partial_fy,
         !country %in% c("EU Countries","Other GCC","Other Countries")) %>%
  group_by(fiscal_year) %>%
  mutate(rank = rank(-remittance_musd, ties.method="first")) %>%
  ungroup() %>%
  filter(rank <= 6)

# ══════════════════════════════════════════════════════════════════════════
# SECTION 11: FINAL CHECK
# ══════════════════════════════════════════════════════════════════════════

req <- c("occ_totals","occ_long","province_totals","province_labels",
         "country_totals","country_panel","remittance_clean",
         "rem_annual_total","rem_heatmap_data","master_panel","rem_decomp",
         "district_map_joined","district_map_data",
         "district_typology","district_policy_index","district_policy_table",
         "district_concentration_report","concentration_share_table",
         "corridor_intel","rem_decomp_ext","shock_analysis","shock_series",
         "scenario_assumptions","forecast_scenarios","forecast_summary_table",
         "roll_corr_data","country_bubble","district_lorenz",
         "district_recovery_top","rem_ranked")
missing <- req[!sapply(req, exists)]
if (length(missing)==0) {
  cat("RASTA.R loaded — all", length(req), "objects ready.\n")
} else {
  stop("Missing objects: ", paste(missing, collapse=", "))
}
