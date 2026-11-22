# Data prep script
# Loads, cleans and merges: Sigrow sensor data, yield data, hand measurements

library(tidyverse)
library(slider)
library(lubridate)

# ── Paths ──────────────────────────────────────────────────────────────────────
plant_path   = "~/OneDrive - TNO/Documents/Thesis/Data/PlantMeasurements.csv"
sigrow_path  = "~/OneDrive - TNO/Documents/Thesis/Data/sigrow_fin.rds"
yield_path   = "~/OneDrive - TNO/Documents/Thesis/Data/Oogstlijst RPG - teeltronde 2.txt"
weight_path = "~/OneDrive - TNO/Documents/Thesis/Data/"

# ── Constants ──────────────────────────────────────────────────────────────────
HARVEST_WEEK   <- "2025-W52"   # first week with yield; used to align time blocks
BLOCK_CUTOFF   <- "2026-W18"   # weeks >= this are excluded from block models # keep final yield week to create even blocks and have a test set
PAR_THRESHOLD  <- 5            # par <= threshold → night
LAG            <- 6            # lag used in explanatory variable lag calculation for weekly dataset # Legacy, not used anymore 

SIGROW_FACTOR_VARS <- c(
  "pixel_nr", "climate_area", "light_zone", "crop_row",
  "trial_id", "pixel_position", "sigrow_remote_sensor_id",
  "sigrow_central_sensor_id", "_id.$oid", "sensor_type","id.$numberLong"
)
SIGROW_DROP_COLS <- c(
  "sensor_type", "pixel_position", "crop_row",
  "sigrow_central_sensor_id", "_id.$oid",
  "date_in_centrals_timezone", "vbat", "id"
)

# Light-period vars (meaningful day/night split) vs always-on vars
LIGHT_VARS  <- c("co2", "g_water", "humid", "vpd", "temp")

# Zone → spatial position lookup
ROW_MAP <- c("1" = "1", "2" = "1", "3" = "2", "4" = "2", "5a" = "3", "5b" = "3")
COL_MAP <- c("1" = "1", "2" = "2", "3" = "1", "4" = "2", "5a" = "1", "5b" = "2")

# ══════════════════════════════════════════════════════════════════════════════
# 1. INVID DATASET LOADERS
# ══════════════════════════════════════════════════════════════════════════════

load_plant_measurements <- function(path) {
  read.csv(path) |>
    mutate(
      Register.Date = as.Date(Register.Date, format = "%m/%d/%Y"),
      zones     = str_split(Scenario, " ") |> map_chr(\(x) if (length(x) >= 3) x[3] else NA),
      zones     = as.factor(zones),
      pixel_nr  = as.factor(parse_number(Gutter))
    )
}

load_sigrow <- function(path, trial_id_filter = 2) {
  raw <- readRDS(path)
  
  # only get numeric var names
  numeric_vars <- setdiff(names(raw), c(SIGROW_FACTOR_VARS, "date_in_gmt_timezone", "date_in_centrals_timezone"))
  
  raw |>
    filter(trial_id == trial_id_filter) %>% # only use specified trial data  
    mutate(
      date_in_gmt_timezone = ymd_hms(date_in_gmt_timezone), # change to r timeformat
      across(all_of(numeric_vars), as.numeric), # change numeric vars to numeric
      across(all_of(SIGROW_FACTOR_VARS[SIGROW_FACTOR_VARS %in% names(raw)]), as.factor) # change factor vars to factors
    ) |>
    select(-any_of(SIGROW_DROP_COLS)) |> # drop unnecessary  columns
    distinct(date_in_gmt_timezone, pixel_nr, .keep_all = TRUE) |> # Save only unique timestamps for each pixel_nr
    arrange(date_in_gmt_timezone) |> # arrange date time in ascending order
    # drop near-duplicates within 5 seconds
    mutate(diff_sec = c(Inf, as.numeric(diff(date_in_gmt_timezone)))) |> # create temporary column that stores difference between two adjacent datetimes
    filter(diff_sec > 5) |> # only keep obs that are +5 sec apart
    select(-diff_sec) %>% # drop columns
    rename(zones = light_zone) # rename light zone to zones 
  
}

# trial 2 has a different structure then trial 1 in dataset notation
## trial 1 is currently not used but was used in TNO internal projects
## script will be updated if trial 1 data is used in the thesis. 

load_yield_trial2 <- function(path) {
  raw <- read.delim(path, header = F, comment.char = "#")
  # general data cleaning
  raw[, c(1:11, 16)] |>
    janitor::row_to_names(row_number = 1) |>
    janitor::clean_names() |>
    filter(proef == "RPG") |>
    rename(zones = 11) |>
    mutate(
      # rewrite zones/pixels with actual correct layout
      zones = rep(c(rep(c(1, 2), 3), 
                    rep(c(3, 4), 3), 
                    rep(c("5a", "5b"), 3)), 
                  19), 
      pixel_nr = rep(c(1:18),19), 
      datum = as.Date(datum, format = "%d-%m-%Y"),
      across(
        c(productie_week, productie_per_m, productie_cumulatief, gvg, afval), # change important numeric variables to numeric 
        ~ scan(text = .x, dec = ",", sep = ".", quiet = TRUE) |> as.numeric() ## reverse dutch number notation ',' to dot '.'
      ),
      across(c(goot, pixel, vak, zones, pixel_nr), as.factor) # change factor vars to far
    )
}

# Load weight
load_weight<- function(path){
  file_paths <- list.files(
    path = path,
    pattern = "^export", # wireless value files all contain export
    full.names = TRUE             
  )
  
  weight_data_list <- lapply(file_paths, read.csv2)
  weight_data_list[[4]]$Original.Value <- as.character(weight_data_list[[4]]$Original.Value)
  weight_data_list[[4]]$Value <- as.character(weight_data_list[[4]]$Value)
  weight_data_list[[6]]$Value <- as.character(weight_data_list[[6]]$Value)
  
  weight_data <- bind_rows(weight_data_list)
  
  # Data cleaning
  
  weight_data <- weight_data %>% filter(str_detect(Sensor, "px"))
  weight_data <- weight_data %>% 
    extract(
      col = Sensor, 
      into = c("letter", "group", "pixel_nr", "pixel2"),
      regex = "([A-Za-z])\\s+([A-Za-z0-9]+)\\s+px(\\d+)\\.(\\d+)", #fully done by AI, not taking credits for regex
      remove = F
    )
  
  
  weight_data$Date.Time<- ymd_hms(weight_data$Date.Time)
  weight_data$Sensor<- as.factor(weight_data$Sensor)
  weight_data$pixel_nr<- as.factor(weight_data$pixel_nr)
  weight_data<-weight_data %>% select(!c(letter, group, Channel,Flag, Sequence.Number,Unit, Original.Unit, Original.Value))
  weight_data <- weight_data %>%
    mutate(
      Value = if_else(
        str_detect(Value, ","),
        str_remove_all(Value, "\\.") %>% str_replace(",", "."),
        Value
      ) %>% as.numeric()
    )
  
  weight_data <- weight_data %>% filter(Value>=0 & Value <60) # only keep sensical weight measurements
  
  harvest_dates <- seq(as.Date("2025-12-23"), as.Date("2026-06-30"), by = "1 week")
  leaf_cut <- seq(as.Date("2025-11-04"), as.Date("2026-05-04"), by = "1 week")
  
  weight_data <- weight_data %>%
    group_by(pixel_nr) %>%   
      filter(
        if (any(pixel2 == 1, na.rm = TRUE)) {
          pixel2 == 1
        } else {
          pixel2 == 2
        }
      ) %>% 
    ungroup() %>%
    mutate(day = as.Date(Date.Time)) %>%
    arrange(pixel_nr,day) %>%
    group_by(day, pixel_nr) %>%
    summarise(
      date= first(Date.Time),
      raw_value = mean(Value), #adjust such that mean is only taken up until harvest starts
      harvest = if(unique(day) %in% harvest_dates) {
        max(Value) - min(Value)
      } else {
        0
      },
      leafs = if(unique(day) %in% leaf_cut) {
        max(Value) - min(Value)
      } else {
        0
      },
      .groups = "drop"
    ) %>% group_by(pixel_nr) %>% arrange(day) %>% 
    mutate(
      cum_harvest = cumsum(harvest),
      #    cum_leaves = cumsum(leafs),
      #    adj_weight = raw_value + cum_harvest + cum_leaves
      adj_weight = raw_value + cum_harvest
    )
}

# ══════════════════════════════════════════════════════════════════════════════
# 2. BLOCKING AND DATETIME HANDLING
# ══════════════════════════════════════════════════════════════════════════════

# Create Y-W date notation
## I.e. observation having tags such as "2025-W43"

add_iso_yearweek <- function(df, date_col) {
  df |> mutate(
    day       = (date({{ date_col }})),
    week      = isoweek({{ date_col }}),
    year      = isoyear({{ date_col }}),
    year_week = sprintf("%d-W%02d", year, week),
    across(all_of(c('day','week','year','year_week')), as.factor)
  )
}


get_harvest_idx<-function(df, harvest_week){
  weeks_timeline <- df |>
    distinct(year_week) |>
    arrange(year_week) |>
    mutate(week_idx = row_number())
  
  harvest_idx <- weeks_timeline |>
    filter(year_week == harvest_week) |>
    pull(week_idx) |>
    first()
  return(harvest_idx)
}

# Add timeblocks for aggregation
build_timeblocks <- function(df, cutoff = BLOCK_CUTOFF, harvest_week=HARVEST_WEEK, split_col= NULL) {
  harvest_idx= get_harvest_idx(df, harvest_week)
  df |>
    filter(as.character(year_week) < cutoff) |> # INADVERTEDLY CREATES A TEST SPLIT, LAST WEEK IS NOT TAKEN IN THE FINAL DATASET
    mutate(
      centered_idx  = week_num - harvest_idx,
      split_3_weeks = (centered_idx %/% 3) - min(centered_idx %/% 3) + 1,
      #split_4_weeks = (centered_idx %/% 4) - min(centered_idx %/% 4) + 1,
      #split_5_weeks = (centered_idx %/% 5) - min(centered_idx %/% 5) + 1,
      split_6_weeks = (centered_idx %/% 6) - min(centered_idx %/% 6) + 1
      #      row    = as.factor(ROW_MAP[as.character(zones)]), # should not be in this func
      #      column = as.factor(COL_MAP[as.character(zones)]) # REVIEW !!!!!!
    ) |>
    select(-centered_idx) |>
    # Merge final short blocks into the penultimate block
    mutate(
      split_3_weeks = if_else(split_3_weeks == 10, 9L, split_3_weeks),
      split_6_weeks = if_else(split_6_weeks == 6,  5L, split_6_weeks),
      across(split_3_weeks:split_6_weeks, as.factor)
    ) %>%
    { if (!is.null(split_col)) mutate(., split = .data[[split_col]]) else . }
  
}

# Create correct yearweek to block mapping based on base
iso_mapper<-function(base, period='year_week'){
  mapper<-as.character(base$split)
  if (period == 'day'){
    names(mapper)<- base$day
  } else{
    names(mapper)<- base$year_week
  }
  return(mapper)
}

#use mapping to create split for other dfs
timeblock_copier<- function(df, splitmap, mode){
  if(mode=='day_blocked'){
    df %>% mutate(split = as.factor(splitmap[as.character(day)]))
    
  } else{
    df %>% mutate(split = as.factor(splitmap[as.character(year_week)]))
    
  }
  
}

rowcol_adder<- function(df){
  df %>% mutate(row = as.factor(ROW_MAP[as.character(zones)]), 
                column = as.factor(COL_MAP[as.character(zones)]))
}
# ══════════════════════════════════════════════════════════════════════════════
# 3. SIGROW AGGREGATION FUNCTIONS
# ══════════════════════════════════════════════════════════════════════════════

# summarisation functions
## Mean and diff are calculated over averages per week (unequal amount of raw observations per week)
## variance and sd are calculated over the entire specified block 
summarise_by_period <- function(df, vars, group_cols, period_col) {
  if (period_col %in% group_cols) {
    # if year week in group_cols calculate as default,
    df |>
      group_by(across(all_of(group_cols))) |>
      summarise(across(all_of(vars), list(
        mean = \(x) mean(x, na.rm = TRUE),
        diff = \(x) max(x, na.rm = TRUE) - min(x, na.rm = TRUE)
      ), .names = "{.col}_{.fn}"), .groups = "drop")
  } else {
    # when year week or grouping is larger than smallest aggregate 
    # aggregate over smallest thing (day or yearweek)
    # CHANGE THIS TO DAY LATER ON !!!!!!
    df |>
      group_by(across(all_of(c(group_cols, period_col)))) |>
      summarise(across(all_of(vars), list(
        mean = \(x) mean(x, na.rm = TRUE),
        diff = \(x) max(x, na.rm = TRUE) - min(x, na.rm = TRUE)
      ), .names = "{.col}_{.fn}"), .groups = "drop")    |>
      group_by(across(all_of(group_cols))) |>
      summarise(across(ends_with(c('_mean',"_diff")), \(x) mean(x, na.rm = TRUE)), .groups = "drop")
  }
}

summarise_period <- function(df, vars, group_cols) {
  df |>
    group_by(across(all_of(group_cols))) |>
    summarise(across(all_of(vars), list(
      var = \(x) var(x, na.rm = TRUE),
      sd  = \(x) sd(x,  na.rm = TRUE)
    ), .names = "{.col}_{.fn}"), .groups = "drop")
}

summarise_numeric <- function(df, vars, group_cols, suffix = "", period_col) {
  result <- full_join(
    summarise_by_period(df, vars, group_cols, period_col),
    summarise_period(df, vars, group_cols),
    by = group_cols
  )
  if (nzchar(suffix))  # check if suffix is passed, if so add suffix to column titles
    result <- rename_with(result, \(n) paste0(n, suffix), -all_of(group_cols))
  result
}


# base aggregation to calculate mean var sd diff over full, day and night period + special handling for DLI

simple_aggregation<- function(base_df, group_cols, cutoff=BLOCK_CUTOFF, period='year_week'){
  base <-  base_df |>
    filter(as.character(year_week) < cutoff)
  
  all_numeric <- base |>
    select(where(is.numeric)) |>
    select(-week_num) |>
    names()
  
  etmaal_vars <- setdiff(all_numeric, c(LIGHT_VARS, "dli","t_leaf")) 
  
  
  # full-day aggregates (mean/var/range over all hours)
  agg_full <- base |>
    summarise_numeric(c(etmaal_vars, LIGHT_VARS), group_cols = group_cols, period_col = period)
  
  # day aggregates
  agg_day <- base |>
    filter(par > PAR_THRESHOLD) |>
    summarise_numeric(LIGHT_VARS, suffix = "_day", group_cols = group_cols, period_col = period)
  
  # night aggregates
  agg_night <- base |>
    filter(par <= PAR_THRESHOLD) |>
    summarise_numeric(LIGHT_VARS, suffix = "_night", group_cols = group_cols, period_col = period)
  
  # DLI: max per day, then mean/var across days in the week
  agg_dli <- base |>
    group_by(across(all_of(group_cols)), day) |>
    summarise(max_dli_day = max(dli, na.rm = TRUE), .groups = "drop_last") %>%
    { if (!('day' %in% group_cols)) 
      summarise(
        .,
        max_dli_day_mean = mean(max_dli_day, na.rm = TRUE),
        max_dli_day_sd  = sd(max_dli_day,  na.rm = TRUE),
        max_dli_day_var  = var(max_dli_day,  na.rm = TRUE),
        .groups = "drop"
      )
      else . }
  
  
  #join aggregates into one big dataset
  res<-full_join(agg_full, agg_day, by = group_cols) |>
    full_join(agg_night, by = group_cols) |>
    full_join(agg_dli, by = group_cols)
  res[,order(colnames(res))]
  return(res)
}


block_aggregation<-function(base, harvest_week= HARVEST_WEEK, split_col, grouping, period='year_week'){
  harvest_idx=get_harvest_idx(base, HARVEST_WEEK)
  
  # get end days of each block 
  end_days<- base %>% 
    filter(week_num>=harvest_idx) %>% #filter on only blocks that contain yield
    group_by(split) %>%  
    summarise(max_day=max(day_num), 
              min_day=min(day_num),
              .groups = 'drop')
  
  #inner_grouping <- c("split", grouping)
  
  # create functions used for block aggregationn 
  window_funcs<- list(
    # from week 1 to end of block
    full = function(x) mutate(x, lower_bound = 1, upper_bound = max_day),
    
    # from start of yield to end of block
    from_yield = function(x) mutate(x, lower_bound = harvest_idx, upper_bound = max_day),
    
    # 6 weeks prior to block to end of lock 
    window_6 = function(x) mutate(x, lower_bound = min_day - 6*7, upper_bound = max_day)
  )
  
  map(window_funcs, \(bound_calc){ # map looks into windows, assigns the defined function in window funcs to bound_calc 
    # per function/row in  windows 
    end_days %>% # take end_weeks
      bound_calc %>% # calculate bounds and add them to end weeks (mutate in window_funcs)
      rowwise() %>% # loop over each row in mutated end_weeks
      reframe({ # like summarise, but instead of returning one value our function returns two values, thus reframe
        current_split <- split
        base %>% # grab original values from base
          filter(day_num>= lower_bound, day_num <= upper_bound) %>% # filter them through calculated lower bound and upper bound
          mutate(split=current_split) %>% # grouping is done by split as well. Note that week 1-3 are defined by split 1, week 4-6 are defined by split 2. 
          # When grouping is done based on split we actually take an aggregate per these 3 weeks (or 6 weeks)
          # But we explicitely want everything from block 1 to block 4. 
          # thus we overwrite the split column such that all selected rows have the current split of the row in end_weeks
          # aggregation is therefore now done over the correct selection of rows
          simple_aggregation(group_cols = grouping, period = period) # per block calculate the aggregations as specified before 
      })
  })
}

# Main Aggregation
aggregate_sigrow<- function(sigrow, mode="") {
  
  base <- sigrow |>
    add_iso_yearweek(date_in_gmt_timezone) |>
    mutate(week_num  = as.numeric(year_week),
           day_num = as.numeric(day))%>%
    build_timeblocks()
  
  agg<-list()
  timeblock_map=NULL
  if (mode == "week") { 
    grouping <- c("year_week", "zones", "pixel_nr")
    agg<- list(simple_aggregation(base, group_cols= grouping))
    
  } else if(mode == 'week_blocked'){
    base <- base %>% mutate(split = as.factor(week_num))
    grouping <- c("split", "zones", "pixel_nr")
    agg <- block_aggregation(base, HARVEST_WEEK, split, grouping = grouping)
    timeblock_map <- iso_mapper(base = base)
    timeblock_map_rev<-setNames(names(timeblock_map),timeblock_map)
    agg[[1]]$year_week<- timeblock_map_rev[as.character(agg[[1]]$split)]
    
  } else if (mode == 'total') {
    grouping <- c("zones", "pixel_nr")
    agg<- list(simple_aggregation(base, group_cols = grouping))
    
  } else if (mode == "split_3_weeks") {
    base <- base %>% mutate(split = split_3_weeks)
    grouping <- c("split", "zones", "pixel_nr")
    agg<- block_aggregation(base, HARVEST_WEEK, split_3_weeks, grouping = grouping)
    timeblock_map<-iso_mapper(base = base)
    
  } else if (mode == "split_6_weeks") {
    base <- base %>% mutate(split = split_6_weeks)
    grouping <- c('split',"zones", "pixel_nr")
    agg<-block_aggregation(base, HARVEST_WEEK, split_6_weeks, grouping = grouping)
    timeblock_map<-iso_mapper(base = base)
    
  } else if (mode == 'day'){
    grouping <- c("day", "zones", "pixel_nr")
    agg<- list(simple_aggregation(base, group_cols= grouping, period = 'day'))
  
  } else if (mode == 'day_blocked'){
    base <- base %>% mutate(split = as.factor(day_num))
    grouping <- c("split", "zones", "pixel_nr")
    agg <- block_aggregation(base, HARVEST_WEEK, split, grouping = grouping)
    
    timeblock_map <- iso_mapper(base = base, period = 'day')
    timeblock_map_rev<-setNames(names(timeblock_map),timeblock_map)
    agg[[1]]$day<- timeblock_map_rev[as.character(agg[[1]]$split)]
    agg[[2]]$day<- timeblock_map_rev[as.character(agg[[1]]$split)]
    agg[[3]]$day<- timeblock_map_rev[as.character(agg[[1]]$split)]
    
  }
  
  
  list(agg=agg, grouping=grouping, mapper=timeblock_map)
}


# ══════════════════════════════════════════════════════════════════════════════
# 4. META BUILDER
# ══════════════════════════════════════════════════════════════════════════════



build_full <- function(sigrow_df, plant_df, yield_df, weight_df=NULL, mode='', cutoff=BLOCK_CUTOFF) {
  split_col <- switch(mode,
                      "split_3_weeks" = "split_3_weeks",
                      "split_6_weeks" = "split_6_weeks",
                      "week_blocked" = "week_blocked",
                      "day_blocked" = "day_blocked",
                      'total'= 'total',
                      'day'='day',
                      'day_blocked'='day_blocked'
  )
  result=aggregate_sigrow(sigrow_df, mode=mode) 
  
  agg<-result$agg
  grouping<-result$grouping
  timeblock_map<-result$mapper
  full_grouping<- c(grouping,'row','column')
  
  # Prep
  plant_timeblocked <- plant_df %>%
    add_iso_yearweek(Register.Date) %>%
    filter(as.character(year_week) < cutoff) %>%
    rowcol_adder() %>%
    mutate(week_num  = as.numeric(year_week)) %>% 
    {if(mode=='split_3_weeks' | mode=='split_6_weeks'|mode=='week_blocked'|mode=='day_blocked') timeblock_copier(. ,splitmap = timeblock_map,  mode=mode) else .} %>%
    group_by(across(all_of(c(full_grouping, "Measurement")))) %>%
    summarise(mean_val = mean(Value), .groups = "drop") %>%
    pivot_wider(names_from = Measurement, values_from = mean_val) %>% 
    janitor::clean_names()

  yield_timeblocked <- yield_df %>%
    add_iso_yearweek(datum) %>%
    filter(as.character(year_week) < cutoff) %>%
    rowcol_adder() %>%
    mutate(week_num  = as.numeric(year_week)) %>% 
    {if(mode=='split_3_weeks' | mode=='split_6_weeks'|mode=='week_blocked'|mode=='day_blocked') timeblock_copier(. ,splitmap = timeblock_map, mode=mode) else .} %>%
    group_by(across(all_of(full_grouping))) %>%
    summarise(prod_m2 = mean(productie_per_m, na.rm=T), waste = mean(afval, na.rm=T), .groups = "drop")
  
  if (mode %in% c('day_blocked','day')){
    weight<- weight_df %>% mutate(day= as.character(day))}

  # Join 
  fin<-list()
  fin <- lapply(agg, function(df) {
  if (mode %in% c('day_blocked','day')){
    df %>%rowcol_adder() %>% #not that clean, fix later!
      left_join(plant_timeblocked, by = grouping) %>%
      # {if(mode=='week') add_lag_features(.) else .}  %>%
      left_join(yield_timeblocked, by = grouping )%>%
    left_join(weight, by = c('day', 'pixel_nr'))
    } else {
      df %>%rowcol_adder() %>% #not that clean, fix later!
        inner_join(plant_timeblocked, by = grouping) %>%
        # {if(mode=='week') add_lag_features(.) else .}  %>%
        inner_join(yield_timeblocked, by = grouping)
      }
    })
  
  if (length(fin) == 1) fin <- fin[[1]]
  return(fin)
}

# ══════════════════════════════════════════════════════════════════════════════
# 5. RUN PIPELINE
# ══════════════════════════════════════════════════════════════════════════════

BLOCK_CUTOFF   <- "2026-W18"
plant   <- load_plant_measurements(plant_path)
sigrow  <- load_sigrow(sigrow_path, trial_id_filter = 2)
yield   <- load_yield_trial2(yield_path)
weight  <- load_weight(weight_path)

#df_total <- build_full(sigrow, plant, yield, 'total')
df_split_6 <- build_full(sigrow, plant, yield, mode='split_6_weeks')
df_split_3 <- build_full(sigrow, plant, yield, mode='split_3_weeks')
df_week_blocked <- build_full(sigrow, plant, yield, mode='week_blocked')

#df_day_blocked <- build_full(sigrow, plant, yield, weight, mode='day_blocked')
df_day <- build_full(sigrow, plant, yield, weight, mode='day')
