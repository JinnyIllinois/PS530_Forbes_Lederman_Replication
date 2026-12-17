# PS530 Final Paper_Replication of Forbes and Lederman(2009)_Haejin Choi

# [1] Data Preparation ---------------------------------------------------------
# Adapted from the original Stata script (data_prep_1.do).

# 1. Load packages
library(haven)
library(dplyr)

# 2. Set file paths
raw_dir <- file.path("..", "Replication Package_Raw",
                     "20051176_data", "20051176_data_main")

out_dir <- "data"
dir.create(out_dir, showWarnings = FALSE)

# 3. Read Stata data
read_raw <- function(name) {
  read_dta(file.path(raw_dir, paste0(name, ".dta"))) |>
    as.data.frame()
}

# 4. Handle missing values consistently with Stata
stata_mean <- function(x) {
  if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE)
}

stata_max <- function(x) {
  if (all(is.na(x))) NA_real_ else max(x, na.rm = TRUE)
}

# 5. Report observations at each preparation stage
record <- function(stage, x) {
  cat(stage, ": ", nrow(x), "\n", sep = "")
  invisible(x)
}

# 6. Define airline and airport classifications

foreign_carriers <- c(
  "ML", "SU", "AR", "AM", "PL", "FQ", "AC", "CA", "UX", "JM",
  "NZ", "ZP", "TS", "5F", "AZ", "OZ", "UP", "LZ", "BA", "2T",
  "B9", "KX", "CI", "MU", "CZ", "DE", "8U", "EU", "MS", "LY",
  "ET", "FM", "FX", "AY", "H6", "GA", "IB", "JU", "JO", "JL",
  "KP", "KE", "JF", "LT", "LR", "UC", "LP", "LA", "LH", "H5",
  "MP", "OA", "PK", "BK", "PR", "QF", "QN", "RJ", "EH", "SK",
  "SN", "SV", "SA", "SR", "TA", "RO", "TR", "RG"
)
regional_codes <- c(
  "3C", "3M", "6M", "7H", "8G", "8M", "9E", "9K", "9L", "9N",
  "AAE", "AD", "AL", "ALO", "BK", "C8", "CHQ", "COE", "DD", "DH",
  "ED", "EV", "GQ", "HB", "HQ", "JIA", "KS", "M7", "MQ", "OE",
  "OH", "OO", "OW", "PDT", "QX", "RP", "S5", "UCA", "UXS", "WP",
  "XJ", "YV", "YXS", "ZK", "ZV", "ZW", "USE"
)
major_codes <- c(
  "AA", "AQ", "AS", "CO", "DL", "F9", "FL", "HA", "HP", "JI",
  "NW", "QQ", "TW", "TZ", "UA", "US", "YX"
)
hubs <- list(
  AA = c("ORD", "DFW", "LAX", "MIA"),
  CO = c("IAH", "EWR", "CLE"),
  DL = c("ATL", "SLC", "CVG", "DFW"),
  NW = c("DTW", "MSP", "MEM"),
  UA = c("ORD", "LAX", "DEN", "SFO", "IAD"),
  US = c("CLT", "PIT", "PHL"),
  AS = c("SEA", "PDX", "LAX"),
  HP = c("PHX", "LAS", "IAH"),
  YX = c("MKE"),
  JI = c("RDU"),
  F9 = c("DEN"),
  TW = c("STL"),
  WN = c("PHX", "LAS", "HOU")
)
big7 <- c("AA", "CO", "DL", "NW", "UA", "US", "TW")
mixed4 <- c("CO", "DL", "NW", "US")
excluded_states <- c("GU", "PR", "VI", "AS", "AK", "HI")
slot_airports <- c("DCA", "JFK", "LGA", "ORD")

# 7. Flight schedule data(Datasource:OAG) : restrict to Monday schedules, remove duplicates
oag <- read_raw("oag00q2")
record("Original OAG schedule", oag)

flights <- oag |>
  mutate(source_row = row_number()) |>
  filter(fltdup != "1", !carrier %in% foreign_carriers,
         !dep_state %in% excluded_states, !arr_state %in% excluded_states)
record("After carrier/state/duplicate flag exclusions", flights)

flight_keys <- c("carrier", "dep_arpt", "arr_arpt", "date", "dep_time")

flights <- flights |>
  mutate(monday = substr(days_op, 1L, 1L) == "1") |>
  group_by(across(all_of(flight_keys))) |>
  filter(any(monday, na.rm = TRUE)) |>
  arrange(source_row, .by_group = TRUE) |>
  slice_head(n = 1L) |>
  ungroup()
record("Monday unique scheduled flights", flights)

# 8. Identify regional operator and major partner
# Clean codeshare carrier codes

for (i in 1:5) {
  x <- trimws(flights[[paste0("dupcar", i)]])
  x <- sub("[[:space:]].*$", "", x)
  x[is.na(x) | x == flights$carrier] <- ""
  flights[[paste0("dupcarrier", i)]] <- x
}

flights$regional <- ""
flights$major <- ""

# Flights listed under a major airline's code
idx <- flights$shairldes %in% regional_codes &
  flights$carrier %in% major_codes

flights$regional[idx] <- flights$shairldes[idx]
flights$major[idx] <- flights$carrier[idx]

# Flights listed under a regional airline's code
idx <- flights$carrier %in% regional_codes
flights$regional[idx] <- flights$carrier[idx]

for (i in 1:5) {
  code <- flights[[paste0("dupcarrier", i)]]
  idx <- flights$carrier %in% regional_codes &
    flights$major == "" & code %in% major_codes
  flights$major[idx] <- code[idx]
}

# 9. Merge ownership data and classify service types

ownership <- read_raw("ownership") |>
  distinct(major, regional, year, fully_owned)

flights <- flights |>
  left_join(ownership, by = c("major", "regional", "year")) |>
  mutate(
    reg_serve = as.integer(regional != ""),
    own_serve = as.integer(fully_owned == 1 | is.na(fully_owned)),
    reg_serve2 = if_else(!is.na(fully_owned) & fully_owned == 0,
                         2L, reg_serve)
  ) |>
  group_by(carrier, dep_arpt, arr_arpt, date) |>
  mutate(mixed = as.integer(max(reg_serve) == 1 & min(reg_serve) == 0)) |>
  ungroup()

record("After ownership merge", flights)

# 10. Construct network interdependence measures

flights <- flights |>
  group_by(carrier, dep_arpt, date) |>
  mutate(tot_car_flights = n()) |>
  group_by(carrier, dep_arpt, arr_arpt, date) |>
  mutate(oth_car_flights = tot_car_flights - n()) |>
  ungroup()

network <- flights |>
  group_by(carrier, arpt = dep_arpt) |>
  summarise(oth_car_flights = stata_mean(oth_car_flights),
            .groups = "drop")

# 11. Construct hub and slot indicators and merge route characteristics

hub_keys <- unlist(
  lapply(names(hubs), function(x) paste(x, hubs[[x]], sep = ":"))
)

flights <- flights |>
  mutate(
    hub = as.integer(
      paste(carrier, dep_arpt, sep = ":") %in% hub_keys |
        paste(carrier, arr_arpt, sep = ":") %in% hub_keys
    ),
    slot = as.integer(
      dep_arpt %in% slot_airports | arr_arpt %in% slot_airports
    )
  ) |>
  left_join(
    read_raw("lat_longv4") |> select(dep_arpt, arr_arpt, dist2),
    by = c("dep_arpt", "arr_arpt")
  ) |>
  left_join(
    read_raw("dep_weather_vars") |> select(dep_arpt, dep_below0, dep_precipave),
    by = "dep_arpt"
  ) |>
  left_join(
    read_raw("arr_weather_vars") |> select(arr_arpt, arr_below0, arr_precipave),
    by = "arr_arpt"
  )

record("After distance/weather joins", flights)

# 12. Apply mixed-service rules and aggregate directional routes

flights <- flights |>
  filter(!(reg_serve == 0 & mixed == 1)) |>
  group_by(carrier, dep_arpt, arr_arpt) |>
  filter(n_distinct(fully_owned, na.rm = TRUE) <= 1L) |>
  ungroup()

route_vars <- c(
  "fully_owned", "own_serve", "dist2", "hub", "slot",
  "dep_below0", "arr_below0", "dep_precipave", "arr_precipave", "mixed"
)

routes <- flights |>
  group_by(carrier, reg_serve2, dep_arpt, arr_arpt) |>
  summarise(across(all_of(route_vars), stata_mean), .groups = "drop") |>
  filter(carrier %in% big7, !is.na(dist2), dist2 <= 1500) |>
  mutate(own_regional = as.integer(reg_serve2 == 1))

record("Directional routes for seven major airlines", routes)

# 13. Aggregate both directions into airline-city pairs

routes <- routes |>
  mutate(
    arpt1 = pmin(dep_arpt, arr_arpt),
    arpt2 = pmax(dep_arpt, arr_arpt),
    max_below0 = pmax(dep_below0, arr_below0, na.rm = TRUE),
    max_precipave = pmax(dep_precipave, arr_precipave, na.rm = TRUE)
  )

pair_vars <- c(
  "fully_owned", "own_regional", "own_serve", "reg_serve2",
  "hub", "slot", "dist2", "max_below0", "max_precipave"
)

pairs <- routes |>
  group_by(carrier, arpt1, arpt2) |>
  summarise(
    mixed = stata_max(mixed),
    across(all_of(pair_vars), stata_mean),
    .groups = "drop"
  ) |>
  filter(own_serve != 0.5, reg_serve2 != 0.5) |>
  mutate(
    city_pair = paste(arpt1, arpt2, sep = "-"),
    regional = as.integer(reg_serve2 %in% c(1, 2))
  )

record("Undirected airline-city pairs", pairs)

# 14. Merge network, snowfall, and population data

snow <- read_raw("snow_by_station_3")
population <- read_raw("msapop")

for (i in 1:2) {
  airport <- paste0("arpt", i)
  
  net_i <- network
  names(net_i) <- c("carrier", airport, paste0(airport, "_oth_car_flights"))
  
  snow_i <- snow
  names(snow_i) <- c(airport, paste0(airport, "_snowfall"))
  
  pop_i <- population
  names(pop_i) <- c(airport, paste0(airport, "_pop99"))
  
  pairs <- pairs |>
    left_join(net_i, by = c("carrier", airport)) |>
    left_join(snow_i, by = airport) |>
    left_join(pop_i, by = airport)
}

# 15. Construct final explanatory variables

data <- pairs |>
  mutate(
    maxpop = pmax(arpt1_pop99, arpt2_pop99) / 1000,
    minpop = pmin(arpt1_pop99, arpt2_pop99) / 1000,
    lmaxpop = log(maxpop),
    lminpop = log(minpop),
    max_snowfall = pmax(arpt1_snowfall, arpt2_snowfall),
    max_precipave = max_precipave / 2.54,
    dist2 = dist2 / 100,
    larger_car_flights = pmax(arpt1_oth_car_flights, arpt2_oth_car_flights) / 100,
    smaller_car_flights = pmin(arpt1_oth_car_flights, arpt2_oth_car_flights) / 100
  )

for (a in big7) {
  data[[a]] <- as.integer(data$carrier == a)
}

data <- data |> arrange(carrier, arpt1, arpt2)

# 16. Save data and verify estimation samples

bottom <- c("hub", "max_precipave", "max_snowfall",
            "max_below0", "dist2", "slot")

top <- c("hub", "lmaxpop", "lminpop", "dist2", "slot")

network_vars <- c("larger_car_flights", "smaller_car_flights")

required1 <- unique(c("reg_serve2", bottom, top))
required2 <- c(required1, network_vars)

complete1 <- complete.cases(data[, required1])
complete2 <- complete.cases(data[, required2])
is4 <- data$carrier %in% mixed4

samples <- data.frame(
  model = paste0("4-", 1:4),
  reconstructed_N = c(sum(complete1), sum(complete2),
                      sum(complete1 & is4), sum(complete2 & is4)),
  published_N = c(1742, 1742, 1159, 1159)
)

print(samples, row.names = FALSE)
print(with(data[complete1, ], table(carrier, reg_serve2)))

saveRDS(data, file.path(out_dir, "destats_data.rds"))



# [2] Descriptive Statistics ---------------------------------------------------

# 1. Load data

data <- readRDS("data/destats_data.rds")

dim(data)
View(data)

# 2. Define estimation sample

variables <- c(
  "reg_serve2",
  "hub",
  "larger_car_flights",
  "smaller_car_flights",
  "max_precipave",
  "max_snowfall",
  "max_below0",
  "dist2",
  "slot",
  "lmaxpop",
  "lminpop"
)

sample <- data[complete.cases(data[, variables]), ]

nrow(sample)


# 3. Summary statistics

summary_stats <- function(x) {
  c(
    N = sum(!is.na(x)),
    Mean = mean(x, na.rm = TRUE),
    SD = sd(x, na.rm = TRUE),
    Min = min(x, na.rm = TRUE),
    Max = max(x, na.rm = TRUE)
  )
}

table3_variables <- c(
  "regional",
  "hub",
  "larger_car_flights",
  "smaller_car_flights",
  "max_precipave",
  "max_snowfall",
  "max_below0",
  "dist2",
  "slot",
  "maxpop",
  "minpop"
)

table3 <- t(sapply(sample[, table3_variables], summary_stats))

round(table3, 2)

# Owned regional, conditional on using a regional

regional_sample <- sample[sample$regional == 1, ]

round(summary_stats(regional_sample$own_regional), 2)

write.csv(table3, "data/table3_replication.csv")



# [3] Replication of Table 4 (Columns 3 and 4) ---------------------------------

# 1. Restrict the sample to four major airlines

sample4 <- subset(
  sample,
  carrier %in% c("CO", "DL", "NW", "US")
)

nrow(sample4)

table(sample4$carrier, sample4$reg_serve2)


# 2. Define model specifications

bottom43 <- c(
  "hub",
  "max_precipave",
  "max_snowfall",
  "max_below0",
  "dist2",
  "slot",
  "CO", "DL", "NW"
)

bottom44 <- c(
  bottom43,
  "larger_car_flights",
  "smaller_car_flights"
)

top <- c(
  "hub",
  "lmaxpop",
  "lminpop",
  "dist2",
  "slot",
  "CO", "DL", "NW"
)


# 3. Nested logit estimation function

fit_nested_logit <- function(data, bottom, top) {
  
  # Dependent variables
  y <- data$reg_serve2
  regional <- as.numeric(y != 0)
  owned <- as.numeric(y == 1)
  
  # Explanatory variable matrices
  X0 <- as.matrix(data[, bottom])
  Z0 <- as.matrix(data[, top])
  
  # Rescale variables for numerical stability
  sx <- sqrt(colMeans(X0^2))
  sz <- sqrt(colMeans(Z0^2))
  
  X <- sweep(X0, 2, sx, "/")
  Z <- sweep(Z0, 2, sz, "/")
  
  p <- ncol(X)
  q <- ncol(Z)
  
  # Numerically stable log(1 + exp(x))
  softplus <- function(x) {
    pmax(x, 0) + log1p(exp(-abs(x)))
  }
  
  # Negative log likelihood
  nll <- function(theta) {
    
    a <- theta[seq_len(p)]
    b <- theta[p + seq_len(q)]
    lambda <- theta[p + q + 1]
    
    u <- drop(X %*% a)
    IV <- softplus(u)
    v <- drop(Z %*% b) + lambda * IV
    
    sum(
      softplus(v) - regional * v +
        regional * softplus(u) - owned * u
    )
  }
  
  # Analytical gradient
  gradient <- function(theta) {
    
    a <- theta[seq_len(p)]
    b <- theta[p + seq_len(q)]
    lambda <- theta[p + q + 1]
    
    u <- drop(X %*% a)
    IV <- softplus(u)
    v <- drop(Z %*% b) + lambda * IV
    
    dv <- plogis(v) - regional
    
    c(
      drop(crossprod(X,
                     dv * lambda * plogis(u) +
                       regional * plogis(u) - owned)),
      drop(crossprod(Z, dv)),
      sum(dv * IV)
    )
  }
  
  # Estimate using multiple starting values
  starts <- c(-2, -1, -0.5, 0, 0.5)
  
  fits <- lapply(starts, function(lambda_start) {
    
    optim(
      par = c(rep(0, p + q), lambda_start),
      fn = nll,
      gr = gradient,
      method = "BFGS",
      control = list(maxit = 2000, reltol = 1e-13)
    )
  })
  
  # Compare optimization results
  diagnostics <- data.frame(
    Starting_value = starts,
    Log_likelihood = sapply(fits, function(x) -x$value),
    Convergence = sapply(fits, function(x) x$convergence)
  )
  
  print(diagnostics)
  
  # Select best converged solution
  valid <- which(diagnostics$Convergence == 0)
  
  if (length(valid) == 0) {
    stop("No model converged successfully.")
  }
  
  best <- valid[which.max(diagnostics$Log_likelihood[valid])]
  fit <- fits[[best]]
  
  # Standard errors
  H <- optimHess(fit$par, nll, gr = gradient)
  
  stopifnot(all(eigen(H, symmetric = TRUE)$values > 0))
  
  scale <- c(sx, sz, 1)
  
  coefficients <- fit$par / scale
  se <- sqrt(diag(solve(H))) / scale
  
  # Results table
  results <- data.frame(
    Nest = c(rep("Bottom", p),
             rep("Top", q),
             "Inclusive value"),
    Variable = c(bottom, top, "Regional"),
    Estimate = coefficients,
    SE = se
  )
  
  cat("\nObservations:", nrow(data), "\n")
  cat("Log likelihood:", -fit$value, "\n")
  
  return(results)
}

# 4. Replicate Table 4-3

result43 <- fit_nested_logit(
  data = sample4,
  bottom = bottom43,
  top = top
)

print(result43)

# 5. Replicate Table 4-4

result44 <- fit_nested_logit(
  data = sample4,
  bottom = bottom44,
  top = top
)

print(result44)

# 6. Save replication results

write.csv(result43,
          "data/table4_col3_replication.csv",
          row.names = FALSE)

write.csv(result44,
          "data/table4_col4_replication.csv",
          row.names = FALSE)



# [4] Modification -------------------------------------------------------------
# 1. Examine mixed-service routes

table(sample4$mixed)

table(sample4$mixed, sample4$reg_serve2)

prop.table(table(sample4$mixed))

# 2. Modification: Exclude mixed-service routes

sample4_nonmixed <- subset(sample4, mixed == 0)

nrow(sample4_nonmixed)

result44_modified <- fit_nested_logit(
  data = sample4_nonmixed,
  bottom = bottom44,
  top = top
)

print(result44_modified)

# [5] Extension ----------------------------------------------------------------
# 1. Extension: Add weather variables to the top nest

top_extended <- c(
  top,
  "max_precipave",
  "max_snowfall",
  "max_below0"
)

result44_extended <- fit_nested_logit(
  data = sample4,
  bottom = bottom44,
  top = top_extended
)

print(result44_extended)

result44_extended_nonmixed <- fit_nested_logit(
  data = sample4_nonmixed,
  bottom = bottom44,
  top = top_extended
)

print(result44_extended_nonmixed)

# 2. Calculate predicted probabilities

predict_probabilities <- function(data, results) {
  
  bottom <- results[results$Nest == "Bottom", ]
  top <- results[results$Nest == "Top", ]
  
  lambda <- results$Estimate[
    results$Nest == "Inclusive value"
  ]
  
  X <- as.matrix(data[, bottom$Variable])
  Z <- as.matrix(data[, top$Variable])
  
  u <- drop(X %*% bottom$Estimate)
  
  IV <- pmax(u, 0) + log1p(exp(-abs(u)))
  
  v <- drop(Z %*% top$Estimate) + lambda * IV
  
  p_regional <- plogis(v)
  p_owned_given_regional <- plogis(u)
  
  data.frame(
    Mainline = 1 - p_regional,
    Owned = p_regional * p_owned_given_regional,
    Independent = p_regional * (1 - p_owned_given_regional)
  )
}

# 3. Calculate average predicted probability changes

weather_change <- function(data, results, variable, increase) {
  original <- predict_probabilities(data, results)
  newdata <- data
  newdata[[variable]] <- newdata[[variable]] + increase
  changed <- predict_probabilities(newdata, results)
  
  100 * colMeans(changed - original)
}

snowfall_results <- rbind(
  
  Baseline = weather_change(
    sample4, result44, "max_snowfall", 10
  ),
  
  Modification = weather_change(
    sample4_nonmixed, result44_modified, "max_snowfall", 10
  ),
  
  Extension_A = weather_change(
    sample4, result44_extended, "max_snowfall", 10
  ),
  
  Extension_B = weather_change(
    sample4_nonmixed, result44_extended_nonmixed,
    "max_snowfall", 10
  )
)

round(snowfall_results, 2)


precipitation_results <- rbind(
  
  Baseline = weather_change(
    sample4, result44, "max_precipave", 10
  ),
  
  Modification = weather_change(
    sample4_nonmixed, result44_modified,
    "max_precipave", 10
  ),
  
  Extension_A = weather_change(
    sample4, result44_extended, "max_precipave", 10
  ),
  
  Extension_B = weather_change(
    sample4_nonmixed, result44_extended_nonmixed,
    "max_precipave", 10
  )
)

round(precipitation_results, 2)



# [6] Predicted Probabilities --------------------------------------------------

conditional_change <- function(data, results,
                               variable, increase) {
  
  # Regional routes only
  data <- subset(data, regional == 1)
  
  bottom <- results[results$Nest == "Bottom", ]
  
  X <- as.matrix(data[, bottom$Variable])
  
  original <- plogis(
    drop(X %*% bottom$Estimate)
  )
  
  newdata <- data
  
  newdata[[variable]] <- newdata[[variable]] + increase
  
  X_new <- as.matrix(newdata[, bottom$Variable])
  
  changed <- plogis(
    drop(X_new %*% bottom$Estimate)
  )
  
  100 * mean(changed - original)
}

conditional_snowfall <- c(
  
  Baseline = conditional_change(
    sample4, result44, "max_snowfall", 10
  ),
  
  Modification = conditional_change(
    sample4_nonmixed, result44_modified,
    "max_snowfall", 10
  ),
  
  Extension_A = conditional_change(
    sample4, result44_extended, "max_snowfall", 10
  ),
  
  Extension_B = conditional_change(
    sample4_nonmixed, result44_extended_nonmixed,
    "max_snowfall", 10
  )
)

round(conditional_snowfall, 2)



# [7] Save the results ---------------------------------------------------------

write.csv(result44_modified,
          "data/modification_results.csv",
          row.names = FALSE)

write.csv(result44_extended,
          "data/extension_a_results.csv",
          row.names = FALSE)

write.csv(result44_extended_nonmixed,
          "data/extension_b_results.csv",
          row.names = FALSE)

write.csv(snowfall_results,
          "data/snowfall_probability_changes.csv")

write.csv(precipitation_results,
          "data/precipitation_probability_changes.csv")

write.csv(conditional_snowfall,
          "data/conditional_snowfall_changes.csv")
