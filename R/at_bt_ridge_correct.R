#' Index of abundance for Eastern Bering Sea walleye pollock combining biomass 
#' estimates from the MACE acoustic trawl and GAP bottom trawl surveys. The 
#' original model was published by Monnahan et al. (2020) in the ICES journal:
#' https://academic.oup.com/icesjms/article/78/5/1826/6278035
#' 
#' This script is based on an updated version of the model by Jim Thorson. The
#' model was moved to RTMB, which allowed a ridge correction approach to be 
#' implemented.
#' 
#' At the moment, the model is indexed by depth intervals (<0.5m, 0.5-3m, 3-16m,
#' and >16m from the bottom) and returns the biomass (and SE) available for the 
#' two main surveys: bottom trawl and acoustic trawl, depending on the depth 
#' intervals sampled by those surveys, by combining the calculated index for a
#' subset of depth layers. The backscatter from the AVO survey is included in 
#' the model, but no biomass associated with AVO availability. 
#' 
#' Code updated and maintained by Sophia Wassermann

install <- "full"
source("R/requirements.R")

results_dir <- here("Results", "Correlations")
dir.create(results_dir, showWarnings = FALSE, recursive = TRUE)

# Read in data and set up model inputs ----------------------------------------
# Random starting values
set.seed(123)

year <- 2025  # static for now (but set up for updating annually)
dat <- read.csv(here("data", year, "dat_all.csv")) 
  # %>% filter(!grepl("AVO", Gear))  # to run the model without AVO

# # Thin AVO3 samples
# which_AVO3 <- which(dat$Gear == "AVO3")
# which_drop <- sample(which_AVO3, replace = FALSE, size = floor(length(which_AVO3) * 0.5))
# dat <- dat[-which_drop, ]

# Set up grid 
dat_sf <- st_as_sf(dat, coords = c("Lon", "Lat"))
year_set <- min(dat$Year):max(dat$Year)

# Get EBS area from akgfmaps
if(!file.exists(here("data", "ebs_grid.Rdata"))) {
  ebs <- akgfmaps::get_base_layers(select.region = "sebs")$survey.area
  ebs <- st_geometry(ebs)
  ebs <- st_transform(ebs, 4326)  # keep in lon/lat for grid creation
  
  grid <- st_make_grid(ebs, cellsize = 0.25)
  grid <- st_intersection(grid, ebs)
  grid <- st_make_valid(grid)
  save(grid, file = here("data", "ebs_grid.Rdata"))
} else {
  load(here("data", "ebs_grid.Rdata"))
}

grid_proj <- st_transform(grid, 3338)  # Reproject grid for accurate centroids
centroids <- st_centroid(grid_proj)
centroids <- st_transform(centroids, 4326) # Transform centroids back to lon/lat
extrap <- st_coordinates(centroids)
extrap <- cbind(Lon = extrap[, 1], 
                Lat = extrap[, 2],
                Area_in_survey_km2 = units::drop_units(st_area(grid)) / 1e6)

# Unpack data
b_i <- dat$Abundance
Gear <- dat$Gear
t_i <- dat$Year - min(dat$Year) + 1

# Construct mesh
mesh <- fm_mesh_2d(dat[, c("Lon", "Lat")], cutoff = 0.5)
spde <- fm_fem(mesh, order = 2)
A_is <- fm_evaluator(mesh, loc = as.matrix(dat[, c("Lon", "Lat")]))$proj$A
A_gs <- fm_evaluator(mesh, loc = as.matrix(extrap[, c("Lon", "Lat")]))$proj$A
area_g <- extrap[,"Area_in_survey_km2"]

# Extract
M0 <- spde$c0  # mass matrix
M1 <- spde$g1  # gradient matrix (first derivative)
M2 <- spde$g2  # stiffness matrix (second derivative / Laplacian)

# Factor-analysis dimensions
n_layers <- 4   # depth layers (<0.5m, 0.5-3m, 3-16m, >16m)
n_factors <- 3  # latent spatial factors (n_factors <= n_layers)

# Loadings are an [n_layers x n_factors] lower-triangular matrix, stored as the
# vector of its lower-triangle elements (column-major, diagonal included)
L_template <- matrix(0, n_layers, n_factors)
L_lower <- lower.tri(L_template, diag = TRUE)
n_loadings <- sum(L_lower)  # 9 for 4 layers x 3 factors (10 for 4 x 4)

L_init <- rnorm(n_loadings)

parlist <- list(
  mu_c = rep(0, n_layers),
  beta_ct = array(0, dim = c(n_layers, max(t_i))),
  epsilon_sct_raw = array(0, dim = c(mesh$n, n_factors, max(t_i))), # Latent factors
  omega_sc_raw = array(0, dim = c(mesh$n, n_factors)),  # Latent factors
  L_omega_vec = L_init,  # Factor loadings for omega
  L_epsilon_vec = diag(1, n_layers, n_factors)[L_lower],  # Factor loadings for epsilon
  log_catchability = c(0),  # Q = E( backscatter / biomass )
  ln_kappa = log(1),
  ln_q = log(1),
  ln_phi = log(1),
  invf_p = 0,
  invf_rho = 1,
  ln_sd = log(0.1)
)

# Model construction ----------------------------------------------------------
jnll_spde <- function(parlist, what = "jnll") {
  "c" <- ADoverload("c")
  "[<-" <- ADoverload("[<-")
  getAll(parlist)
  phi <- exp(ln_phi)
  p <- plogis(invf_p) + 1
  rho <- invf_rho # plogis()
  sd <- exp(ln_sd)

  # Unscaled Matérn precision matrix (variance absorbed into L)
  Q_spatial <- (exp(4 * ln_kappa) * M0 + 2 * exp(2 * ln_kappa) * M1 + M2)

  # Reconstruct [n_layers x n_factors] lower-triangular loading matrices
  L_omega <- matrix(0, n_layers, n_factors)
  L_omega[L_lower] <- L_omega_vec

  L_epsilon <- matrix(0, n_layers, n_factors)
  L_epsilon[L_lower] <- L_epsilon_vec
  
  # Calculate Covariance & Correlation Matrices across depth layers
  Cov_omega <- L_omega %*% t(L_omega) 
  sd_omega <- sqrt(diag(Cov_omega))
  Cor_omega <- Cov_omega / (sd_omega %*% t(sd_omega))
  
  Cov_epsilon <- L_epsilon %*% t(L_epsilon) 
  sd_epsilon <- sqrt(diag(Cov_epsilon))
  Cor_epsilon <- Cov_epsilon / (sd_epsilon %*% t(sd_epsilon))
  
  # Transform raw factors to correlated depth layers
  # omega_sc: [mesh$n x n_factors] %*% [n_factors x n_layers] = [mesh$n x n_layers]
  omega_sc <- omega_sc_raw %*% t(L_omega)

  # epsilon_sct: [mesh$n x n_layers x t]
  epsilon_sct <- array(0, dim = c(mesh$n, n_layers, max(t_i)))
  for(t_index in 1:max(t_i)) {
    epsilon_sct[,, t_index] <- epsilon_sct_raw[,, t_index] %*% t(L_epsilon)
  }
  
  omega_ic <- A_is %*% omega_sc
  
  # Likelihood terms
  # For the following lines: 1 = <0.5m, 2 = 0.5-3m, 3 = 3-16m, 4 = >16m
  nll_prior = nll_beta = nll_data = nll_epsilon = nll_omega = 0
  yhat <- numeric(length(b_i))  # Initialize vector for reporting b_i

  for(i in seq_along(b_i)) {
    # BT covers all intervals from <0.5 to the effective fishing height (16m)
    if(Gear[i] == "BT") {
      yhat[i] <- exp(ln_q + sum(A_is[i, ] * epsilon_sct[, 1, t_i[i]]) + beta_ct[1, t_i[i]] + mu_c[1] + omega_ic[i, 1]) + 
                 exp(ln_q + sum(A_is[i, ] * epsilon_sct[, 2, t_i[i]]) + beta_ct[2, t_i[i]] + mu_c[2] + omega_ic[i, 2]) +
                 exp(ln_q + sum(A_is[i, ] * epsilon_sct[, 3, t_i[i]]) + beta_ct[3, t_i[i]] + mu_c[3] + omega_ic[i, 3])
    }
    # AT disaggregated into 0.5-3, 3-16, and >16
    if(Gear[i] == "AT1") yhat[i] <- exp(sum(A_is[i, ] * epsilon_sct[, 2, t_i[i]]) + beta_ct[2, t_i[i]] + mu_c[2] + omega_ic[i, 2])
    if(Gear[i] == "AT2") yhat[i] <- exp(sum(A_is[i, ] * epsilon_sct[, 3, t_i[i]]) + beta_ct[3, t_i[i]] + mu_c[3] + omega_ic[i, 3]) 
    if(Gear[i] == "AT3") yhat[i] <- exp(sum(A_is[i, ] * epsilon_sct[, 4, t_i[i]]) + beta_ct[4, t_i[i]] + mu_c[4] + omega_ic[i, 4])
    # AVO only available for 3-16 and >16
    if(Gear[i] == "AVO2") yhat[i] <- exp(sum(A_is[i, ] * epsilon_sct[, 3, t_i[i]]) + beta_ct[3, t_i[i]] + mu_c[3] + omega_ic[i, 3] + log_catchability)
    if(Gear[i] == "AVO3") yhat[i] <- exp(sum(A_is[i, ] * epsilon_sct[, 4, t_i[i]]) + beta_ct[4, t_i[i]] + mu_c[4] + omega_ic[i, 4] + log_catchability)
    
    nll_data <- nll_data - RTMB:::Term(
      RTMB::dtweedie(
        x = b_i[i], 
        mu = yhat[i], 
        phi = phi,
        p = p, 
        log = TRUE
        )
      )
  }

  # Evaluate GMRF likelihoods for latent factors
  for(f_index in 1:n_factors) {
    nll_omega <- nll_omega - dgmrf(omega_sc_raw[, f_index], Q = Q_spatial, log = TRUE)
  }

  for(t_index in 1:max(t_i)) {
    for(f_index in 1:n_factors) {
      if(t_index == 1) {
        nll_epsilon <- nll_epsilon - dgmrf(epsilon_sct_raw[, f_index, t_index], 
                                           Q = Q_spatial, log = TRUE)
      } else {
        nll_epsilon <- nll_epsilon - dgmrf(epsilon_sct_raw[, f_index, t_index], 
                                           mu = rho * epsilon_sct_raw[, f_index, t_index - 1], 
                                           Q = Q_spatial, log = TRUE)
      }
    }
  }
  
  for(t_index in 1:max(t_i)) {
    for(c_index in 1:n_layers) {
      if(t_index == 1) {
        nll_beta <- nll_beta - dnorm(beta_ct[c_index, t_index], mean = 0, sd = sd, log = TRUE)
      } else {
        nll_beta <- nll_beta - dnorm(beta_ct[c_index, t_index], mean = rho * beta_ct[c_index, t_index - 1], sd = sd, log = TRUE)
      }
    }
  }
  
  nll_prior <- -1 * dnorm(ln_q, mean = 0, sd = 0.15, log = TRUE)
  if(what == "jnll") out <- nll_data + nll_epsilon + nll_beta + nll_omega + nll_prior
  if(what == "cond") out <- nll_data  # for cAIC
  
  # Derived calculations & Index construction
  index_ct <- matrix(0, nrow = n_layers, ncol = max(t_i))
  omega_gc <- A_gs %*% omega_sc
  epsilon_gct = D_gct = array(0, dim = c(length(area_g), n_layers, max(t_i)))

  for(t_index in 1:max(t_i)) {
    for(c_index in 1:n_layers) {
      epsilon_gct[, c_index, t_index] <- (A_gs %*% epsilon_sct[, c_index, t_index])[, 1]
      D_gct[, c_index, t_index] <- area_g * exp(A_gs %*% epsilon_sct[, c_index, t_index] + beta_ct[c_index, t_index] + mu_c[c_index] + omega_gc[, c_index])[, 1]
      index_ct[c_index, t_index] <- sum(area_g * exp(A_gs %*% epsilon_sct[, c_index, t_index] + beta_ct[c_index, t_index] + mu_c[c_index] + omega_gc[, c_index]))
    }
  }
  
  # Calculate proportion available to BT & AT surveys (their respective intervals)
  Ptrawl_t <- colSums(index_ct[1:3, ]) / colSums(index_ct)
  Paccoustic_t <- colSums(index_ct[2:4, ]) / colSums(index_ct)
  
  # reports
  REPORT(index_ct)
  REPORT(D_gct)
  REPORT(epsilon_gct)
  REPORT(yhat)
  REPORT(Ptrawl_t)
  REPORT(Paccoustic_t)
  REPORT(nll_data)
  REPORT(Cor_omega)
  REPORT(Cor_epsilon)
  REPORT(Cov_omega)
  REPORT(Cov_epsilon)
  REPORT(L_omega)
  REPORT(L_epsilon)
  REPORT(omega_sc_raw)
  REPORT(omega_sc)     # layer-level spatial field [mesh$n x n_layers]
  REPORT(epsilon_sct)  # layer-level spatio-temporal field [mesh$n x n_layers x t]
  # bias-correction and SEs (be parsimonious to avoid memory issue)
  if(isTRUE(extra_adreport)) {
    ADREPORT(Ptrawl_t)
    ADREPORT(Paccoustic_t)
  }
  ADREPORT(index_ct)
  # ADREPORT(Cor_omega)
  # ADREPORT(Cor_epsilon)
  # ADREPORT(D_gct)  # too computationally expensive (CHOLMOD error 'problem too large')
  return(out)
}

extra_adreport <- FALSE
jnll_spde(parlist)

# 
map <- list(
  # L_epsilon_vec = factor(rep(NA, length(parlist$L_epsilon_vec)))
  # L_omega_vec = factor(c(1:6, rep(NA, 4)))
)
map$invf_rho <- factor(NA)
#map$ln_sd = factor(NA)
map$ln_q <- factor(NA)
  
build_obj <- function() {
  MakeADFun( 
    func = jnll_spde,
    par = parlist,
    random = c("epsilon_sct_raw", "beta_ct", "omega_sc_raw"),
    silent = TRUE,
    #profile = "mu_c",
    map = map,
    ridge.correct = TRUE
  )
}

# Run model -------------------------------------------------------------------
# start <- Sys.time()
obj <- build_obj()
opt <- nlminb(obj$par, 
              obj$fn, 
              obj$gr, 
              control = list(iter.max = 1e4, eval.max = 1e4, trace = 1))
check_estimability(obj)

# extra optimization
# opt <- nlminb(opt$par, 
#               obj$fn, 
#               obj$gr, 
#               control = list(iter.max = 1e4, eval.max = 1e4, trace = 1))

parlist <- obj$env$parList()  # parameter estimates
Hess <- optimHess(opt$par, obj$fn, obj$gr)

# Get epsilon estimator (bias correction)
biascor <- sdreport(obj, 
                    par.fixed = opt$par,
                    hessian.fixed = Hess,
                    getReportCovariance = FALSE,
                    # bias.correct.control = list(sd = FALSE, split = NULL, nsplit = 10),
                    # skip.delta.method = FALSE, 
                    bias.correct = TRUE)

# Get SEs
extra_adreport <- TRUE
obj <- build_obj()  # re-tape so the extra ADREPORTs are included
sdrep <- sdreport(obj,
                  par.fixed = opt$par,
                  hessian.fixed = Hess, 
                  bias.correct = FALSE,
                  getReportCovariance = FALSE)
rep <- obj$report()
# end <- Sys.time()
# runtime <- end - start
# cat("Model took", round(runtime, 2), attr(runtime, "units"), "\n")

# Check convergence
opt$convergence
opt$message
max(abs(obj$gr(opt$par)))  # max gradient
sdrep$pdHess  # Hessian pos def?

save(obj, opt, parlist, Hess, biascor, sdrep, rep, year_set, file = here(results_dir, "model.RData"))

omega_sc <- rep$omega_sc

# Table of standard errors, etc -----------------------------------------------
if (!exists("obj")) {load(here(results_dir, "model.RData"))}

# Extract parameter estimates and standard errors from sdreport, calculate CI
param_table <- as.data.frame(summary(sdrep, "fixed")) %>%
  mutate(Lower = Estimate - 1.96 * `Std. Error`,
         Upper = Estimate + 1.96 * `Std. Error`,
         CI = sprintf("%.2f (%.2f–%.2f)", Estimate, Lower, Upper)) 

# Set parameter names
param_table$parameter <- rownames(param_table)
rownames(param_table) <- NULL

param_table$description <- case_when(
  grepl("mu_c", param_table$parameter) ~ "Median for layer",
  grepl("log_catchability", param_table$parameter) ~ "Log catchability for AVO",
  grepl("ln_kappa", param_table$parameter) ~ "Spatial decorrelation rate",
  grepl("L_omega_vec", param_table$parameter) ~ "Spatial factor loading (omega)",
  grepl("L_epsilon_vec", param_table$parameter) ~ "Spatio-temporal factor loading (epsilon)",
  grepl("ln_phi", param_table$parameter) ~ "Tweedie dispersion parameter",
  grepl("invf_p", param_table$parameter) ~ "Tweedie power parameter",
  grepl("ln_sd", param_table$parameter) ~ "Log SD of AR(1) process for beta_ct"
)

# Select final columns
param_table <- param_table %>%
  select(parameter, description, Estimate, `Std. Error`, CI)
param_table

write.csv(param_table, here(results_dir, "parameter_estimates.csv"), row.names = FALSE)

# Extract index and proportion ------------------------------------------------
# Extract index
SD_report <- as.list(sdrep, report = TRUE, what = "Std. Error")
cov <- as.list(sdrep, report = TRUE, what = "")
index_ct <- as.list(biascor, report = TRUE, what = "Est. (bias.correct)")$index_ct
index_se_ct <- SD_report$index_ct
#index_ct = rep$index_ct
epshat_sct <- as.list(sdrep, report = FALSE, what = "Std. Error")$epsilon_sct
epshat_gct <- rep$epsilon_gct
Dhat_gct <- rep$D_gct

# Proportions
prop_ct <- sweep(index_ct, MARGIN = 2, STAT = colSums(index_ct), FUN = "/")

prop_bt <- colSums(index_ct[1:3, ]) / colSums(index_ct)
prop_at <- colSums(index_ct[2:4, ]) / colSums(index_ct)

# Residuals -------------------------------------------------------------------
# Get model outputs and fitted values
yhat <- rep$yhat 

# Extract Tweedie parameters
p <- plogis(opt$par["invf_p"]) + 1  # transform back to (1, 2)
phi <- exp(opt$par["ln_phi"])  # dispersion

# Simulate from Tweedie distribution using yhat
n_sims <- 250
simulated_data <- matrix(NA, nrow = length(b_i), ncol = n_sims)

for (i in seq_len(n_sims)) {
  # rtweedie accepts a vector for mu
  simulated_data[, i] <- tweedie::rtweedie(
    n = length(b_i), 
    mu = yhat, 
    phi = phi, 
    power = p
  )
}

# Create DHARMa residuals
simulated_residuals <- createDHARMa(
  simulatedResponse = simulated_data,
  observedResponse = b_i,
  fittedPredictedResponse = yhat,
  integerResponse = TRUE  # prevent artificial stacking from exact 0s
)

# Standard DHARMa diagnostic plots (Q-Q plot, residuals vs. fitted)
plot(simulated_residuals)

# # Tests for 'bad' q-q plot
# # Run robust bootstrap outlier test, looking for p > 0.05
# testOutliers(simulated_residuals, type = "bootstrap")

# # Try KS test on a random subset of 300 points, looking for p close to 0.05
# sub_idx <- sample(1:length(b_i), 300)
# ks.test(dharma_residuals[sub_idx], "punif")

# Create dataframe with spatial info
residuals_df <- data.frame(
  Lon = dat$Lon,
  Lat = dat$Lat,
  Year = dat$Year,
  Gear = dat$Gear,
  Residual = residuals(simulated_residuals, quantileFunction = qnorm)
) 

# Convert residuals to sf points
residuals_sf <- st_as_sf(residuals_df, coords = c("Lon", "Lat"), crs = 4326)

# Prepare grid polygon sf object
plotgrid <- st_sf(geometry = grid, crs = st_crs(grid))
plotgrid$id <- 1:nrow(plotgrid)

# Ensure CRS match for spatial join
residuals_sf <- st_transform(residuals_sf, st_crs(plotgrid))

# Spatial join: assign grid cell 'id' directly to each point
grid_residuals <- st_join(residuals_sf, plotgrid["id"]) %>%
  st_drop_geometry() %>%
  summarise(
  .by = c(id, Year, Gear),
  Residual = mean(Residual, na.rm = TRUE)
  )

# Merge mean residuals back to the grid for plotting & save file
plotgrid_residuals <- left_join(plotgrid, grid_residuals, by = "id") |>
  filter(!is.na(Residual))

saveRDS(plotgrid_residuals, file = here(results_dir, "residuals.RDS"))

# Plot map
gears <- unique(plotgrid_residuals$Gear)
for(i in 1:length(gears)) {
  ggplot(plotgrid_residuals %>% filter(Gear == gears[i])) +
    geom_sf(aes(fill = Residual, color = Residual)) +
    scale_color_distiller(palette = "PuOr") +
    scale_fill_distiller(palette = "PuOr") +
    facet_wrap(~Year) +
    labs(
      fill = "Residual", 
      color = "Residual", 
      title = gears[i]
    ) +
    theme(
      axis.title = element_blank(),
      axis.text = element_blank(),
      axis.ticks = element_blank()
    ) 

  ggsave(filename = here(results_dir, paste0("residuals_", gears[i], ".png")),
        width = 8, height = 5, units = "in", dpi = 300)
}

# Pairwise predicted random effects -------------------------------------------
# Layer-level fields (epsilon_sct_raw holds the n_factors latent factors instead)
eps_array <- rep$epsilon_sct

effect_df <- data.frame(
  depth1 = as.vector(eps_array[, 1, ]),
  depth2 = as.vector(eps_array[, 2, ]),
  depth3 = as.vector(eps_array[, 3, ]),
  depth4 = as.vector(eps_array[, 4, ]),
  year = rep(year_set, each = dim(eps_array)[1])
)

depths <- c("<0.5m", "0.5-3m", "3-16m", ">16m")

pairwise_plots <- function(df, labels, transform = identity, type) {
  data_cols <- setdiff(names(df), "year")
  pairs <- combn(data_cols, 2, simplify = FALSE)
  plots <- lapply(seq_along(pairs), function(i) {
    p <- pairs[[i]]
    col1 <- p[1]
    col2 <- p[2]
    
    df_pair <- data.frame(
      var1 = transform(df[[col1]]),
      var2 = transform(df[[col2]]),
      year = df[["year"]]
    )
    range_limits <- range(c(df_pair$var1, df_pair$var2), na.rm = TRUE)
    lbl1 <- labels[match(col1, data_cols)]
    lbl2 <- labels[match(col2, data_cols)]

    ggplot(df_pair, aes(x = var1, y = var2)) +
      geom_point(alpha = 0.3, color = "darkorchid") +
      geom_abline(intercept = 0, slope = 1, linetype = "dashed") +
      coord_fixed(xlim = range_limits, ylim = range_limits) +
      facet_wrap(~ year) +
      xlab(lbl1) +
      ylab(lbl2) +
      labs(title = paste0(lbl1, " vs. ", lbl2)) +
      labs(color = NULL)
  })

  names(plots) <- combn(labels, 2, FUN = function(x) paste(x[1], x[2], sep = "_"))
  for(pair in names(plots)) {
    clean_name <- gsub("[<>]", "", pair) # remove '<' and '>' from filenames
    ggsave(plots[[pair]], filename = here(results_dir, "pairwise", paste0(type, "_", clean_name, ".png")),
           width = 150, height = 150, units = "mm", dpi = 300, bg = "white")
  }
}

dir.create(here(results_dir, "pairwise"), showWarnings = FALSE)

pairwise_effects <- pairwise_plots(
  df = effect_df,
  labels = depths,
  transform = identity,
  type = "effects"
)

# Pairwise predicted density by depth -----------------------------------------
Dhat_by_depth <- lapply(1:4, function(c) {
  as.vector(Dhat_gct[, c, ])
})

density_df <- data.frame(
  depth1 = Dhat_by_depth[[1]],
  depth2 = Dhat_by_depth[[2]],
  depth3 = Dhat_by_depth[[3]],
  depth4 = Dhat_by_depth[[4]],
  year = rep(year_set, each = dim(Dhat_gct)[1])
)

pairwise_density <- pairwise_plots(
  df = density_df,
  labels = depths,
  transform = log,
  type = "density"
)

# Plot densities & spatiotemporal term ----------------------------------------
plot_spatial_data <- function(grid, data_array, year_set, interval_labels, output_prefix, log_transform = TRUE) {
  n_intervals <- dim(data_array)[2]  # [g, c_index, t]  
  
  for(c_index in 1:n_intervals) {
    slice <- data_array[, c_index, , drop = FALSE]

    # Convert to long data frame
    df <- as.data.frame(slice)
    colnames(df) <- year_set
    df$id <- 1:nrow(df)
    
    plotgrid <- st_sf(geometry = grid, crs = st_crs(grid))
    plotgrid$id <- 1:nrow(plotgrid)
    
    plotgrid_long <- left_join(plotgrid, df, by = "id") %>%
      pivot_longer(cols = all_of(as.character(year_set)),
                   names_to = "year",
                   values_to = "value")
    
    if(log_transform == TRUE) {
      plotgrid_long$value <- log(plotgrid_long$value)
    }

    ggplot(plotgrid_long) +
      geom_sf(aes(fill = value, color = value)) +
      scale_fill_viridis(na.value = NA) +
      scale_color_viridis(na.value = NA) +
      facet_wrap(~year) +
      labs(fill = "value", color = "value") +
      theme(axis.title = element_blank(),
            axis.text = element_blank(),
            axis.ticks = element_blank())
    
    # Save
    ggsave(
      filename = here(results_dir, paste0(output_prefix, "_", interval_labels[c_index], ".png")),
      width = 7.5, height = 5, units = "in", dpi = 300
    )
    saveRDS(
      plotgrid_long, 
      here(results_dir, paste0(output_prefix, "_", interval_labels[c_index], ".rds"))
    )
  }
}

interval_labels = c("0.5", "0.5-3", "3-16", "16")
# Log density by depth interval
plot_spatial_data(grid, Dhat_gct, year_set, interval_labels, "Densities", log_transform = TRUE)
# Spatio-temporal term (eps) by depth interval
plot_spatial_data(grid, epshat_gct, year_set, interval_labels, "eps", log_transform = FALSE)

# Log density by survey 
D_bt_gt <- apply(Dhat_gct[, 1:3, ], c(1,3), sum)  # BT
D_at_gt <- apply(Dhat_gct[, 2:4, ], c(1,3), sum)  # AT
D_gzt <- array(NA, dim = c(nrow(D_bt_gt), 2, ncol(D_bt_gt)))  # Combine into one array [g, c_index, t]
D_gzt[, 1, ] <- D_bt_gt
D_gzt[, 2, ] <- D_at_gt
plot_spatial_data(grid, D_gzt, year_set, c("BT", "AT"), "Densities", log_transform = TRUE)

# Proportion of density by survey
prop_bt_gt <- D_bt_gt / apply(Dhat_gct, c(1,3), sum)    # BT proportion
prop_at_gt <- D_at_gt / apply(Dhat_gct, c(1,3), sum)    # AT proportion
D_gzt_prop <- array(NA, dim = c(nrow(D_bt_gt), 2, ncol(D_bt_gt)))
D_gzt_prop[, 1, ] <- prop_bt_gt
D_gzt_prop[, 2, ] <- prop_at_gt
plot_spatial_data(grid, D_gzt_prop, year_set, c("BT", "AT"), "Proportion", log_transform = FALSE)

# Time series of proportion available by survey -------------------------------
# Intercepts and data availability
cbind(t(parlist$beta_ct),
      tapply(dat$Abundance, INDEX = list(factor(dat$Year, levels = year_set), dat$Gear), FUN = length))

indices <- data.frame(Year = year_set,
                      BT = colSums(index_ct[1:3, ]),
                      AT = colSums(index_ct[2:4, ])) 

avail_gear <- rbind(
  cbind.data.frame(Year = year_set, 
                   Proportion = prop_at, 
                   SD = SD_report$Paccoustic_t,
                   Gear = "AT"),
  cbind.data.frame(Year = year_set, 
                   Proportion = prop_bt, 
                   SD = SD_report$Ptrawl_t,
                   Gear = "BT")) 

write.csv(avail_gear, here(results_dir, "availability_gear.csv"), row.names = FALSE)

# Get years where there was a survey
at_years <- unique(dat[dat$Gear == "AT1", ]$Year)
bt_years <- unique(dat[dat$Gear == "BT", ]$Year)

survey_yr_points <- avail_gear %>% 
  filter((Gear == "AT" & Year %in% at_years) | 
           (Gear == "BT" & Year %in% bt_years)) %>%
  mutate(Gear = factor(Gear, levels = c("AT", "BT")))

gear_plot <- ggplot() +
  geom_line(data = avail_gear, 
            aes(x = Year, y = Proportion, color = Gear)) +
  geom_point(data = survey_yr_points,
             aes(x = Year, y = Proportion, color = Gear, shape = Gear)) +
  geom_ribbon(data = avail_gear, 
              aes(x = Year, ymin = (Proportion - 2 * SD), ymax = (Proportion + 2 * SD), fill = Gear), alpha = 0.4) +
  scale_color_manual(values = c("#35a1ab", "#3d5297")) +
  scale_fill_manual(values = c("#35a1ab", "#3d5297")) +
  ylim(0, NA) +
  xlab("")
gear_plot

ggsave(gear_plot, filename = here(results_dir, "avail_gear_plot.png"),
       width = 150, height = 90, units = "mm", dpi = 300)

# Bar plot of proportion available by depth -----------------------------------
avail_depth <- data.frame(t(prop_ct))
colnames(avail_depth) <- c("<0.5m", "0.5-3m", "3-16m", ">16m")
avail_depth$Year <- year_set
avail_depth <- reshape2::melt(avail_depth, 
                              id.vars = "Year",
                              variable.name = "Height",
                              value.name = "Proportion") %>%
  mutate(Height = factor(Height, levels = c(">16m", "3-16m", "0.5-3m", "<0.5m")))

write.csv(avail_depth, here(results_dir, "availability_depth.csv"), row.names = FALSE)

depth_plot <- ggplot(avail_depth) +
  geom_bar(aes(x = Year, y = Proportion, fill = Height), 
           position = "fill", stat = "identity") +
  scale_fill_viridis(option = "mako", discrete = TRUE, direction = -1, begin = 0.1, end = 0.9) +
  xlab("")
depth_plot

ggsave(depth_plot, filename = here(results_dir, "avail_depth_plot.png"),
       width = 150, height = 90, units = "mm", dpi = 300)

# Index by depth (with SE) ----------------------------------------------------
# Get index values by depth interval
ind_depth <- data.frame(Year = year_set,
                        depth1 = t(index_ct)[,1],
                        depth2 = t(index_ct)[,2],
                        depth3 = t(index_ct)[,3],
                        depth4 = t(index_ct)[,4]) %>%
  melt(id.vars = "Year", variable.name = "Height", value.name = "Estimate") %>%
  # Get index SD by depth interval
  bind_cols(SD = melt(data.frame(Year = year_set, 
                                 t(index_se_ct)), 
                      id.vars = "Year", value.name = "SD")$SD) %>%
  mutate(Height = factor(Height, 
                         levels = c("depth4", "depth3", "depth2", "depth1"), 
                         labels = c(">16m", "3-16m", "0.5-3m", "<0.5m"))) %>%
  mutate(Estimate = Estimate / 1000000000,
         SD = SD / 1000000000)

write.csv(ind_depth, here(results_dir, "index_depth.csv"), row.names = FALSE)

ind_depth_plot <- ggplot() +
  geom_line(data = ind_depth, 
            aes(x = Year, y = Estimate, color = Height)) +
  # geom_point(data = survey_yr_points,
  #            aes(x = Year, y = Proportion, color = Gear, shape = Gear)) +
  geom_ribbon(data = ind_depth, 
              aes(x = Year, ymin = (Estimate - 2 * SD), ymax = (Estimate + 2 * SD), fill = Height), alpha = 0.4) +
  scale_color_viridis(option = "mako", discrete = TRUE, direction = -1, begin = 0.1, end = 0.9) +
  scale_fill_viridis(option = "mako", discrete = TRUE, direction = -1, begin = 0.1, end = 0.9) +
  ylab("Biomass (Mt)") + xlab("")
ind_depth_plot

ggsave(ind_depth_plot, filename = here(results_dir, "index_depth_plot.png"),
       width = 150, height = 90, units = "mm", dpi = 300)

# Index by gear ---------------------------------------------------------------
# 0.5-3m and 3-16m are sampled by both gears, so each layer is joined to every
# gear that samples it (case_when() would assign shared layers to one gear only)
gear_heights <- tribble(
  ~Height,  ~Gear,
  "<0.5m",  "BT",
  "0.5-3m", "BT",
  "3-16m",  "BT",
  "0.5-3m", "AT",
  "3-16m",  "AT",
  ">16m",   "AT"
)

index_gear <- ind_depth %>%
  mutate(Height = as.character(Height)) %>%
  inner_join(gear_heights, by = "Height", relationship = "many-to-many") %>%
  summarize(
    .by = c(Year, Gear),
    Estimate = sum(Estimate),
    SD = sum(SD)
  ) 

survey_yr_points2 <- index_gear %>% 
  filter((Gear == "AT" & Year %in% at_years) | 
           (Gear == "BT" & Year %in% bt_years)) %>%
  mutate(Gear = factor(Gear, levels = c("AT", "BT")))

index_gear_plot <- ggplot() +
  geom_line(data = index_gear, 
            aes(x = Year, y = Estimate, color = Gear)) +
  geom_point(data = survey_yr_points2,
             aes(x = Year, y = Estimate, color = Gear, shape = Gear)) +
  geom_ribbon(data = index_gear, 
              aes(x = Year, ymin = (Estimate - 2 * SD), ymax = (Estimate + 2 * SD), fill = Gear), alpha = 0.4) +
  scale_color_manual(values = c("#35a1ab", "#3d5297")) +
  scale_fill_manual(values = c("#35a1ab", "#3d5297")) +
  ylim(0, NA) +
  xlab("") + ylab("Biomass (Mt)")
index_gear_plot

ggsave(index_gear_plot, filename = here(results_dir, "index_gear_plot.png"),
       width = 150, height = 90, units = "mm", dpi = 300)

# Combine together ------------------------------------------------------------
# Both plots together
avail_both <- cowplot::plot_grid(depth_plot, gear_plot, labels = c("A", "B"), ncol = 1)

ggsave(avail_both, filename = here(results_dir, "avail_both.png"),
       width = 150, height = 150, units = "mm", dpi = 300)

# Covariance and correlation matrices -----------------------------------------
# Extract correlation matrices
cor_omega <- rep$Cor_omega
cor_epsilon <- rep$Cor_epsilon
rownames(cor_omega) <- colnames(cor_omega) <- depths
rownames(cor_epsilon) <- colnames(cor_epsilon) <- depths

# Extract covariance matrices
cov_omega <- rep$Cov_omega
cov_epsilon <- rep$Cov_epsilon
rownames(cov_omega) <- colnames(cov_omega) <- depths
rownames(cov_epsilon) <- colnames(cov_epsilon) <- depths

# Plot as heatmap
plot_heatmap <- function(mat, title, limits = c(-1, 1), is_correlation = TRUE) {
  df <- melt(mat)
  
  p <- ggplot(df, aes(x = Var1, y = Var2, fill = value)) +
    geom_tile(color = "white", linewidth = 0.5) +
    geom_text(aes(label = sprintf("%.2f", value)), color = "white", size = 4) +
    labs(title = title, x = "", y = "") 

  if (is_correlation) {
    p <- p + scale_fill_gradient2(low = "#7f3b08", mid = "white", high = "#2d094b", 
                                 limits = limits, name = "Correlation")
  } else {
    p <- p + scale_fill_viridis(option = "inferno", begin = 0.1,end = 0.9, name = "Covariance")
  }
  return(p)
}

# Combine plots and save 
cor_cov <- cowplot::plot_grid(
  plot_heatmap(cor_omega, "Spatial Correlation (Omega)"), 
  plot_heatmap(cor_epsilon, "Spatio-Temporal Correlation (Epsilon)"), 
  plot_heatmap(cov_omega, "Spatial Covariance (Omega)", is_correlation = FALSE), 
  plot_heatmap(cov_epsilon, "Spatio-Temporal Covariance (Epsilon)", is_correlation = FALSE), 
  ncol = 2)
cor_cov
ggsave(here(results_dir, "correlation_covariance.png"), cor_cov, width = 10, height = 8, dpi = 300)

# plot omega_sc
mesh_coords <- as.data.frame(mesh$loc[, 1:2])
colnames(mesh_coords) <- c("Lon", "Lat")

omega_mesh_df <- cbind(mesh_coords, as.data.frame(rep$omega_sc_raw))

omega_mesh_long <- pivot_longer(
  omega_mesh_df,
  cols = paste0("V", seq_len(n_factors)),
  names_to = "layer",
  values_to = "omega"
) 

ggplot(omega_mesh_long, aes(x = Lon, y = Lat, color = omega)) +
  geom_point(size = 1.5) +
  scale_color_viridis() +
  facet_wrap(~ layer) 

ggplot(omega_mesh_long %>% filter(layer == paste0("V", n_factors)), aes(x = Lon, y = Lat, color = omega)) +
  geom_point(size = 1.5) +
  scale_color_viridis()

ggsave(index_both, filename = here(results_dir, "index_both.png"),
       width = 150, height = 150, units = "mm", dpi = 300)

# Calculate cAIC --------------------------------------------------------------
# Extract conditional negative log-likelihood
nll_cond <- obj$report()$nll_data

# Fixed effect degrees of freedom (number of estimated non-random parameters)
p_fixed <- length(opt$par)

# Create map to fix all parameters except random effects at their MLE values
parlist_hat <- obj$env$parList()
map_all_fixed <- lapply(parlist_hat, function(x) factor(rep(NA, length(x))))

# Un-map the random effect structures so they are treated as active parameters
map_all_fixed$epsilon_sct_raw <- NULL
map_all_fixed$beta_ct         <- NULL
map_all_fixed$omega_sc_raw    <- NULL

# Build temporary RTMB objects for random effect Hessians (without random = ...)
obj_u_joint <- MakeADFun(
  func = function(p) jnll_spde(p, what = "jnll"),
  par  = parlist_hat,
  map  = map_all_fixed,
  silent = TRUE
)

obj_u_cond <- MakeADFun(
  func = function(p) jnll_spde(p, what = "cond"),
  par  = parlist_hat,
  map  = map_all_fixed,
  silent = TRUE
)

# Extract empirical Bayes estimates vector for random effects
u_hat <- obj_u_joint$par

# Compute sparse Hessians w.r.t. random effects
# he() returns dense matrices, so convert to sparse symmetric matrices
H_joint <- forceSymmetric(Matrix(obj_u_joint$he(u_hat), sparse = TRUE))
H_cond  <- forceSymmetric(Matrix(obj_u_cond$he(u_hat), sparse = TRUE))

# Calculate Effective Degrees of Freedom for random effects: tr(H_joint^-1 * H_cond)
# tr(A^-1 B) = sum_ij (A^-1)_ij * B_ij for symmetric B, so only the entries of
# H_joint^-1 where H_cond is nonzero are needed. TMB:::solveSubset() computes
# these from the sparse Cholesky factor (selected inversion), which covers the
# sparsity pattern of H_cond and avoids the full dense solve.
H_joint_inv <- TMB:::solveSubset(H_joint)
edf_u <- sum(as(H_joint_inv, "generalMatrix") * as(H_cond, "generalMatrix"))

# Total Effective Degrees of Freedom and cAIC
EDF <- p_fixed + edf_u
EDF
cAIC <- 2 * nll_cond + 2 * EDF
cAIC

# Make a table and write to .csv
caic_table <- data.frame(
  Metric = c("Conditional NLL", "Fixed Effect DF", "Random Effect EDF", "Total EDF", "cAIC"),
  Value  = c(nll_cond, p_fixed, edf_u, EDF, cAIC)
)
write.csv(caic_table, file = here(results_dir, "cAIC.csv"), row.names = FALSE)
