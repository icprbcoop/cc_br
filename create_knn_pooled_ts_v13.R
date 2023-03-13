# -----------------------------------------------------------------------------
# -----------------------------------------------------------------------------
# CREATE POOLED RUN SETS USING K-NN SAMPLING
#   - with time series of length 30*M
# -----------------------------------------------------------------------------
# -----------------------------------------------------------------------------

# This script depends on having values for
# K <- 8 # K for the K-NN method ~ sqrt(n)
# M <- 10 # number of runs in a pool; used m=10 for EWRI pres
# nts <- 30*M # length of each pooled run time series is 30*M
# Np <- 50 # number of pooled run time series; used Np = 500 for EWRI present.
# eras <- c(1965, 1995, 2025, 2055, 2085)
# rcps <- c("rcp26", "rcp45", "rcp60", "rcp85") - or some subset

# # Testing new K-NN feature vector
# K <- 8 # K for the K-NN method ~ sqrt(n)
# M <- 1 # number of runs in a pool; used m=10 for EWRI pres
# nts <- 30*M # length of each pooled run time series is 30*M
# Np <- 5 # number of pooled run time series; used Np = 500 for EWRI present.
# eras <- c(1965, 1995, 2025, 2055, 2085)
# # rcps <- c("rcp26", "rcp45", "rcp60", "rcp85")
# rcps <- c("rcp60")

#------------------------------------------------------------------------------
# PRELIMINARIES----------------------------------------------------------------
#------------------------------------------------------------------------------
# Need list of all runs used for pool
# Also grab p & t std's for future use
met_run_list_by_era_df <- met_run_ltstats_df %>%
  dplyr::filter(rcp %in% rcps) %>%
  # dplyr::mutate(across(starts_with("tlt"), ~ round(.x, 2))) %>%
  # dplyr::mutate(across(starts_with("tlt"), round, 2)) %>% - also works
  dplyr::select(run, rcp, era, pltmean, pltsd, pltmin, pltmax, pltsd_mean,
                tltmean, tltsd, tltmin, tltmax, tltsd_mean) %>%
  dplyr::mutate(x0_1 = -999, x0_2 = -999, xp_1 = -999, xp_2 = -999)

met_run_list_df <- met_run_list_by_era_df %>%
  filter(era == 1965) %>%
  select(run)

# Count the number of filtered runs in RCP being considered
nrun <- length(met_run_list_df$run)

# Create df with annual p's, t's, regress. coeff., and residuals---------------
met_annual_resid_df0 <- inner_join(met_annual_df0, met_run_list_df, 
                                   by = "run") %>%
  dplyr::mutate(t_b0 = -9999.9, t_b1 = -9999.9, 
                t_regress = -9999.9, t_resid = -9999.9,
                p_b0 = -9999.9, p_b1 = -9999.9, 
                p_regress = -9999.9, p_resid = -9999.9)

# For each run, for each era, compute b0 and b1 regression coeffs. for p and t
for(irun in 1:nrun){ # use irun in 1:nrun
  # First, grab a run
  run_name <- met_run_list_df[[irun,1]]
  for(iiera in 1:5){
    met_regress <- met_annual_df0 %>%
      filter(run == run_name) %>%
      filter(iera == iiera) %>%
      arrange(iera, jyear)
    t.lm <- lm(tave_annual ~ jyear, met_regress)
    b0 <- t.lm$coefficients[1]
    b1 <- t.lm$coefficients[2]
    met_annual_resid_df0 <- met_annual_resid_df0 %>%
      # mutate(t_b0 = case_when(run==run_name & iera==iiera ~ b0,
      #                         TRUE ~ t_b0),
      #        t_b1 = case_when(run==run_name & iera==iiera ~ b1,
      #                         TRUE ~ t_b1))
    mutate(t_b0 = if_else(run==run_name & iera==iiera, b0, t_b0),
           t_b1 = if_else(run==run_name & iera==iiera, b1, t_b1))
    p.lm <- lm(pave_annual ~ jyear, met_regress)
    b0 <- p.lm$coefficients[1]
    b1 <- p.lm$coefficients[2]
    met_annual_resid_df0 <- met_annual_resid_df0 %>%
      # mutate(p_b0 = case_when(run==run_name & iera==iiera ~ b0,
      #                         TRUE ~ p_b0),
      #        p_b1 = case_when(run==run_name & iera==iiera ~ b1,
      #                         TRUE ~ p_b1))
    mutate(p_b0 = if_else(run==run_name & iera==iiera, b0, p_b0),
           p_b1 = if_else(run==run_name & iera==iiera, b1, p_b1))
  }
}

# Save regress. coeffs. and predictions and residuals
met_annual_resid_df <- met_annual_resid_df0 %>%
  mutate(t_regress = t_b0 + t_b1*jyear, t_resid = tave_annual - t_regress,
         p_regress = p_b0 + p_b1*jyear, p_resid = pave_annual - p_regress)
    
# Info for k-nn distances------------------------------------------------------
# Write the temperature values needed for k-nn distances into met_run_list_by_era_df
for(irun in 1:nrun){ # use irun in 1:nrun
  # First, grab a run
  run_name <- met_run_list_df[[irun,1]]
  
  # do eras 2, 3, 4, and 5 - they use jyear 29 & 30
  for(iiera in 2:5){
    # record t's needed to compute k-nn feature vector distances
    # met_temp <- met_annual_df0 %>%
    met_temp <- met_annual_resid_df %>%
      filter(run == run_name) %>%
      filter(iera == iiera | iera == iiera-1) %>%
      # filter(jyear >= 29) %>%
      filter(jyear >= 30) %>%
      arrange(iera, jyear)
    
    # for each run, each era, x01 and x02 are last two temp resid values, jyear=29 and jyear=30
    #   and xp1 and xp2 are last two temp resid values of previous era
    # NEW: for each run, each era, x01 and x02 ore last t and p resid values, jyear=30
    #   and xp1 and xp2 are last t and p resid values of previous era (jyear=30)
    # xp1 <- met_temp$t_resid[1]
    # xp2 <- met_temp$t_resid[2]
    # x01 <- met_temp$t_resid[3]
    # x02 <- met_temp$t_resid[4]
    xp1 <- met_temp$t_resid[1]
    xp2 <- met_temp$p_resid[1]
    x01 <- met_temp$t_resid[2]
    x02 <- met_temp$p_resid[2]
    
    met_run_list_by_era_df <- met_run_list_by_era_df %>%
      mutate(x0_1 = if_else(run==run_name & era==eras[iiera], x01, x0_1),
             x0_2 = if_else(run==run_name & era==eras[iiera], x02, x0_2),
             xp_1 = if_else(run==run_name & era==eras[iiera], xp1, xp_1),
             xp_2 = if_else(run==run_name & era==eras[iiera], xp2, xp_2))
    } # last of 2 to 5 eras
  
  # now finish by doing era 1 - use jyear 1 & 2
  iiera <- 1
  # run_name <- "bcc-csm1-1.1.rcp26"
    # record p's needed to compute k-nn feature vector distances
    # met_temp <- met_annual_df0 %>%
  met_temp <- met_annual_resid_df %>%
      filter(run == run_name) %>%
      filter(iera == iiera | iera == iiera+1) %>%
      filter(jyear <= 1) %>%
      arrange(iera, jyear)
  
    # for each run, era=1:
    #   x01 is jyear=1 and x02 is jyear=2 of next era (era=2)
    #   xp1 and xp2 are jyear 1 and 2 of era 1
    # xp1 <- met_temp$t_resid[1]
    # xp2 <- met_temp$t_resid[2]
    # x01 <- met_temp$t_resid[3]
    # x02 <- met_temp$t_resid[4]
    xp1 <- met_temp$t_resid[1]
    xp2 <- met_temp$p_resid[1]
    x01 <- met_temp$t_resid[2]
    x02 <- met_temp$p_resid[2]

    met_run_list_by_era_df <- met_run_list_by_era_df %>%
      mutate(x0_1 = if_else(run==run_name & era==eras[iiera], x01, x0_1),
             x0_2 = if_else(run==run_name & era==eras[iiera], x02, x0_2),
             xp_1 = if_else(run==run_name & era==eras[iiera], xp1, xp_1),
             xp_2 = if_else(run==run_name & era==eras[iiera], xp2, xp_2))
  } # last of the nrun runs

# To construct pools, start with an empty df-----------------------------------
met_pooled_runs_annual_df <- data.frame(pool=integer(), # pool = 1 to np
                                        irun=integer(), # irun = 1 to m
                                        iyear=integer(), # iyear = 1 to 30*m
                                        year=integer(),
                                        era=integer(),
                                        run=character(), 
                                        rcp=character(),
                                        pave_annual=numeric(),
                                        tave_annual=numeric(),
                                        x0_1=numeric(), 
                                        x0_2=numeric(),
                                        xp_1=numeric(),
                                        xp_2=numeric(),
                                        jwt=numeric(),
                                        distance=numeric())

#-------------------------------------------------------------------------------
# CONSTRUCT THE POOLS-----------------------------------------------------------
#-------------------------------------------------------------------------------
set.seed(2743)
for(iera in 1:5){
for(inp in 1:Np) { # for each pool - to Np
  #************************************
  # inp <- 1 # temporary for QAing
  # iera <- 1
  # randomly select first run of pool
  run1_df <- met_run_list_by_era_df %>%
    filter(era==eras[iera]) %>%
    # sample_n(1) %>%
    slice_sample(n=1, replace = TRUE) %>%
    dplyr::mutate(jwt = 999.0, distance = 0.0, pool = inp,
                  irun = as.integer(1)) %>%
    dplyr::select(pool, era, run, irun, x0_1, x0_2, xp_1, xp_2, 
                  tltsd_mean, pltsd_mean, jwt, distance)
  
  # create a 30-year time series consisting of that first run----------------
  met_pooled_runs_annual_df0 <- inner_join(met_annual_df0, run1_df,
                                           by = c("run", "era")) %>%
  # iyear denotes year in ts, iyear = 1 to 30*m
  dplyr::mutate(iyear = year - 1949 - (iera-1)*30)
  
  run_first_df <- run1_df # %>%
    # select(-irun)
  
  # add M-1 runs to pool; have to account for M=1
  seq_length <- if_else(M==1, 0, M-1)
  for(im in seq(2, M, length.out=seq_length)){

    x0_1_orig <- run_first_df$x0_1[1]
    x0_2_orig <- run_first_df$x0_2[1]
    
    # compute the Euclidean distances between run_first and all other runs
    # feature vector is x0 = t_resid/tltsd and x1 - p_resid/pltsd
    #  - then sort and grab the k nearest neighbor runs
    met_longruns_df0 <- met_run_list_by_era_df %>%
      dplyr::filter(era==eras[iera]) %>%
      # compute r = Euclidean distance
      dplyr::mutate(distance = sqrt(((xp_1-x0_1_orig)/tltsd_mean)^2 
                                    + ((xp_2-x0_2_orig)/pltsd_mean)^2)) %>%
      dplyr::arrange(distance) # sort by increasing magnitude of r
    # create df of the original run and its k nearest neighbors
    met_longruns_df <- head(met_longruns_df0, K+1) # 1st run & k nn's
    met_longruns_df <- tail(met_longruns_df, K) %>% # k nn's
      # 1/j is used in knn method to weight random selection of nn's
      dplyr::mutate(jwt = 1/row_number())
    
    run_next_df <- met_longruns_df %>%
      # sample_n(1, weight = jwt) %>%
      # slice_sample is used to select a run from met_longruns_df
      #   - it automatically normalizes weights to 1
      slice_sample(n=1, weight_by = jwt, replace=TRUE) %>%
      dplyr::mutate(pool = inp, irun = im) %>%
      dplyr::select(pool, irun, era, run, x0_1, x0_2, xp_1, xp_2, 
                    tltsd_mean, pltsd_mean, jwt, distance)
    
    met_pooled_run_next <- inner_join(met_annual_df0, run_next_df,
                                      by = c("run", "era")) %>%
      dplyr::mutate(iyear = year + 30*im - 1949 - iera*30) # %>%
    # dplyr::select(-year)
    met_pooled_runs_annual_df0 <- rbind(met_pooled_runs_annual_df0, 
                                        met_pooled_run_next)
    
    # designate run_next_df to be new run to match
    run_first_df <- run_next_df # %>%
    
  } # end loop over M-1 runs in pool

  met_pooled_runs_annual_df <- rbind(met_pooled_runs_annual_df,
                                     met_pooled_runs_annual_df0)  
  #******************
} # all run pools
} # all eras

met_pooled_runs_annual_df <- met_pooled_runs_annual_df %>%
  relocate(pool, irun, jwt, iyear)

# QA: take a look at how the initial set of runs were pooled-------------------
met_pooled_runs_summary_df0 <- met_pooled_runs_annual_df %>%
  group_by(pool, irun, jwt, distance, era, run, rcp, x0_1, x0_2, xp_1, xp_2) %>%
  summarise() %>%
  arrange(era, pool, irun) %>%
  ungroup()

# take a look at how the final set of runs were pooled
met_pooled_runs_summary_df <- met_pooled_runs_annual_df %>%
  group_by(era, pool, irun, run, rcp, jwt) %>%
  summarise() %>%
  ungroup()
