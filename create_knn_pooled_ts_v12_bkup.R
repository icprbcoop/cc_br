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
K <- 8 # K for the K-NN method ~ sqrt(n)
M <- 5 # number of runs in a pool; used m=10 for EWRI pres
nts <- 30*M # length of each pooled run time series is 30*M
Np <- 2 # number of pooled run time series; used Np = 500 for EWRI present.
eras <- c(1965, 1995, 2025, 2055, 2085)
rcps <- c("rcp26", "rcp45", "rcp60", "rcp85")

# Need list of all runs--------------------------------------------------------
met_run_list_by_era_df <- met.run.ltstats.df0 %>%
  dplyr::filter(rcp!="obs_br" & rcp !="obs_nclim" & rcp != "obs_prism") %>%
  dplyr::mutate(across(starts_with("plt"), round)) %>%
  dplyr::mutate(across(starts_with("tlt"), ~ round(.x, 2))) %>%
  # dplyr::mutate(across(starts_with("tlt"), round, 2)) %>% - also works
  dplyr::select(run, rcp, era, pltmean, pltsd, pltmin, pltmax, 
                tltmean, tltsd, tltmin, tltmax) %>%
  dplyr::mutate(x0_1 = -999, x0_2 = -999, xp_1 = -999, xp_2 = -999)

met_run_list_df <- met_run_list_by_era_df %>%
  filter(era == 1965) %>%
  select(run, rcp)

# Count the number of filtered runs - in July 2022 this is 231
nrun <- length(met_run_list_df$run)

# Info for k-nn distances------------------------------------------------------
# Write the precip values needed for k-nn distances into met_run_list_by_era_df
for(irun in 1:nrun){ # use irun in 1:nrun
  # First, grab a run
  run_name <- met_run_list_df[[irun,1]]
  
  # do eras 2, 3, 4, and 5 - they use jyear 29 & 30
  for(iiera in 2:5){
    # record p's needed to compute k-nn feature vector distances
    met_temp <- met.annual.df0 %>%
      filter(run == run_name) %>%
      filter(iera == iiera | iera == iiera-1) %>%
      filter(jyear >= 29) %>%
      arrange(iera, jyear)
    # for each run, each era, x01 and x02 are last two precip values, jyear=29 and jyear=30
    #   and xp1 and xp2 are last two precip values of previous era
    xp1 <- met_temp$pave_annual[1]
    xp2 <- met_temp$pave_annual[2]
    x01 <- met_temp$pave_annual[3]
    x02 <- met_temp$pave_annual[4]
    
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
    met_temp <- met.annual.df0 %>%
      filter(run == run_name) %>%
      filter(iera == iiera | iera == iiera+1) %>%
      filter(jyear <= 2) %>%
      arrange(iera, jyear)
    # for each run, each era, x01 and x02 are last two precip values: x01 is jyear=29 and x02 is jyear=30
    #   and xp1 and xp2 are last two precip values of previous era
    xp1 <- met_temp$pave_annual[1]
    xp2 <- met_temp$pave_annual[2]
    x01 <- met_temp$pave_annual[3]
    x02 <- met_temp$pave_annual[4]
    
    met_run_list_by_era_df <- met_run_list_by_era_df %>%
      mutate(x0_1 = if_else(run==run_name & era==eras[iiera], x01, x0_1),
             x0_2 = if_else(run==run_name & era==eras[iiera], x02, x0_2),
             xp_1 = if_else(run==run_name & era==eras[iiera], xp1, xp_1),
             xp_2 = if_else(run==run_name & era==eras[iiera], xp2, xp_2))
  
  } # last of the 231 runs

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

# Assemble the pools-----------------------------------------------------------

for(iera in 1:5){
for(inp in 1:Np) { # for each pool
  # inp <- 1 # temporary for QAing
  # randomly select first run of pool
  run1_df <- met_run_list_by_era_df %>%
    filter(era==eras[iera]) %>%
    sample_n(1) %>%
    dplyr::mutate(jwt = 999.0, distance = 0.0, pool = inp) %>%
    dplyr::select(pool, era, run, x0_1, x0_2, xp_1, xp_2, jwt, distance)
  x0_1_orig <- run1_df$x0_1[1]
  x0_2_orig <- run1_df$x0_2[1]
  
  # compute the Euclidean distances between run1 and all other runs
  #  - then sort and grab the k nearest neighbor runs
  met_longruns_df0 <- met_run_list_by_era_df %>%
    dplyr::filter(era==eras[iera]) %>%
    # compute r = Euclidean distance
    dplyr::mutate(distance = sqrt((xp_1-x0_1_orig)^2 + (xp_2-x0_2_orig)^2)) %>%
    dplyr::arrange(distance) # sort by increasing magnitude of r
  # create df of the original run and its k nearest neighbors
  met_longruns_df <- head(met_longruns_df0, K+1) # 1st run & k nn's
  met_longruns_df <- tail(met_longruns_df, K) %>% # k nn's
    # 1/j is used in knn method to weight random selection of nn's
    dplyr::mutate(jwt = 1/row_number())
  
  # create a 30-year time series consisting of that first run----------------
  met_pooled_runs_annual_df0 <- inner_join(met.annual.df0, run1_df, 
                                           by = c("run", "era")) %>%
    # iyear denotes year in ts, iyear = 1 to 30*m
    dplyr::mutate(iyear = year - 1949 - (iera-1)*30,
                  irun = as.integer(1)) # %>%
  # dplyr::select(-year)
  
  # sample from the K nn's and add runs to met_pooled_runs_df0---------------    
  for(im in 2:M) {
    # im <- 2 # temporary for QAing
    run_next_df <- met_longruns_df %>%
      # sample_n(1, weight = jwt) %>%
      # slice_sample automatically normalizes weights to 1
      slice_sample(n=1, weight_by = jwt, replace=TRUE) %>%
      dplyr::mutate(pool = inp, irun = im) %>%
      dplyr::select(pool, irun, era, run, x0_1, x0_2, xp_1, xp_2, jwt, distance)
    
    met_pooled_run_next <- inner_join(met.annual.df0, run_next_df,
                                      by = c("run", "era")) %>%
      dplyr::mutate(iyear = year + 30*im - 1949 - iera*30) # %>%
    # dplyr::select(-year)
    met_pooled_runs_annual_df0 <- rbind(met_pooled_runs_annual_df0, 
                                        met_pooled_run_next)
  } # all m runs in a pool
  met_pooled_runs_annual_df <- rbind(met_pooled_runs_annual_df, 
                                     met_pooled_runs_annual_df0)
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

# STOPPED HERE ********************************************************************

# # if the era the k-nn is based on is 2085, add the others as follows:
# other_eras <- c(1, 2, 3, 4)
# for(iera in other_eras) { # for the other 4 eras
#   # iera <- 1 # for QAing
#   for(inp in 1:Np) { # np for each pooled run time series
#     # inp <- 1 # for QAing
#     for(im in 1:M) { # for each run in a pool
#       # im <- 1  # for QAing
#       pool_run.df <- met_pooled_runs_summary_df0 %>%
#         filter(pool == inp & irun == im)
#       run_name <- pool_run.df$run[1]
#       run_jwt <- pool_run.df$jwt[1]
#       run_distance <- pool_run.df$distance[1]
#       
#       # get the 30 years of run = run_name for the selected era
#       met_pooled_run_next00 <- met.annual.df0 %>%
#         filter(run == run_name & 
#                  era == eras[iera]) %>% 
#         mutate(pool = inp, irun = im, 
#                jwt = run_jwt, 
#                iyear = year + 30*im - 1949 - iera*30, # QA'd Nov-2021
#                p_norm = -999.9, t_norm = -999.9, distance = -999.9) %>%
#         select(pool, irun, jwt, year, iyear, year, 
#                era, run, rcp,
#                pave_annual, tave_annual, p_norm, t_norm, distance)
#       # add to df
#       met_pooled_runs_annual_df <- rbind(met_pooled_runs_annual_df, 
#                                          met_pooled_run_next00)
#       met_pooled_runs_annual_df <- met_pooled_runs_annual_df
#       
#     } # for all runs in the pool
#   } # all pooled run time series
# } # all other eras

# take a look at how the final set of runs were pooled
met_pooled_runs_summary_df <- met_pooled_runs_annual_df %>%
  group_by(era, pool, irun, run, rcp, jwt) %>%
  summarise() %>%
  ungroup()