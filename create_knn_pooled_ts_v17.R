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
# M <- 2 # number of runs in a pool; used m=10 for EWRI pres
# nts <- 30*M # length of each pooled run time series is 30*M
# Np <- 1 # number of pooled run time series; used Np = 500 for EWRI present.
# eras <- c(1965, 1995, 2025, 2055, 2085)
# # rcps <- c("rcp26", "rcp45", "rcp60", "rcp85")
# rcps <- c("rcp45")

#------------------------------------------------------------------------------
# PRELIMINARIES----------------------------------------------------------------
#------------------------------------------------------------------------------
# Need list of all runs used for pool
# Also grab p & t std's for future use
met_run_list_by_era_df <- met_run_ltstats_df %>%
  dplyr::filter(rcp %in% rcps) %>%
  dplyr::select(run, rcp, era, 
                # pltmean, tltmean, # for adding to feature vector
                pdtmean, pdtsd, pdtsd_mean,
                tdtmean, tdtsd, tdtsd_mean) %>%
  dplyr::mutate(x0_1 = -999, x0_2 = -999, x0_3 = -999, x0_4 = -999,
                xp_1 = -999, xp_2 = -999, xp_3 = -999, xp_4 = -999) 

met_run_list_df <- met_run_list_by_era_df %>%
  filter(era == 1965) %>%
  select(run)
# Count the number of filtered runs in RCP being considered
nrun <- length(met_run_list_df$run)
    
# Info for k-nn distances------------------------------------------------------
# Write the temperature values needed for k-nn distances into met_run_list_by_era_df
for(irun in 1:nrun){ # use irun in 1:nrun
  # First, grab a run
  run_name <- met_run_list_df[[irun,1]]
  
  # do eras 2, 3, 4, and 5 - they use jyear 29 & 30
  for(iiera in 2:5){ # should by 2:5
    # record t's needed to compute k-nn feature vector distances
    met_temp <- met_annual_df %>%
      filter(run == run_name) %>%
      filter(iera == iiera) %>%
      filter(jyear >= 29) %>%
      # filter(jyear >= 30) %>%
      arrange(iera, jyear)
    
    # for each run, each era, 
    xp1 <- met_temp$tdtr_priorera30[1]
    xp2 <- met_temp$tdtr_priorera29[1]
    xp3 <- met_temp$pdtr_priorera30[1]
    xp4 <- met_temp$pdtr_priorera29[1]
    x01 <- met_temp$tdtr[2]
    x02 <- met_temp$tdtr[1]
    x03 <- met_temp$pdtr[2]
    x04 <- met_temp$pdtr[1]
    
    met_run_list_by_era_df <- met_run_list_by_era_df %>%
      mutate(x0_1 = if_else(run==run_name & era==eras[iiera], x01, x0_1),
             x0_2 = if_else(run==run_name & era==eras[iiera], x02, x0_2),
             x0_3 = if_else(run==run_name & era==eras[iiera], x03, x0_3),
             x0_4 = if_else(run==run_name & era==eras[iiera], x04, x0_4),
             xp_1 = if_else(run==run_name & era==eras[iiera], xp1, xp_1),
             xp_2 = if_else(run==run_name & era==eras[iiera], xp2, xp_2),
             xp_3 = if_else(run==run_name & era==eras[iiera], xp3, xp_3),
             xp_4 = if_else(run==run_name & era==eras[iiera], xp4, xp_4))
    } # last of 2 to 5 eras
  
  # now finish by doing era 1 - use jyear 1 & 2
  iiera <- 1
  # run_name <- "bcc-csm1-1.1.rcp26"
    # record p's needed to compute k-nn feature vector distances
    # met_temp <- met_annual_df0 %>%
  met_temp <- met_annual_df %>%
      filter(run == run_name) %>%
    filter(iera == iiera) %>%
      # filter(jyear <= 1) %>%
      filter(jyear <= 2) %>%
      arrange(iera, jyear)

    # xp1 <- met_temp$tdtr_next1[1]
    # xp2 <- met_temp$tdtr_next1[1]
    # x01 <- met_temp$tdtr[1]
    # x02 <- met_temp$pdtr[1]
  
  # for each run, era=1:
  #   x01 and x02 are t detrended values for jyear=1,2 of next era (era=2)
  #   xp1 and xp2 are jyear 1 and 2 of era 1
    x01 <- met_temp$tdtr_nextera1[1] # what we want to predict: next era j=1
    x02 <- met_temp$tdtr_nextera2[1]
    x03 <- met_temp$pdtr_nextera1[1] # what we want to predict: next era j=1
    x04 <- met_temp$pdtr_nextera2[1]
    xp1 <- met_temp$tdtr[1] # best available to match: sample current era j=1
    xp2 <- met_temp$tdtr[2]
    xp3 <- met_temp$pdtr[1] # best available to match: sample current era j=1
    xp4 <- met_temp$pdtr[2]

    met_run_list_by_era_df <- met_run_list_by_era_df %>%
      mutate(x0_1 = if_else(run==run_name & era==eras[iiera], x01, x0_1),
             x0_2 = if_else(run==run_name & era==eras[iiera], x02, x0_2),
             x0_3 = if_else(run==run_name & era==eras[iiera], x03, x0_3),
             x0_4 = if_else(run==run_name & era==eras[iiera], x04, x0_4),
             xp_1 = if_else(run==run_name & era==eras[iiera], xp1, xp_1),
             xp_2 = if_else(run==run_name & era==eras[iiera], xp2, xp_2),
             xp_3 = if_else(run==run_name & era==eras[iiera], xp3, xp_3),
             xp_4 = if_else(run==run_name & era==eras[iiera], xp4, xp_4))
  } # last of the nrun runs

# To construct pools, start with an empty df-----------------------------------
met_pooled_runs_annual_df <- data.frame(pool=integer(), # pool = 1 to np
                                        irun=integer(), # irun = 1 to m
                                        iyear=integer(), # iyear = 1 to 30*m
                                        year=integer(),
                                        era=integer(),
                                        run=character(), 
                                        rcp=character(),
                                        pannual=numeric(),
                                        tannual=numeric(),
                                        pdtr=numeric(),
                                        tdtr=numeric(),
                                        pdtrsd_mean=numeric(),
                                        tdtrsd_mean=numeric(),
                                        tdtr_priorera29=numeric(),
                                        tdtr_priorera30=numeric(),
                                        pdtr_priorera29=numeric(),
                                        pdtr_priorera30=numeric(),
                                        tdtr_nextera1=numeric(),
                                        tdtr_nextera2=numeric(),
                                        pdtr_nextera1=numeric(),
                                        pdtr_nextera2=numeric(),
                                        x0_1=numeric(), 
                                        x0_2=numeric(),
                                        x0_3=numeric(),
                                        x0_4=numeric(),
                                        xp_1=numeric(),
                                        xp_2=numeric(),
                                        xp_3=numeric(),
                                        xp_4=numeric(),
                                        jwt=numeric(),
                                        distance=numeric())

#-------------------------------------------------------------------------------
# CONSTRUCT THE POOLS-----------------------------------------------------------
#-------------------------------------------------------------------------------
set.seed(2743)
for(iera in 1:5){ # 1 to 5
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
    dplyr::select(pool, era, run, irun, x0_1, x0_2, x0_3, x0_4,
                  xp_1, xp_2, xp_3, xp_4,
                  tdtsd_mean, pdtsd_mean, jwt, distance)
  
  # create a 30-year time series consisting of that first run----------------
  met_pooled_runs_annual_df0 <- inner_join(met_annual_df, run1_df,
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
    x0_3_orig <- run_first_df$x0_3[1]
    x0_4_orig <- run_first_df$x0_4[1]
    
    # compute the Euclidean distances between run_first and all other runs
    # feature vector is x0 = tdt/tdtsd and x1 - pdt/pdtsd
    #  - then sort and grab the k nearest neighbor runs
    met_longruns_df0 <- met_run_list_by_era_df %>%
      dplyr::filter(era==eras[iera]) %>%
      # compute r = Euclidean distance
      dplyr::mutate(distance = sqrt(
                                    ((xp_1-x0_1_orig)/tdtsd_mean)^2 
                                    # + ((xp_2-x0_2_orig)/tdtsd_mean)^2
                                    + ((xp_3-x0_3_orig)/pdtsd_mean)^2
                                    # + ((xp_4-x0_4_orig)/pdtsd_mean)^2
                                    )
                    ) %>%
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
      dplyr::select(pool, irun, era, run, x0_1, x0_2, x0_3, x0_4,
                    xp_1, xp_2, xp_3, xp_4,
                    tdtsd_mean, pdtsd_mean, jwt, distance)
    
    met_pooled_run_next <- inner_join(met_annual_df, run_next_df,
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
  group_by(pool, irun, jwt, distance, era, run, rcp, x0_1, x0_2, x0_3, x0_4,
           xp_1, xp_2, xp_3, xp_4) %>%
  summarise() %>%
  arrange(era, pool, irun) %>%
  ungroup()

# take a look at how the final set of runs were pooled
met_pooled_runs_summary_df <- met_pooled_runs_annual_df %>%
  group_by(era, pool, irun, run, rcp, jwt) %>%
  summarise() %>%
  ungroup()
