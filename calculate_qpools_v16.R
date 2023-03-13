#******************************************************************************
# Again reusing code so to generate and save for each RCP
# Should convert this to a function
# The main input is met_pooled_runs_annual_df and rcps
# The output we want to grab and rename is dq_pools_ltstats30m_df0


set.seed(406) # used for 2020 ws study
# set.seed(77)\# met_pooled_runs_annual_df and rcps are specified 
#    right before call to calculate_qpools_v13.R
nerr <- length(met_pooled_runs_annual_df$run)
err <-  rnorm(nerr, 0, sey_regression)
err <- as.data.frame(err)
colnames(err) <- c("err_term")
dq_met_pooled_annual_df00 <- bind_cols(met_pooled_runs_annual_df, err)

# Compute dqfrac predictions for each pool
#   (for each era, for each iyear)
dq_met_pooled_annual_df0 <- dq_met_pooled_annual_df00 %>%
  select(-x0_1, -x0_2, -xp_1, -xp_2, -jwt) %>%
  arrange(era, pool, iyear) %>%
  mutate(dpfrac = round((pdtr-pbar)/pbar, 3),
         dt = round((tdtr - tbar), 3),
         # dqfrac = if_else(iyear == 1, 1.00, -9.99), this was a BUG!
         dqfrac = if_else(iyear == 1, 0.00, -9.99),
         dqfrac_lag = lag(dqfrac, 1)) %>%
  relocate(era, pool, irun, iyear, dqfrac, dqfrac_lag, dpfrac, dt)

eras <- c(1965, 1995, 2025, 2055, 2085)
for (iiyear in 2:nts) { # length of pooled run time series is 30*m = nts
  dq_met_pooled_annual_df0 <- dq_met_pooled_annual_df0 %>%
    mutate(dqfrac = if_else(iyear == iiyear,
                            b_dp*dpfrac + b_dp2*dpfrac^2 + 
                              b_dt*dt + b_dqlag*dqfrac_lag + err_term,
                            dqfrac),
           dqfrac_lag = lag(dqfrac, 1))
}

# Add q (mm), computed from dqfrac = (q-qbar)/qbar
# q_met_pooled_annual_df has the 30*M year ts's for q, p, t, in mm, mm, deg C
# It also has dqfrac = (q - qbar)/qbar, dp and dt
q_met_pooled_annual_df <-dq_met_pooled_annual_df0 %>%
  mutate(qave_annual = dqfrac*qbar + qbar) %>%
  select(era, pool, irun, iyear, run, rcp,
         qave_annual, pdtr, tdtr,
         dqfrac, dpfrac, dt)

# Compute long-term quantiles for each filtered pool---------------------------
qpt_pool_ltstats30m_df00 <- q_met_pooled_annual_df %>%
  group_by(era, pool) %>%
  summarise(pdtmean = mean(pdtr),
            pdtsd = sd(pdtr),
            tdtmean = mean(tdtr),
            tdtsd = sd(tdtr),
            dqltmean = mean(dqfrac),
            dqltsd = sd(dqfrac),
            dqltmin = min(dqfrac),
            dqlt005 = quantile(dqfrac, probs = 0.005, na.rm = TRUE, type = 6),
            dqlt01 = quantile(dqfrac, probs = 0.01, na.rm = TRUE, type = 6),
            dqlt05 = quantile(dqfrac, probs = 0.05, na.rm = TRUE, type = 6),
            dqlt10 = quantile(dqfrac, probs = 0.10, na.rm = TRUE, type = 6),
            dqlt25 = quantile(dqfrac, probs = 0.25, na.rm = TRUE, type = 6),
            dqlt50 = quantile(dqfrac, probs = 0.50, na.rm = TRUE, type = 6),
            dqlt75 = quantile(dqfrac, probs = 0.75, na.rm = TRUE, type = 6),
            dqlt90 = quantile(dqfrac, probs = 0.90, na.rm = TRUE, type = 6),
            dqlt95 = quantile(dqfrac, probs = 0.95, na.rm = TRUE, type = 6),
            dqlt99 = quantile(dqfrac, probs = 0.99, na.rm = TRUE, type = 6),
            dqlt995 = quantile(dqfrac, probs = 0.995, na.rm = TRUE, type = 6),
            dqltmax = max(dqfrac)) %>%
  ungroup()

# Add 1965 baseline to df------------------------------------------------------
dq_pools_ltstats30m_base_df <- qpt_pool_ltstats30m_df00 %>%
  filter(era == 1965) %>%
  select(-pdtsd, -pdtmean, -tdtsd, -tdtmean,
         -dqltmean, -dqltsd, -dqltmin, -dqltmax) %>%
  rename_with(~gsub("dqlt", "base_dqlt", .x))

dq_pools_ltstats30m_df0 <- full_join(qpt_pool_ltstats30m_df00,
                                     dq_pools_ltstats30m_base_df,
                                     by = "pool") %>%
  mutate(era = era.x) %>%
  select(-era.x, -era.y, -dqltmin, -dqltmax) %>%
  relocate(era)

# Prepare for plots------------------------------------------------------------ 
rcps_temp <- rcps
if(length(rcps) > 1) {rcps_temp <- "rcpall"}
dq_pools_ltstats30m_long_df <- dq_pools_ltstats30m_df0 %>%
  select(era, dqlt01, dqlt05,  dqlt25, dqlt50, dqlt75, dqlt95, dqlt99) %>%
  tidyr::gather(key = "stat", value = "val", -era) %>%
  mutate(type = "30M-yr", rcp = rcps_temp) %>%
  select(era, rcp, type, stat, val)

#******************************************************************************
