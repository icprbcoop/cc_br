
# Create q_ccall_mm for report table
q_ccall_mm <- q_ccall %>%
  mutate(q005_mm = round(dqrlt005*qbar, 0),
         q01_mm = round(dqrlt01*qbar, 0),
         q10_mm = round(dqrlt10*qbar, 0),
         q50_mm = round(dqrlt50*qbar, 0),
         q90_mm = round(dqrlt90*qbar, 0),
         q99_mm = round(dqrlt99*qbar, 0),
         q995_mm = round(dqrlt995*qbar, 0)
  ) %>%
  select(era, q005_mm, q01_mm, q10_mm, q50_mm, q90_mm, q99_mm, q995_mm)