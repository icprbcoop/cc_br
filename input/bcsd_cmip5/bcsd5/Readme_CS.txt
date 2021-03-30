CS, Aug 8, 2019: I edited the tas_SpatialStat_mean.csv file, deleting the "--" characters that appeared in the last row of columns FH, FK, and FO. These characters were not being read as "NA", but were forcing the entire dataset to be read in character format.
I saved the original file as tas_SpatialStat_mean_orig.csv.

CS: The file, COLS_SpatialStat.txt, is supposed to list the run names, but I discovered there was a mismatch between the number of columns in the precip and temp data files and the number of names in COLS_SpatialStat.txt. 
I inquired at BR, and was told on Aug 6 by Tom Pruitt that I'd found a bug. He said that Precip and Tave had more runs than Tmin and Tmax. He said I could find a more complete list of runs in Projections.txt. 
So I have created  COLS_SpatialStat_pr_tas.txt for use with Precip and Tave.