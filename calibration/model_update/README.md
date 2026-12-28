# Models updated in chunks against models fitted to all the data

Written before the confirmation run (2026-12-28): on the selection data sets the burn-in of the update (10, 25, 50, 100) makes no visible difference to the accuracy. 25 is the shortest with which no data set is clearly
worse at any number of chunks, so **25 is the candidate to confirm**, with 50 as the alternative if it fails and 50 passes. The rule is at the top of `study.R`.
