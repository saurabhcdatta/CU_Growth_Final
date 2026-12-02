## ---- which credit unions does the fill add in the latest quarter? -----------------
raw0 <- readRDS(file.path(DATA_DIR, "_cr_panel.rds"))          # the panel before any fixes
raw0 <- as.data.table(raw0)[, qidx := as.integer(year) * 4L + as.integer(quarter)]
QZ0  <- max(cr$qidx)
blank_now <- raw0[qidx == QZ0 & (is.na(county_code) | county_code == 0), cu_number]
cat("Credit unions with county_code 0/blank in", QZ0, ":", length(blank_now), "\n")   ## LOOK
cr[qidx == QZ0 & cu_number %in% blank_now,
   .(cu_number, state_code, fips, cu_type, rural, assets_m = round(assets_tot / 1e6, 1))][order(-rural)]   ## LOOK
## how long have they been blank? (a recent run of zeros = filing issue; years of zeros = real data gap)
raw0[cu_number %in% blank_now, .(first_blank = min(qidx[county_code %in% 0 | is.na(county_code)]),
                                 last_good   = max(qidx[!(county_code %in% 0) & !is.na(county_code)])), by = cu_number]   ## LOOK