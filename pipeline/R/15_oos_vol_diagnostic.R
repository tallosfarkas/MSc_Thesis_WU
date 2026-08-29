#!/usr/bin/env Rscript
# ==============================================================================
# 15_oos_vol_diagnostic.R -- why is the re-learned-dictionary (OOS) L/S so much
# more volatile than the in-sample one (Table 4.9)? Answers Randl's p.50 question.
# Decomposes the vol gap into (a) sample period and (b) portfolio breadth (N per
# quintile), by rebuilding both books exactly as docs/thesis/R/build_strategy_chart_min.R.
#   Rscript pipeline/R/15_oos_vol_diagnostic.R
# ==============================================================================
suppressMessages({ library(data.table); library(lubridate); library(jsonlite) })
root <- getwd()
TAG  <- Sys.getenv("GEO_TAG")   # "" | "_min" (v2) | "_v11"; tags the output JSON
SPLIT <- 2013L                  # first year with full real-time coverage (exposure_rt_2013.rds onward)
EXP <- file.path(root, "out/exposure_min")

ret <- as.data.table(readRDS(file.path(root, "out/analysis/crsp_returns_monthly.rds")))
ret[, permno := as.integer(permno)]

expand_q <- function(fq) {
  fq[, form_q := as.Date(ISOdate(year, (quarter - 1L) * 3L + 1L, 1L))]
  hm <- fq[rep(seq_len(.N), each = 3L)]; hm[, k := rep(0:2, times = nrow(fq))]
  hm[, Month := form_q %m+% months(3L + k)]; hm[, k := NULL]
  p <- merge(hm, ret[, .(permno, Month, RetM, MCap_MEnd)], by = c("permno", "Month"))
  p <- p[is.finite(RetM)]
  p[, RetM_w := pmin(pmax(RetM, quantile(RetM, .005, na.rm = TRUE)),
                     quantile(RetM, .995, na.rm = TRUE)), by = Month]
  p
}

# in-sample (fixed headline dictionary)
fq <- as.data.table(readRDS(file.path(EXP, "exposure_firmquarter_crsp.rds")))
fq[, permno := as.integer(permno)]
p_fix <- expand_q(fq[, .(permno, year, quarter, GeoRisk, GeoSentiment)])

# out-of-sample (each year scored with the vintage dictionary learned on text <= year-1)
rtf  <- sort(list.files(EXP, pattern = "^exposure_rt_\\d{4}\\.rds$", full.names = TRUE))
rt   <- rbindlist(lapply(rtf, readRDS), use.names = TRUE, fill = TRUE)
emap <- as.data.table(readRDS(file.path(root, "ra_project/GEO_RA_mapping_v8.2/output/ec_ccm_map_v8.rds")))
emap <- unique(emap[!is.na(permno), .(Id = eventId, permno = as.integer(permno))], by = "Id")
fqr  <- merge(rt[, .(Id, year, quarter, GeoRisk, GeoSentiment)], emap, by = "Id")
fqr  <- fqr[!is.na(permno), .(GeoRisk = mean(GeoRisk, na.rm = TRUE),
                              GeoSentiment = mean(GeoSentiment, na.rm = TRUE)),
            by = .(permno, year, quarter)]
p_rt <- expand_q(fqr)

ls_series <- function(pp, meas) {
  d <- pp[is.finite(get(meas)) & is.finite(MCap_MEnd) & MCap_MEnd > 0]
  d[, b := as.integer(ceiling(frank(get(meas), ties.method = "first") / .N * 5)), by = Month]
  ew <- d[, .(r = mean(RetM_w, na.rm = TRUE), N = .N), by = .(Month, b)]
  w  <- dcast(ew[b %in% c(1L, 5L)], Month ~ b, value.var = c("r", "N"))
  setnames(w, c("r_1","r_5","N_1","N_5"), c("rQ1","rQ5","nQ1","nQ5"))
  w <- w[is.finite(rQ1) & is.finite(rQ5)]; w[, LS := rQ5 - rQ1]; setorder(w, Month); w
}
avol <- function(x) 100 * sqrt(12) * sd(x)
aret <- function(x) 100 * 12 * mean(x)

out <- list(note = "breadth of the re-learned-dictionary (OOS) long-short book vs the in-sample one; explains the volatility gap in Table 4.9",
            split_year = SPLIT)
for (m in c("GeoRisk", "GeoSentiment")) {
  A <- ls_series(p_fix, m); B <- ls_series(p_rt, m)
  Be <- B[year(Month) <  SPLIT]; Bl <- B[year(Month) >= SPLIT]
  Ae <- A[year(Month) <  SPLIT]; Al <- A[year(Month) >= SPLIT]
  out[[m]] <- list(
    n_fixed      = round(median(c(A$nQ1,  A$nQ5))),
    n_oos_early  = round(median(c(Be$nQ1, Be$nQ5))),
    n_oos_late   = round(median(c(Bl$nQ1, Bl$nQ5))),
    vol_fixed    = round(avol(A$LS), 1),
    vol_oos      = round(avol(B$LS), 1),
    vol_oos_early= round(avol(Be$LS), 1),
    vol_oos_late = round(avol(Bl$LS), 1),
    vol_fixed_late = round(avol(Al$LS), 1),
    months       = nrow(B), months_early = nrow(Be))
  cat(sprintf("\n===== %s =====\n", m))
  cat(sprintf("in-sample : %3d months %s..%s | ret %5.1f vol %5.1f | median N/quintile %5.0f\n",
      nrow(A), min(A$Month), max(A$Month), aret(A$LS), avol(A$LS), median(c(A$nQ1, A$nQ5))))
  cat(sprintf("OOS (rt)  : %3d months %s..%s | ret %5.1f vol %5.1f | median N/quintile %5.0f\n",
      nrow(B), min(B$Month), max(B$Month), aret(B$LS), avol(B$LS), median(c(B$nQ1, B$nQ5))))
  cat(sprintf("  pre-%d  : %3d months | vol %5.1f | median N/quintile %5.0f (in-sample vol %5.1f, N %5.0f)\n",
      SPLIT, nrow(Be), avol(Be$LS), median(c(Be$nQ1, Be$nQ5)), avol(Ae$LS), median(c(Ae$nQ1, Ae$nQ5))))
  cat(sprintf("  %d+    : %3d months | vol %5.1f | median N/quintile %5.0f (in-sample vol %5.1f, N %5.0f)\n",
      SPLIT, nrow(Bl), avol(Bl$LS), median(c(Bl$nQ1, Bl$nQ5)), avol(Al$LS), median(c(Al$nQ1, Al$nQ5))))
  B[, yr := year(Month)]
  print(B[, .(months = .N, medN = round(median(c(nQ1, nQ5))), vol = round(avol(LS), 1)), by = yr])
}
outf <- file.path(root, "out/analysis", sprintf("q3_oos_breadth%s.json", TAG))
write_json(out, outf, auto_unbox = TRUE, digits = 4)
cat(sprintf("\nwrote %s\n", outf))
