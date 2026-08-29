#!/usr/bin/env Rscript
# ==============================================================================
# 16_oos_vintage_audit.R -- is the "real-time dictionary" (OOS) book actually
# out of sample? Audits how the vintage exposure files are pooled in
# 14_realtime_dict_oos.R / build_strategy_chart_min.R and re-runs the CRSP L/S
# alphas under the strict protocol (a call dated year y is scored ONLY by the
# vintage-y dictionary, i.e. text <= y-1) against the current pooling.
#   GEO_TAG=_min Rscript pipeline/R/16_oos_vintage_audit.R
# ==============================================================================
suppressMessages({ library(data.table); library(lubridate) })
have_nw <- requireNamespace("sandwich", quietly = TRUE)
root <- getwd(); EXP <- file.path(root, "out/exposure_min"); WARM <- 36L; NW <- 6L

ff <- fread(file.path(root, "data/inputs/ff5_factors_monthly.csv"))
ff[, Month := floor_date(as.Date(Date), "month")]
ff5 <- ff[, .(Month, MktRF, SMB, HML, RMW, CMA)]
ret <- as.data.table(readRDS(file.path(root, "out/analysis/crsp_returns_monthly.rds")))
ret[, permno := as.integer(permno)]
emap <- as.data.table(readRDS(file.path(root, "ra_project/GEO_RA_mapping_v8.2/output/ec_ccm_map_v8.rds")))
emap <- unique(emap[!is.na(permno), .(Id = eventId, permno = as.integer(permno))], by = "Id")

rtf <- sort(list.files(EXP, pattern = "^exposure_rt_\\d{4}\\.rds$", full.names = TRUE))
rt  <- rbindlist(lapply(rtf, function(f) {
  d <- as.data.table(readRDS(f)); d[, vintage := as.integer(sub(".*_(\\d{4})\\.rds$", "\\1", f))]; d
}), use.names = TRUE, fill = TRUE)

cat(sprintf("rt rows %d | vintages %d..%d\n", nrow(rt), min(rt$vintage), max(rt$vintage)))
cat(sprintf("  on-protocol (call year == vintage year): %d (%.2f%%)\n",
            sum(rt$year == rt$vintage), 100*mean(rt$year == rt$vintage)))
cat(sprintf("  LOOK-AHEAD  (call year <  vintage year): %d (%.2f%%), of which dated pre-2013: %d\n",
            sum(rt$year < rt$vintage), 100*mean(rt$year < rt$vintage), sum(rt$year < rt$vintage & rt$year < 2013)))
cat(sprintf("  call ids appearing under >1 vintage: %d\n",
            uniqueN(rt[, .N, by = Id][N > 1]$Id)))

panel <- function(d) {
  fq <- merge(d[, .(Id, year, quarter, GeoRisk, GeoSentiment)], emap, by = "Id")
  fq <- fq[!is.na(permno), .(GeoRisk = mean(GeoRisk, na.rm = TRUE),
                             GeoSentiment = mean(GeoSentiment, na.rm = TRUE)),
           by = .(permno, year, quarter)]
  fq[, form_q := as.Date(ISOdate(year, (quarter - 1L) * 3L + 1L, 1L))]
  hm <- fq[rep(seq_len(.N), each = 3L)]; hm[, k := rep(0:2, times = nrow(fq))]
  hm[, Month := form_q %m+% months(3L + k)]; hm[, k := NULL]
  p <- merge(hm, ret[, .(permno, Month, RetM)], by = c("permno", "Month"))
  p <- p[is.finite(RetM)]
  p[, RetM_w := pmin(pmax(RetM, quantile(RetM, .005, na.rm = TRUE)),
                     quantile(RetM, .995, na.rm = TRUE)), by = Month]
  p
}
ls_series <- function(p, meas) {
  d <- p[is.finite(get(meas))]
  d[, b := as.integer(ceiling(frank(get(meas), ties.method = "first") / .N * 5)), by = Month]
  ew <- d[, .(r = mean(RetM_w, na.rm = TRUE), N = .N), by = .(Month, b)]
  w <- dcast(ew[b %in% c(1L, 5L)], Month ~ b, value.var = c("r", "N"))
  setnames(w, c("r_1","r_5","N_1","N_5"), c("rQ1","rQ5","nQ1","nQ5"))
  w <- w[is.finite(rQ1) & is.finite(rQ5)]; w[, LS := rQ5 - rQ1]; setorder(w, Month); w
}
alpha_inoos <- function(w) {
  dd <- merge(w[, .(Month, LS)], ff5, by = "Month")
  dd <- dd[is.finite(LS) & is.finite(MktRF)][order(Month)]
  if (nrow(dd) < WARM + 12L) return(list(a=NA,t=NA,n=nrow(dd),oa=NA,ot=NA,on=0))
  m <- lm(LS ~ MktRF+SMB+HML+RMW+CMA, dd)
  se <- if (have_nw) sqrt(sandwich::NeweyWest(m, lag=NW, prewhite=FALSE, adjust=TRUE)[1,1]) else sqrt(diag(vcov(m)))[1]
  n <- nrow(dd); oos <- rep(NA_real_, n)
  for (i in seq_len(n)) if (i > WARM) { fit <- lm(LS ~ MktRF+SMB+HML+RMW+CMA, dd[1:(i-1)])
    oos[i] <- dd$LS[i] - sum(coef(fit)[-1] * as.numeric(dd[i, .(MktRF,SMB,HML,RMW,CMA)])) }
  ov <- oos[is.finite(oos)]; om <- lm(ov ~ 1)
  ose <- if (have_nw) sqrt(sandwich::NeweyWest(om, lag=NW, prewhite=FALSE, adjust=TRUE)[1,1]) else summary(om)$coef[1,2]
  list(a=100*unname(coef(m)[1]), t=unname(coef(m)[1]/se), n=n,
       oa=100*mean(ov), ot=mean(ov)/ose, on=length(ov))
}
report <- function(lab, p) {
  for (m in c("GeoRisk", "GeoSentiment")) {
    w <- ls_series(p, m); r <- alpha_inoos(w)
    cat(sprintf("%-34s %-13s alpha %6.2f%%/m (t=%5.2f, n=%3d) | walk-fwd %6.2f%% (t=%5.2f, n=%3d) | vol %5.1f%% | medN %4.0f | %s..%s\n",
        lab, m, r$a, r$t, r$n, r$oa, r$ot, r$on,
        100*sqrt(12)*sd(w$LS), median(c(w$nQ1, w$nQ5)),
        format(min(w$Month), "%Y-%m"), format(max(w$Month), "%Y-%m")))
  }
}
cat("\n-- as currently reported (all vintage files pooled, mean across vintages) --\n")
report("POOLED (current)", panel(rt))
cat("\n-- strict protocol: call year y scored by the vintage-y dictionary only --\n")
report("STRICT (year == vintage)", panel(rt[year == vintage]))
cat("\n-- pooled book, but months from 2013 on only (drop the thin pre-2013 tail) --\n")
p_pool <- panel(rt); report("POOLED, 2013+", p_pool[year(Month) >= 2013L])

# -- like-for-like benchmark: the FIXED (full-sample) dictionary book, same code path
cat("\n-- fixed headline dictionary (in-sample book), full window and the strict OOS window --\n")
fqx <- as.data.table(readRDS(file.path(EXP, "exposure_firmquarter_crsp.rds")))
fqx <- fqx[, .(permno = as.integer(permno), year, quarter, GeoRisk, GeoSentiment)]
fqx[, form_q := as.Date(ISOdate(year, (quarter - 1L) * 3L + 1L, 1L))]
hmx <- fqx[rep(seq_len(.N), each = 3L)]; hmx[, k := rep(0:2, times = nrow(fqx))]
hmx[, Month := form_q %m+% months(3L + k)]; hmx[, k := NULL]
px <- merge(hmx, ret[, .(permno, Month, RetM)], by = c("permno", "Month"))[is.finite(RetM)]
px[, RetM_w := pmin(pmax(RetM, quantile(RetM, .005, na.rm = TRUE)),
                    quantile(RetM, .995, na.rm = TRUE)), by = Month]
report("FIXED dict, full window", px)
report("FIXED dict, 2013+", px[year(Month) >= 2013L])
