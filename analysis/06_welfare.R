# Consumer welfare when the cue is visible, evaluated with demand estimated on cue-HIDDEN weekends.
#
# DEPENDS ON 05_structural.R. It reuses 05's data preparation and likelihood code (analysis/structural_lib.R,
# factored out of 05), its notation (eligible = listing the badge goes on, visible = badge shown that weekend,
# cue = eligible x visible) and its model families: WA mirrors the cluster model A, WB the characteristics model B,
# WC the product-fixed-effects model C. Unlike 05, every model here is estimated ONLY on weekends where the badge is
# hidden, so its utilities v_l are the cue-free preferences; the visible weekends are never used to estimate them.
# Run 05 first if you want the specifications side by side; this script does not read 05's outputs.
#
# Welfare per choice set (one weekend), in utility units and, where a price coefficient exists, in euros
# (utility / |price coefficient| * 100, price being in hundreds of euros; the price coefficient comes from all weekends
# with the cue controlled, and WC, which has no price term, borrows WB's). Evaluated on the visible weekends.
#   1. Revealed distortion (W1, "Syst"): mean over visible sets of  v(chosen) - sum_l P0_l v_l,  with P0 the cue-free
#      logit probabilities. Needs no cue coefficient: it is the shortfall in cue-free systematic utility of what
#      people actually picked relative to what they would pick without the cue (0 if the cue changes nothing).
#      Noise in the estimated v biases it downward, so "Syst" subtracts a placebo: the same statistic on hidden
#      weekends with v estimated out of fold (5 folds by subject). "SystRaw" and "SystPlacebo" are reported too.
#   2. Cue as pure distortion (W2, "Distort"): the badge shifts decisions by beta_cue but carries no utility. With
#      logit errors, expected experienced (cue-free) utility is LSE(v + beta*cue) - beta * sum_l P1_l cue_l, against
#      LSE(v) without the cue, so W2 = LSE(v + beta*cue) - beta * sum_l P1_l cue_l - LSE(v)  (<= 0 if beta >= 0).
#   3. Cue as true utility (W3, "Value"): the badge is a real quality signal that people value by beta_cue:
#      W3 = LSE(v + beta*cue) - LSE(v)  (>= 0). W3 - W2 = beta * sum_l P1_l cue_l.
# W2 and W3 bracket the welfare effect of the cue. beta_cue is estimated on the visible weekends with the hidden-weekend
# utilities as a fixed offset (a one-parameter logit), so nothing about the cue enters the preference estimates.
# Standard errors: cluster bootstrap over subjects, re-estimating everything in each replication.
suppressPackageStartupMessages(library(dplyr))
suppressPackageStartupMessages(library(readr))

VALUES <- new_values_file("06_welfare")
N_DRAWS <- 200                       # not used here; the shared library expects it
N_BOOT <- 200
set.seed(20261210)
LOGFILE <- file.path(OUTPUT_DIR, "log_06_welfare.txt")
cat("", file = LOGFILE)
say <- function(...) { m <- paste0(...); message(m); cat(m, "\n", file = LOGFILE, append = TRUE) }
say("06_welfare.R run at ", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "; R ", getRversion(), "; ", N_BOOT, " bootstrap replications")
source(file.path(CODE_DIR, "analysis", "structural_lib.R"), local = TRUE, encoding = "UTF-8")

d$orig <- d$subject                        # original subject id (bootstrap copies get new subject ids)

# --- Cue-free design matrices on all rows (columns identical in every replication) ------------------------
cc_free <- levels(d$cc)[!grepl("_1$", levels(d$cc))]
Xcc <- sapply(cc_free, function(l) as.integer(d$cc == l)); colnames(Xcc) <- paste0("cc", cc_free)
designs <- list(
  WA = cbind(Xcc, price = d$price, eligible = d$eligible),                      # city x cluster + price + eligible
  WB = cbind(price = d$price, apartment = d$apartment, stars = d$stars, review_score = d$review_score,
             lreviews = d$lreviews, location_score = d$location_score, distance = d$distance, free_cancel = d$free_cancel,
             na_stars = d$na_stars, na_review = d$na_review, na_location = d$na_location, na_distance = d$na_distance,
             eligible = d$eligible),                                                # characteristics
  WC = { P <- sort(unique(d$prod)); M <- sapply(P, function(l) as.integer(d$prod == l)); colnames(M) <- paste0("fe_", seq_along(P)); M })
ridge <- c(WA = 0.01, WB = 0.01, WC = 0.5)       # WC: product effects shrunk to the average listing (listings never chosen
                                                  # on hidden weekends would otherwise go to -infinity)
label <- c(WA = "WA clusters (city x cluster + price + eligible)", WB = "WB attributes (price, apartment, stars, reviews, location,
 distance, free cancellation, flags, eligible)", WC = "WC product fixed effects (ridge 0.5)")
tagname <- c(WA = "WelfAClus", WB = "WelfBAttr", WC = "WelfCProd")

# --- One pass: estimate cue-free utilities on hidden weekends, cue coefficient on visible ones, welfare ------
K_FOLD <- 5
lse <- function(v, s) log(rowsum(exp(v), s))
w1_by_set <- function(v, s, y) {                 # v(chosen) - expected v under the cue-free logit, one value per set
  si <- as.integer(factor(s, levels = unique(s))); L0 <- drop(lse(v, si)); P0 <- exp(v - L0[si])
  drop(rowsum(v * y, si)) - drop(rowsum(P0 * v, si))
}
stat_one <- function(dat, X, mod) {            # dat: rows of d (possibly resampled); X: matching design rows
  hid <- dat$visible == 0; vis <- !hid
  if (!any(hid) || !any(vis)) stop("no hidden or no visible weekends")
  fit <- function(rows, Xm = X) fit_logit(Xm[rows, , drop = FALSE], list(), dat$y[rows], dat$set[rows], dat$subject[rows], dat$subject[rows],
                                         rep(0, ncol(Xm)), mod, lambda = ridge[[mod]], quiet = TRUE)
  f <- fit(hid)
  v <- drop(X %*% f$est)
  sv <- dat$set[vis]; vv <- v[vis]; cue <- dat$cue[vis]; yv <- dat$y[vis]
  b <- fit_logit(cbind(cue = cue), list(), yv, sv, dat$subject[vis], dat$subject[vis], 0, "cue", offset = vv, quiet = TRUE)$est[["cue"]]
  si <- as.integer(factor(sv, levels = unique(sv)))
  L0 <- drop(lse(vv, si)); w <- vv + b * cue; L1 <- drop(lse(w, si)); P1 <- exp(w - L1[si])
  S1 <- drop(rowsum(P1 * cue, si))
  raw <- mean(w1_by_set(vv, sv, yv))
  # Placebo: the same statistic on HIDDEN weekends, utilities estimated without the held-out subjects. It is 0 for
  # an exact model, and below 0 when noise in the estimated utilities overstates how strongly choices respond to them.
  hid_rows <- which(hid); fold <- match(dat$orig[hid_rows], unique(dat$orig[hid_rows])) %% K_FOLD      # by ORIGINAL subject: bootstrap copies stay together
  oof <- unlist(lapply(0:(K_FOLD - 1), function(k) {
    ff <- fit(hid_rows[fold != k]); te <- hid_rows[fold == k]
    w1_by_set(drop(X[te, , drop = FALSE] %*% ff$est), dat$set[te], dat$y[te])
  }))
  # Price coefficient for the euro conversion: estimated on all weekends with the cue controlled (cue-free preference
  # parameter, twice the data of the hidden-only estimate). Not defined for WC (no price term).
  pf <- if (mod == "WC") NA_real_ else
    fit_logit(cbind(X, cue = dat$cue), list(), dat$y, dat$set, dat$subject, dat$subject, rep(0, ncol(X) + 1), mod, quiet = TRUE)$est[["price"]]
  c(Raw = raw, Oof = mean(oof), Syst = raw - mean(oof), Distort = mean(L1 - b * S1 - L0), Value = mean(L1 - L0), beta = b,
    price_hid = if (mod != "WC") f$est[["price"]] else NA_real_, price_full = pf)
}
run_all <- function(dat, Xs) {
  out <- lapply(names(Xs), function(m) stat_one(dat, Xs[[m]], m)); names(out) <- names(Xs)
  pB <- out$WB[["price_full"]]
  lapply(out, function(o) c(o, eur_scale = if (!is.na(o[["price_full"]])) 100 / -o[["price_full"]] else 100 / -pB))   # WC borrows WB's
}
point <- run_all(d, designs)

# --- Cluster bootstrap over subjects ------------------------------------------------------------------------
subj <- unique(d$subject); rows_of <- split(seq_len(nrow(d)), d$subject)
boot <- vector("list", N_BOOT)
for (r in seq_len(N_BOOT)) {
  pick <- sample(subj, length(subj), replace = TRUE)
  idx <- unlist(lapply(seq_along(pick), function(j) rows_of[[pick[j]]]))
  newsub <- rep(seq_along(pick), lengths(rows_of[pick]))
  dat <- d[idx, ]; dat$subject <- paste0("b", newsub); dat$set <- paste(dat$subject, dat$set)
  boot[[r]] <- tryCatch(run_all(dat, lapply(designs, function(X) X[idx, , drop = FALSE])), error = function(e) NULL)
  if (r %% 25 == 0) say("  bootstrap ", r, " / ", N_BOOT)
}
boot <- boot[!vapply(boot, is.null, TRUE)]
say("Bootstrap replications kept: ", length(boot), " of ", N_BOOT)

# --- Report -------------------------------------------------------------------------------------------------
measures <- c(Syst = "Syst", Distort = "Distort", Value = "Value", Raw = "SystRaw", Oof = "SystPlacebo")
nsets_vis <- n_distinct(d$set[d$visible == 1]); nsets_hid <- n_distinct(d$set[d$visible == 0])
say("Cue-free models estimated on ", nsets_hid, " hidden-weekend choice sets; welfare evaluated on ", nsets_vis, " visible-weekend sets, ",
    n_distinct(d$subject), " subjects.")
rows <- list()
for (m in names(designs)) {
  p <- point[[m]]; B <- do.call(rbind, lapply(boot, function(b) b[[m]]))
  say("--- ", gsub("\n", "", label[[m]]), ": beta_cue (visible weekends, hidden-weekend utilities as offset) = ", sprintf("%.3f", p[["beta"]]),
      " (bootstrap SE ", sprintf("%.3f", sd(B[, "beta"], na.rm = TRUE)), ")", if (m != "WC") paste0("; price coefficient: hidden weekends only ", sprintf("%.3f", p[["price_hid"]]), ", all weekends with cue controlled ", sprintf("%.3f", p[["price_full"]])) else "; euros use WB's all-weekend price coefficient")
  for (k in names(measures)) {
    u <- p[[k]]; ub <- B[, k]; e <- u * p[["eur_scale"]]; eb <- ub * B[, "eur_scale"]
    q <- quantile(ub, c(.025, .975), na.rm = TRUE); qe <- quantile(eb, c(.025, .975), na.rm = TRUE)
    rows[[length(rows) + 1]] <- data.frame(model = m, measure = measures[[k]], utils = u, se = sd(ub, na.rm = TRUE), lo = q[[1]], hi = q[[2]],
                                           euros = e, se_eur = sd(eb, na.rm = TRUE), lo_eur = qe[[1]], hi_eur = qe[[2]])
    nm <- paste0(tagname[[m]], measures[[k]])
    write_tex_value(nm, u, fmt = "%.4f", file = VALUES); write_tex_value(paste0(nm, "Se"), sd(ub, na.rm = TRUE), fmt = "%.4f", file = VALUES)
    write_tex_value(paste0(nm, "Eur"), e, fmt = "%.1f", file = VALUES); write_tex_value(paste0(nm, "EurSe"), sd(eb, na.rm = TRUE), fmt = "%.1f", file = VALUES)
  }
  write_tex_value(paste0(tagname[[m]], "BetaCue"), p[["beta"]], fmt = "%.3f", file = VALUES)
}
tab <- do.call(rbind, rows); num <- vapply(tab, is.numeric, TRUE); tab[num] <- round(tab[num], 3)
say("=== Welfare per visible weekend (utils, then euros; 95% percentile interval from the cluster bootstrap)")
say(paste(capture.output(print(tab, row.names = FALSE)), collapse = "\n"))
say("Reading: Syst < 0 = cue shifts people toward options with lower cue-free utility; Distort = welfare if the badge carries no ",
    "quality (loss); Value = welfare if the badge is a real quality signal (gain); the cue's welfare effect lies between them. ",
    "Euro figures divide by the price coefficient estimated on hidden weekends only, which is imprecise: read their intervals, not the points.")
write_tex_value("WelfNBoot", length(boot), fmt = "%d", file = VALUES)
