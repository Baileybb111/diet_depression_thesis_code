# Run after summarise.R in the directory containing draws/.
# Pass the locked 100-draw table as the first argument.
source_path <- commandArgs(trailingOnly = TRUE)[1]
old <- read.csv(source_path)
current <- read.csv("quantile_bootstrap_R10000.csv")
outcomes <- c(bmi_z = "BMI", wc_z = "WC", whtr_z = "WHtR", whr_z = "WHR")
terms <- c(hds_z = "healthy_diet_score", uds_z = "unhealthy_diet_score")
current$outcome <- unname(outcomes[current$outcome])
current$term <- unname(terms[current$term])
keys <- c("outcome", "term", "quantile")
stopifnot(!anyNA(current), !anyDuplicated(old[keys]), !anyDuplicated(current[keys]))
comparison <- merge(old[c(keys, "estimate", "conf_low", "conf_high")], current, by = keys)
stopifnot(nrow(comparison) == 40, all(comparison$B == 10000))
write.csv(comparison, "comparison_R100_R10000.csv", row.names = FALSE)

# Subtract within each draw to preserve the pairing of high and low quantiles.
differences <- vapply(sprintf("draws/%05d.rds", 1:10000), function(path) {
  fit <- readRDS(path)
  as.numeric(fit[, ".90", ] - fit[, ".10", ])
}, numeric(8))
labels <- expand.grid(term = unname(terms), outcome = unname(outcomes))
points <- reshape(old[old$quantile %in% c(0.1, 0.9), c(keys, "estimate")],
                  idvar = c("term", "outcome"), timevar = "quantile", direction = "wide")
labels$lower <- apply(differences, 1, quantile, 0.025)
labels$upper <- apply(differences, 1, quantile, 0.975)
labels$se <- apply(differences, 1, sd)
paired <- merge(labels, points, by = c("term", "outcome"))
paired$estimate <- paired$estimate.0.9 - paired$estimate.0.1
paired$p_holm <- p.adjust(2 * pnorm(-abs(paired$estimate / paired$se)), "holm")
stopifnot(nrow(paired) == 8, !anyNA(paired))
write.csv(paired, "paired_P90_minus_P10_R10000.csv", row.names = FALSE)
