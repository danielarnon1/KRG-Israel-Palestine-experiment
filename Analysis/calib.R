# Calibration check of the joint heterogeneity test: permute arm labels (sharp null of no effect for anyone) and look at the p-value distribution
source("lib.R"); set.seed(7)
mods <- c("m_anfal","m_prayer","m_trust","m_threat","m_kurdid","m_gov","m_educ","m_party","m_age","m_discrim")
ys <- c("orient","fav_isr","similar")
res <- list()
for (b in 1:60) {
  dd <- d; dd$arm <- sample(dd$arm)
  for (y in ys) for (k in mods) { r <- het_test(dd, y, k); if (!is.null(r)) res[[length(res)+1]] <- r[r$arm=="All passages", c("y","mod","p")] }
}
r <- bind_rows(res)
cat("n tests:", nrow(r), "\n"); print(round(quantile(r$p, c(.01,.05,.1,.25,.5,.75,.9)), 3))
cat("share p<.05:", round(mean(r$p < .05),3), " share p<.10:", round(mean(r$p < .10),3), "\n")
# real data for the same set
real <- bind_rows(lapply(ys, function(y) bind_rows(lapply(mods, function(k) { x <- het_test(d, y, k); x[x$arm=="All passages", c("y","mod","p")] }))))
cat("real data share p<.05:", round(mean(real$p < .05),3), " (n =", nrow(real), ")  share p<.10:", round(mean(real$p < .10),3), "\n"); print(round(quantile(real$p, c(.05,.25,.5,.75)),3))
