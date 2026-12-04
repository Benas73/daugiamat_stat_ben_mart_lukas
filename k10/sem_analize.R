library(lavaan)

ess <- read.csv("k6/Duomenys/ESS10.csv")
clean <- function(x, bad) { x[x %in% bad] <- NA; x }

d <- data.frame(
  cntry    = ess$cntry,
  eduyrs   = clean(ess$eduyrs,   c(77, 88, 99)),
  hinctnta = clean(ess$hinctnta, c(77, 88, 99)),
  hincfel  = 5 - clean(ess$hincfel, c(7, 8, 9)),  # apverstas
  stflife  = clean(ess$stflife,  c(77, 88, 99)),
  happy    = clean(ess$happy,    c(77, 88, 99)),
  health   = 6 - clean(ess$health, c(7, 8, 9)),   # apverstas
  stfdem   = clean(ess$stfdem,   c(77, 88, 99))
)

model6 <- '
  econ =~ hinctnta + eduyrs + hincfel
  swb  =~ stflife + happy + health
  swb    ~ econ
  stfdem ~ econ + swb
'

# 1) Lietuva
fit <- sem(model6, data = d[d$cntry == "LT", ], estimator = "MLR", missing = "fiml")
summary(fit, standardized = TRUE, fit.measures = TRUE)

# 2) Visos šalys
for (cn in sort(unique(d$cntry))) {
  f <- sem(model6, data = d[d$cntry == cn, ], estimator = "MLR", missing = "fiml")
  m <- fitMeasures(f, c("chisq.scaled", "df", "pvalue.scaled", "rmsea.robust"))
  cat(sprintf("%s  p = %.4f  Chi^2/df = %5.2f  RMSEA = %.3f  %s\n", cn, m[3], m[1] / m[2], m[4],
              ifelse(m[3] >= 0.01 | m[1] / m[2] < 3, "PRAEINA", "NEPRAEINA")))
}
