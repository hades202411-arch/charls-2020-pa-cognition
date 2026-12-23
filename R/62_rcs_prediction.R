# Reproduce the natural cubic spline (RCS) prediction grid with HC3 pointwise CIs
# Model exactly as 60_revision_outputs.R lines 141-151
dd <- readRDS("./output/clean_v4/analysis_main_data.rds")
stopifnot(nrow(dd) == 14248)
COV <- c("age", "male", "married", "agri", "education_level", "htn", "dm", "dys")
fml <- function(y, xs) as.formula(paste(y, "~", paste(xs, collapse = " + ")))
library(splines)

knots <- as.numeric(quantile(dd$PA1000, c(.10, .50, .90)))
cat("knots (per 1000):", sprintf("%.6f", knots), "\n")

m_lin <- lm(fml("COG_z", c("PA1000", COV)), data = dd)
m_ns  <- lm(fml("COG_z", c("ns(PA1000, knots = knots[2], Boundary.knots = knots[c(1, 3)])", COV)), data = dd)
lr <- anova(m_lin, m_ns)
cat("LRT p:", sprintf("%.6e", lr$`Pr(>F)`[2]), " df:", lr$Df[2], " r2:", sprintf("%.6f", summary(m_ns)$r.squared), "\n")

# HC3 meat/bread using base R
X <- model.matrix(m_ns)
e <- resid(m_ns)
h <- hatvalues(m_ns)
bread <- solve(crossprod(X))
w <- e^2 / (1 - h)^2
meat <- crossprod(X, X * w)
V <- bread %*% meat %*% bread

# prediction grid
nd <- dd[rep(1, 400), ]
nd$PA1000 <- seq(min(dd$PA1000), max(dd$PA1000), length.out = 400)
for (v in c("age", "male", "married", "agri", "htn", "dm", "dys")) nd[[v]] <- mean(dd[[v]])
edu_mode <- names(which.max(table(dd$education_level)))
nd$education_level <- factor(edu_mode, levels = levels(dd$education_level))

Xg <- model.matrix(delete.response(terms(m_ns)), data = nd)
b <- coef(m_ns)
fit <- as.numeric(Xg %*% b)
se_hc3 <- sqrt(rowSums((Xg %*% V) * Xg))
se_ns <- predict(m_ns, newdata = nd, se.fit = TRUE)$se.fit
df <- df.residual(m_ns)
qt975 <- qt(.975, df)

out <- data.frame(
  PA = nd$PA1000 * 1000,
  fit = fit,
  se_hc3 = se_hc3,
  lo_hc3 = fit - qt975 * se_hc3,
  hi_hc3 = fit + qt975 * se_hc3,
  lo_ols = fit - qt975 * se_ns,
  hi_ols = fit + qt975 * se_ns
)
write.csv(out, file.path(".", "analysis_output", "16_rcs_prediction_grid.csv"), row.names = FALSE)

# summary diagnostics for notes
info <- data.frame(
  stat = c("n", "lrt_p", "lrt_df", "r2", "knot1", "knot2", "knot3", "pa_min", "pa_max", "median",
           "fit_at_median", "fit_at_max", "above_turn", "hc3_se_min", "hc3_se_max"),
  val = c(nrow(dd), lr$`Pr(>F)`[2], lr$Df[2], summary(m_ns)$r.squared,
          knots[1] * 1000, knots[2] * 1000, knots[3] * 1000,
          min(dd$PA1000) * 1000, max(dd$PA1000) * 1000, median(dd$PA) ,
          fit[which.min(abs(out$PA - median(dd$PA)))], tail(fit, 1),
          sum(dd$PA1000 > 3.031025956), min(se_hc3), max(se_hc3))
)
write.csv(info, file.path(".", "analysis_output", "rcs_model_info.csv"), row.names = FALSE)
print(info)
cat("head: \n"); print(head(out, 3))
