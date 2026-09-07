# Run from the repository root after Rscript analysis/run_all.R.
# These are descriptive marginal residual checks, not independent-normality tests.
library(glmmTMB)
library(ggplot2)
paths <- c(red_knots="red_knots_glmmTMB_ml.rds",dogs="dogs_glmmTMB_W_dispersion_BFGS.rds",charr="charr_glmmTMB_W_dispersion.rds")
covs <- read.csv("analysis/results/covariance.csv")
rows <- lapply(names(paths), function(dataset) {
  fit <- readRDS(file.path("analysis/cache", paths[[dataset]]))
  if (!inherits(fit,"glmmTMB")) fit <- fit$fit
  d <- fit$frame
  fitted_mean <- predict(fit, newdata=d, re.form=NA, type="response")
  z <- covs[covs$dataset == dataset & covs$engine == "glmmTMB" &
              covs$part == "total" & covs$trait_row == covs$trait_col, ]
  variance <- tapply(z$estimate, sub("^trait","",z$trait_row), sum)
  data.frame(dataset=dataset,trait=sub("^score_","",as.character(d$trait)),
    fitted_mean=fitted_mean,
    residual=(d$value-fitted_mean)/sqrt(variance[as.character(d$trait)]))
})
diagnostic <- do.call(rbind,rows)
stopifnot(all(is.finite(diagnostic$residual)))
write.csv(diagnostic,"analysis/results/marginal_residuals.csv",row.names=FALSE)
p <- ggplot(diagnostic,aes(fitted_mean,residual)) + geom_point(alpha=.18,size=.7) +
  geom_hline(yintercept=0,colour="#b34a36") + facet_wrap(vars(dataset,trait),scales="free_x",ncol=3) +
  labs(x="Fitted mean from fixed effects",y="Marginal residual / fitted total SD") + theme_minimal(base_size=10)
ggsave("tutorial/figures/marginal-residuals.png",p,width=10,height=10,dpi=140)
p <- ggplot(diagnostic,aes(sample=residual)) + stat_qq(alpha=.2,size=.7) + stat_qq_line(colour="#b34a36") +
  facet_wrap(vars(dataset,trait),ncol=3) + labs(x="Standard-normal theoretical quantile",y="Marginal residual quantile") + theme_minimal(base_size=10)
ggsave("tutorial/figures/marginal-qq.png",p,width=10,height=10,dpi=140)
