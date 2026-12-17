# Compare point estimates on the same prepared observations.
library(glmmTMB)
source("tutorial/data/prepare-red-knots.R", local = new.env())
prepared <- readRDS("analysis/cache/tutorial-data/red-knots-six-intercept.rds")
observed <- prepared$long
raw <- read.csv("tutorial/data/red-knots-original.csv", fileEncoding = "UTF-8-BOM")
stopifnot(identical(as.character(prepared$wide$individual), as.character(raw$RNR)))
observed$diet <- factor(raw$diet[match(observed$occasion, prepared$wide$occasion)])
stopifnot(nrow(observed)==2101L, !anyNA(observed$diet), identical(levels(observed$diet),c("H","T")),
          all(table(raw$RNR,raw$year,raw$diet)==2L))
base <- value ~ 0 + trait + rr(0 + trait | individual, d = 2) +
  diag(0 + trait | individual) + rr(0 + trait | occasion, d = 2)
fit_model <- function(formula, control, start = NULL) {
  set.seed(20261130L)
  glmmTMB(formula, data = observed, dispformula = ~ 0 + trait,
          REML = FALSE, control = control, start = start)
}
bfgs <- glmmTMBControl(optimizer = optim, optArgs = list(method = "BFGS"),
                      optCtrl = list(maxit = 1500, reltol = 1e-11))
screen <- function(fit) {
  g <- max(abs(fit$sdr$gradient.fixed))
  isTRUE(fit$fit$convergence==0) && isTRUE(fit$sdr$pdHess) && is.finite(g) &&
    g<=.01 && is.finite(as.numeric(logLik(fit))) && nobs(fit)==nrow(observed)
}
report <- function(formula, model) {
  fit <- fit_model(formula,bfgs)
  if(!screen(fit)) {
    start <- fit$obj$env$parList(fit$fit$par)[c("beta","betadisp","theta")]
    scaled <- glmmTMBControl(optimizer=optim,optArgs=list(method="BFGS"),
      optCtrl=list(maxit=1500,reltol=1e-14,parscale=rep(.025,length(fit$fit$par))))
    fit <- fit_model(formula,scaled,start)
  }
  within <- as.matrix(VarCorr(fit)$cond$occasion)
  within <- within + diag(exp(2*fixef(fit)$disp[rownames(within)]))
  stopifnot(all(is.finite(within)), min(eigen(within,symmetric=TRUE)$values)>0)
  r <- cov2cor(within)
  data.frame(model, n=nobs(fit), convergence=fit$fit$convergence,
    positive_hessian=isTRUE(fit$sdr$pdHess), gradient=max(abs(fit$sdr$gradient.fixed)),
    AIC=AIC(fit), gizzard_feeding=r["traitgizzard","traitfeeding"],
    activity_feeding=r["traitactivity","traitfeeding"], passes=screen(fit))
}
results <- rbind(report(base,"Intercepts only"),report(update(base,.~.+trait:diet),"Trait-specific diet effects"))
print(results,row.names=FALSE)
write.csv(results,"analysis/cache/tutorial-data/red-knots-diet-sensitivity.csv",row.names=FALSE)
stopifnot(all(results$passes))
