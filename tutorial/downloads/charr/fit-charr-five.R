# Run after preparing the workbook with tutorial/data/prepare-charr.R.
suppressPackageStartupMessages(library(glmmTMB))
if (packageVersion("glmmTMB") != "1.1.14" || packageVersion("TMB") != "1.9.21")
  stop("Use glmmTMB 1.1.14 and TMB 1.9.21 for this constrained fit.")
out <- "analysis/cache/tutorial-data"
output <- file.path(out, "charr-five-focal.csv")
if (file.exists(output) && unlink(output) != 0L) stop("Cannot clear the previous focal output.")
input <- file.path(out, "charr-nine-intercept.rds")
if (!file.exists(input)) stop("Run tutorial/data/prepare-charr.R from the project folder first.")
prepared <- readRDS(input)
traits <- c("Dtot", "Exit.time", "Center.freq", "Border.duration", "Ang.vel")
data <- droplevels(prepared$long[prepared$long$trait %in% traits, ])
stopifnot(nrow(data)==11798L, nlevels(data$individual)==1185L, nlevels(data$occasion)==2370L,
          identical(levels(data$trait), c("Dtot","Exit.time","Border.duration","Center.freq","Ang.vel")))
# The starts are the fitted coefficients used in the checked bootstrap.
start <- list(beta = c(1.11564064648481e-06, -5.29413252031179e-07, -0.000657315765984157,
3.98061441494419e-07, 0.0103136612625444), betadisp = c(-1.89481706236747,
-6.90775527898214, -0.991032508625478, -1.16779907298468, -0.363402646450053
), theta = c(0.697495905162833, 0.150085738597662, -0.51272543349901,
0.613750960444683, 0.686345537231693, -0.518296077871169, 0.0558984247272872,
-0.0556031727891537, 0.335701009484887, -2.55071454561801, -1.14672660607769,
-1.19604713074405, -1.35329833876656, -6.90775527898214, 0.695988395818705,
0.733089836708857, -0.274369451987102, 0.621474948463761, 0.601058443164264,
-0.359279723651054, -0.0669957353911711, 0.00588652186661287,
0.0573209033355405))

fit_formula <- value ~ 0 + trait +
  rr(0 + trait | individual, d = 2) + diag(0 + trait | individual) +
  rr(0 + trait | occasion, d = 2)
fit_control <- glmmTMBControl(optimizer = optim,
  optArgs = list(method = "BFGS"), optCtrl = list(maxit = 220, reltol = 1e-13))
fit_data <- glmmTMB(fit_formula, data = data, dispformula = ~ 0 + trait,
  REML = FALSE, start = start, control = fit_control, doFit = FALSE)
# In the checked package version, assemble the reduced-rank map first.
# These slots are the angular-velocity between-fish and exit-time within-fish SDs.
stopifnot(length(fit_data$parameters$theta)==23L, length(fit_data$parameters$betadisp)==5L)
fit_data$mapArg$theta[14] <- NA
fit_data$mapArg$theta <- droplevels(fit_data$mapArg$theta)
fit_data$mapArg$betadisp <- factor(c(1, NA, 2:4))
fit_data$parameters$theta[14] <- log(0.001)
fit_data$parameters$betadisp[2] <- log(0.001)
fit <- glmmTMB::fitTMB(fit_data)
gradient <- max(abs(fit$sdr$gradient.fixed))
checks <- data.frame(convergence = fit$fit$convergence, positive_hessian = isTRUE(fit$sdr$pdHess),
                     maximum_absolute_gradient = gradient)
print(checks, row.names = FALSE)
if (fit$fit$convergence != 0 || !isTRUE(fit$sdr$pdHess) || !is.finite(gradient) || gradient > .01)
  stop("This fit missed the numerical screen. Use the archived five-trait results for interpretation.")
stopifnot(length(fit$fit$par)==31L)
vc <- VarCorr(fit)$cond
stopifnot(abs(vc$individual.1["traitAng.vel","traitAng.vel"] - 1e-6) < 1e-12,
          abs(exp(2*fixef(fit)$disp["traitExit.time"]) - 1e-6) < 1e-12)
between <- as.matrix(vc$individual) + as.matrix(vc$individual.1)
within <- as.matrix(vc$occasion) +
  diag(exp(2 * fixef(fit)$disp[rownames(vc$occasion)]))
focal <- c(between = cov2cor(between)["traitDtot","traitExit.time"],
           within = cov2cor(within)["traitDtot","traitExit.time"])
points <- data.frame(between = focal[["between"]], within = focal[["within"]],
                     difference = focal[["between"]] - focal[["within"]])
print(points, row.names = FALSE)
write.csv(points, output, row.names = FALSE)
