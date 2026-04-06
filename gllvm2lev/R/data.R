#' Red knot behavioural and physiological traits
#'
#' A dataset of six behavioural and physiological traits measured on 58 wild
#' red knots (*Calidris canutus*) over two years with four replicates per year,
#' in a cross-over diet experiment (soft vs. hard diet).
#'
#' @format A data frame with one row per observation occasion and the following
#'   columns:
#' \describe{
#'   \item{`RNR`}{Individual ID (factor).}
#'   \item{`year`}{Year of observation (factor; 2015 or 2016).}
#'   \item{`replicate`}{Replicate within year (factor; 1–4).}
#'   \item{`obs_ID`}{Unique observation ID (factor), constructed as
#'     `RNR_year_replicate`.}
#'   \item{`sex`}{Sex (factor).}
#'   \item{`age`}{Age class (factor).}
#'   \item{`diet`}{Diet treatment in that replicate (factor: soft or hard).}
#'   \item{`mass`}{Body mass (g).}
#'   \item{`tt`}{Trial type or time indicator.}
#'   \item{`gizzard`}{Gizzard mass (g).}
#'   \item{`MassBMR`}{Mass-specific basal metabolic rate.}
#'   \item{`BMR_W`}{Basal metabolic rate (Watts).}
#'   \item{`chamber`}{Respirometry chamber ID.}
#'   \item{`activity`}{Proportion time active (original scale 0–1).}
#'   \item{`feeding`}{Proportion time feeding (original scale 0–1).}
#'   \item{`exploration`}{Exploration score (original scale 0–1).}
#'   \item{`activity_logit`}{Logit-transformed activity.}
#'   \item{`feeding_logit`}{Logit-transformed feeding.}
#'   \item{`exploration_logit`}{Logit-transformed exploration.}
#' }
#'
#' @details
#' Proportional traits (activity, feeding, exploration) were logit-transformed
#' after applying a small squeezing correction to avoid boundary values:
#' `qlogis(pmin(pmax(x, 0.001), 0.999))`.
#'
#' @source
#' Kok, E.M.A., et al. (2019). Fuelling and racing: How red knots optimise
#' their migratory journey. *American Naturalist* 193, 828–845.
#'
#' Mathot, K.J., et al. (2020). Individual variation in digestive organ size
#' does not consistently predict digestive performance in red knots.
#' *Journal of Experimental Biology* 223, jeb218164.
#' @usage data(redknots)
#' @keywords datasets
"redknots"

#' Arctic charr behavioural and morphological traits
#'
#' A dataset of nine behavioural and morphological traits measured on
#' individual arctic charr (*Salvelinus alpinus*) across multiple replicates
#' in a controlled aquaculture study.
#'
#' @format A data frame with one row per observation occasion and the following
#'   columns:
#' \describe{
#'   \item{`ID`}{Individual ID (factor).}
#'   \item{`obs_ID`}{Unique observation ID (factor).}
#'   \item{`Treatment`}{Experimental treatment (factor).}
#'   \item{`Morph`}{Morph type (factor).}
#'   \item{`Replicate`}{Replicate number.}
#'   \item{`Tmean`}{Mean water temperature (°C).}
#'   \item{`logW`}{Log body mass.}
#'   \item{`TL`}{Total length (cm).}
#'   \item{`FL`}{Fork length (cm).}
#'   \item{`logDtot`}{Log total distance moved.}
#'   \item{`logVelocity`}{Log mean velocity.}
#'   \item{`logExit`}{Log exit time.}
#'   \item{`Ang.vel`}{Angular velocity.}
#'   \item{`logCenter_dur`}{Log duration in centre zone.}
#'   \item{`logShelter_dur`}{Log duration in shelter zone.}
#' }
#'
#' @source
#' Dellinger, M., et al. (2023). Individual variation in integrated
#' plasticity of correlated traits. *Proceedings of the Royal Society B*
#' 290, 20230037.
#' @usage data(charr)
#' @keywords datasets
"charr"
