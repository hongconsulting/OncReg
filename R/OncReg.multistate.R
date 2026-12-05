#' Difference in Aalen–Johansen state occupation probability at a fixed time point
#'
#' Compares the Aalen–Johansen¹ probability of being in a state at a fixed time
#' point between each arm and the baseline arm (the lowest value of `group`).
#' Confidence intervals use unpooled infinitesimal jackknife variances on the
#' identity scale and *p*-values use Wald tests on the logit scale².
#' @param id Vector of patient identifiers.
#' @param tstart Numeric vector of interval start times.
#' @param tstop Numeric vector of interval stop times.
#' @param event Vector of the state entered at `tstop`, or `censorname` if the
#' interval ends in censoring.
#' @param group Numeric vector of arm indicators (one value per row; constant
#' within patient). The lowest value is the baseline arm.
#' @param statename String naming the state whose probability is compared.
#' @param fixedt Numeric time point at which the probabilities are compared.
#' @param censorname Value of `event` that indicates censoring. Default = `"censor"`.
#' @param conf.level Numeric confidence level. Default = `0.95`.
#' @param LOCF Logical. If `TRUE`, the probability beyond an arm's last
#' observation is carried forward. If `FALSE`, it is `NA`. Default = `FALSE`.
#' @return A numeric matrix with one row per non-baseline arm, named by its
#' `group` value, and columns:
#' \describe{
#'   \item{diff}{Difference in probability, arm minus baseline.}
#'   \item{SE}{Standard error of the difference.}
#'   \item{LL}{Lower confidence limit.}
#'   \item{UL}{Upper confidence limit.}
#'   \item{p}{Two-sided *p*-value.}
#' }
#' @details
#' Each row of the input is one interval `(tstart, tstop]` for a patient, ending
#' with entry into the state `event` or with censoring. All patients start in a
#' common initial state.
#'
#' Where the probability is `0` or `1`, the standard error is set to `0`. When
#' either arm's probability is `0` or `1`, the logit transform is undefined and
#' the *p*-value falls back to the identity-scale Wald test. When both standard
#' errors are `0`, the *p*-value is `1` if the arms are equal and `0` otherwise.
#' @references
#' 1. Aalen, O.O. and Johansen, S., 1978. An empirical transition matrix for
#' non-homogeneous Markov chains based on censored observations.
#' *Scandinavian Journal of Statistics*, 5(3), pp. 141–150.
#' 2. Klein, J.P., Logan, B., Harhoff, M. and Andersen, P.K., 2007. Analyzing
#' survival curves at a fixed point in time. *Statistics in Medicine*, 26(24),
#' pp. 4505–4519.
#' @examples
#' data <- survival::myeloid
#' data <- OR.MSsurvdata(id = data$id, survtime = data$futime,
#'                       survstatus = data$death,
#'                       eventtimes = data[c("crtime", "rltime")],
#'                       eventnames = c("CR", "relapse"),
#'                       keep = data[c("trt", "flt3")])
#' OR.AJdiff(id = data$id, tstart = data$tstart, tstop = data$tstop,
#'           event = data$event, group = as.numeric(data$trt == "B"),
#'           statename = "CR", fixedt = 365.2425)
#' @family survival
#' @export
OR.AJdiff <- function(id, tstart, tstop, event, group, statename, fixedt,
                      censorname = "censor", conf.level = 0.95, LOCF = FALSE) {
  event   <- as.character(event)
  states  <- unique(event[event != censorname])
  if (sum(states == statename) == 0) stop("[OR.AJdiff] statename not found in event")
  # first level of event must be censoring
  event   <- factor(event, levels = c(censorname, states))
  arms    <- sort(unique(group))
  n.arms  <- length(arms)
  pstate    <- numeric(n.arms)
  pstate.SE <- numeric(n.arms)
  for (i in 1:n.arms) {
    in.arm <- group == arms[i]
    fit    <- survival::survfit(survival::Surv(tstart[in.arm], tstop[in.arm], event[in.arm]) ~ 1,
                                id = id[in.arm])
    fit.t  <- summary(fit, times = fixedt, extend = TRUE)
    k      <- match(statename, fit$states)
    pstate[i]    <- fit.t$pstate[1, k]
    pstate.SE[i] <- fit.t$std.err[1, k] # identity scale for multistate fits
    if (!LOCF && fixedt > max(tstop[in.arm])) { # undefined past the last observation
      pstate[i]    <- NA
      pstate.SE[i] <- NA
    }
  }
  pstate.SE[pstate == 0 | pstate == 1] <- 0
  pstate.base    <- pstate[1]
  pstate.comp    <- pstate[-1]
  pstate.SE.base <- pstate.SE[1]
  pstate.SE.comp <- pstate.SE[-1]
  diff    <- pstate.comp - pstate.base
  diff.SE <- sqrt(pstate.SE.comp^2 + pstate.SE.base^2)
  z       <- stats::qnorm(1 - (1 - conf.level) / 2)
  # Wald chi-square on the logit scale; delta method: Var(logit p) = Var(p) / (p (1 - p))^2
  Wald.chisq <- numeric(n.arms - 1)
  logit.mask <- !is.na(diff) & pstate.base > 0 & pstate.base < 1 & pstate.comp > 0 & pstate.comp < 1
  var.logit.base <- pstate.SE.base^2 / (pstate.base * (1 - pstate.base))^2
  var.logit.comp <- pstate.SE.comp[logit.mask]^2 / (pstate.comp[logit.mask] * (1 - pstate.comp[logit.mask]))^2
  Wald.chisq[logit.mask] <- (stats::qlogis(pstate.comp[logit.mask]) - stats::qlogis(pstate.base))^2 /
    (var.logit.base + var.logit.comp)
  # fallback: identity-scale Wald where either arm is at 0 or 1 (logit undefined)
  Wald.chisq[!logit.mask] <- diff[!logit.mask]^2 / diff.SE[!logit.mask]^2
  p <- 2 * stats::pnorm(-sqrt(Wald.chisq))
  p[diff.SE == 0 & diff == 0] <- 1   # fallback: both arms at the same boundary
  p[diff.SE == 0 & diff != 0] <- 0   # fallback: arms at opposite boundaries
  output <- cbind(diff, diff.SE, diff - z * diff.SE, diff + z * diff.SE, p)
  dimnames(output) <- list(arms[-1], c("diff", "SE", "LL", "UL", "p"))
  return(output)
}

#' Multistate Cox regression
#'
#' Fits a multistate Cox model¹ and returns hazard ratios for each column of
#' `X`, either for every observed transition or, in shared-coefficient mode, for
#' entering and leaving `statename`.
#' @param id Vector of patient identifiers.
#' @param tstart Numeric vector of interval start times.
#' @param tstop Numeric vector of interval stop times.
#' @param event Vector of the state entered at `tstop`, or `censorname` if the
#' interval ends in censoring.
#' @param X Numeric matrix of predictors (one row per interval; constant within
#' patient), with column names. A vector is treated as a one-column matrix
#' named after the argument passed.
#' @param statename String naming the state of interest; required if `shared`
#' is `TRUE`, ignored otherwise. Default = `NULL`.
#' @param shared Logical. If `TRUE`, every observed transition into `statename`
#' shares one coefficient per predictor ("entry") and every observed transition
#' out of it shares another ("exit"). If `FALSE`, every observed transition has
#' its own coefficients. Default = `TRUE`.
#' @param censorname Value of `event` that indicates censoring. Default =
#' `"censor"`.
#' @param strata Optional vector of stratification factor (one value per row;
#' constant within patient). Default = `NULL`.
#' @param conf.level Numeric confidence level. Default = `0.95`.
#' @return A numeric matrix with columns `HR`, `LL`, `UL` and `p` (two-sided),
#' and one row per transition and predictor, named `"<transition>: <predictor>"`,
#' where `<transition>` is `"entry"` or `"exit"` if `shared` is `TRUE`, and
#' `"<from> -> <to>"` otherwise.
#' @details
#' Each row of the input is one interval `(tstart, tstop]` for a patient, ending
#' with entry into the state `event` or with censoring. All patients start in a
#' common initial state, named `"(s0)"`, and the state occupied during each
#' interval follows from the patient's previous events. Every transition keeps
#' its own baseline hazard, and time is measured from the start of follow-up.
#' Standard errors are model-based. If `statename` has no
#' observed exits, there are no exit rows.
#' @references
#' 1. Andersen, P.K. and Gill, R.D., 1982. Cox's regression model for counting
#' processes: a large sample study. *The Annals of Statistics*, 10(4),
#' pp. 1100–1120.
#' @examples
#' data <- survival::myeloid
#' data <- OR.MSsurvdata(id = data$id, survtime = data$futime,
#'                       survstatus = data$death,
#'                       eventtimes = data[c("crtime", "rltime")],
#'                       eventnames = c("CR", "relapse"),
#'                       keep = data[c("trt", "flt3")])
#' OR.MSCox(id = data$id, tstart = data$tstart, tstop = data$tstop,
#'          event = data$event, X = data.frame(B = as.numeric(data$trt == "B")),
#'          shared = TRUE, statename = "CR", strata = data$flt3)
#' OR.MSCox(id = data$id, tstart = data$tstart, tstop = data$tstop,
#'          event = data$event, X = data.frame(B = as.numeric(data$trt == "B")),
#'          shared = FALSE, strata = data$flt3)
#' @family survival
#' @export
OR.MSCox <- function(id, tstart, tstop, event, X, statename = NULL, shared = TRUE,
                     censorname = "censor", strata = NULL, conf.level = 0.95) {
  event  <- as.character(event)
  states <- unique(event[event != censorname])
  initial <- "(s0)"
  if (sum(states == initial) > 0) stop("[OR.MSCox] event must not contain the state name (s0)")
  if (shared) {
    if (is.null(statename)) stop("[OR.MSCox] statename is required if shared is TRUE")
    if (sum(states == statename) == 0) stop("[OR.MSCox] statename not found in event")
  }
  # predictors: a vector becomes a one-column matrix; internal names avoid clashes
  if (is.null(dim(X))) {
    X <- matrix(X, ncol = 1, dimnames = list(NULL, deparse(substitute(X))))
  }
  X <- as.matrix(X)
  if (nrow(X) != length(id)) stop("[OR.MSCox] X must have one row per interval")
  if (is.null(colnames(X))) colnames(X) <- paste0("X", seq_len(ncol(X)))
  X.labels <- colnames(X)
  X.names  <- paste0("X.", seq_len(ncol(X)))
  # state occupied during each interval: the initial state for a patient's first
  # interval, otherwise the state entered at the end of the previous interval
  ord   <- order(id, tstart)
  first <- !duplicated(id[ord])
  istate.ord <- c(initial, event[ord][-length(ord)])
  istate.ord[first] <- initial
  istate <- character(length(id))
  istate[ord] <- istate.ord
  if (sum(istate == censorname) > 0) stop("[OR.MSCox] censored interval followed by further intervals")
  data <- data.frame(id = id, tstart = tstart, tstop = tstop,
                     event = factor(event, levels = c(censorname, states)),
                     istate = factor(istate, levels = c(initial, states)))
  data[X.names] <- X
  predictors <- paste(X.names, collapse = " + ")
  base <- "survival::Surv(tstart, tstop, event) ~ 1"
  if (!is.null(strata)) {
    data$stratum <- strata
    base <- paste(base, "+ strata(stratum)")
  }
  if (shared) {
    # observed transitions into and out of the state of interest; one shared
    # coefficient per predictor and direction, each transition keeps its own baseline
    is.move <- event != censorname
    into <- unique(paste0('"', istate[is.move & event == statename & istate != statename],
                          '":"', statename, '"'))
    out  <- unique(paste0('"', statename, '":"', event[is.move & istate == statename], '"'))
    if (sum(is.move & istate == statename) == 0) out <- character(0)
    model.text <- c(base, paste(paste(into, collapse = " + "), "~", predictors, "/ common"))
    if (length(out) > 0) {
      model.text <- c(model.text, paste(paste(out, collapse = " + "), "~", predictors, "/ common"))
    }
  } else {
    # separate coefficients for every observed transition
    model.text <- sub("~ 1", paste("~", predictors), base, fixed = TRUE)
  }
  # coxph recognises strata() by name inside the formula, so it is bound locally
  strata <- survival::strata
  model <- vector("list", length(model.text))
  for (f in seq_along(model.text)) model[[f]] <- stats::as.formula(model.text[f], env = environment())
  if (length(model) == 1) model <- model[[1]]
  fit <- survival::coxph(model, data = data, id = id, istate = istate, robust = FALSE)
  fit.summary <- summary(fit, conf.int = conf.level)
  p.column <- ncol(fit.summary$coefficients)
  # one row per transition (or direction) and predictor, read off fit$cmap
  transitions <- colnames(fit$cmap)
  ends <- matrix(as.integer(unlist(strsplit(transitions, ":", fixed = TRUE))), ncol = 2, byrow = TRUE)
  if (shared) {
    labels <- rep("", length(transitions))
    labels[fit$states[ends[, 2]] == statename] <- "entry"
    labels[fit$states[ends[, 1]] == statename] <- "exit"
  } else {
    labels <- paste(fit$states[ends[, 1]], "->", fit$states[ends[, 2]])
  }
  output <- NULL
  row.names <- character(0)
  for (t in seq_along(transitions)) {
    # in shared mode, report each direction once
    if (labels[t] == "" || (shared && sum(labels[seq_len(t - 1)] == labels[t]) > 0)) next
    for (x in seq_along(X.names)) {
      k <- fit$cmap[X.names[x], transitions[t]]
      if (k == 0) next
      output <- rbind(output, c(fit.summary$conf.int[k, c(1, 3, 4)], fit.summary$coefficients[k, p.column]))
      row.names <- c(row.names, paste0(labels[t], ": ", X.labels[x]))
    }
  }
  dimnames(output) <- list(row.names, c("HR", "LL", "UL", "p"))
  return(output)
}

#' Long-format multistate survival data from event times
#'
#' Converts wide data, one row per patient with the time each state is entered,
#' into long-format multistate survival data: one row per interval
#' `(tstart, tstop]`, ending with entry into the state `event` or with censoring.
#' @param id Vector of patient identifiers (one value per patient).
#' @param survtime Numeric vector of follow-up times.
#' @param survstatus Optional numeric vector of event indicators for `survtime`,
#' where `1` denotes `terminalname` and `0` denotes censoring. Default = `NULL`.
#' @param eventtimes Data frame or matrix of times at which each state is
#' entered, one column per state (`NA` if never entered).
#' @param eventnames Optional string vector of state names, one per column of
#' `eventtimes`. Default = `colnames(eventtimes)`.
#' @param keep Optional data frame of columns to carry onto every interval (one
#' row per patient). Default = `NULL`.
#' @param censorname String value of `event` indicating censoring. Default =
#' `"censor"`.
#' @param terminalname String state name for `survstatus = 1`. Default = `"death"`.
#' @return A data frame with one row per interval and columns `id`, `tstart`,
#' `tstop`, `event` (factor with `censorname` as the first level) and any columns
#' of `keep`.
#' @details
#' All patients start in a common initial state at time `0`. An event at exactly
#' `survtime` ends the patient's follow-up; otherwise the last interval ends
#' with censoring at `survtime`. Event times must be positive, no later than
#' `survtime`, and distinct within a patient.
#' @examples
#' data <- survival::myeloid
#' data <- OR.MSsurvdata(id = data$id, survtime = data$futime,
#'                       survstatus = data$death,
#'                       eventtimes = data[c("crtime", "rltime")],
#'                       eventnames = c("CR", "relapse"),
#'                       keep = data[c("trt", "flt3")])
#' head(data)
#' @family survival
#' @export
OR.MSsurvdata <- function(id, survtime, survstatus = NULL, eventtimes, eventnames = NULL,
                          keep = NULL, censorname = "censor", terminalname = "death") {
  eventtimes <- as.matrix(eventtimes)
  if (is.null(eventnames)) eventnames <- colnames(eventtimes)
  n <- length(id)
  if (length(survtime) != n | nrow(eventtimes) != n) {
    stop("[OR.MSsurvdata] id, survtime and eventtimes must have one value or row per patient")
  }
  if (length(eventnames) != ncol(eventtimes)) {
    stop("[OR.MSsurvdata] eventnames must have one value per column of eventtimes")
  }
  if (sum(duplicated(id)) > 0) stop("[OR.MSsurvdata] id must have one value per patient")
  if (sum(is.na(id) | is.na(survtime)) > 0) stop("[OR.MSsurvdata] id and survtime must not contain missing values")
  if (!is.null(survstatus)) {
    if (length(survstatus) != n | sum(is.na(survstatus)) > 0) {
      stop("[OR.MSsurvdata] survstatus must have one non-missing value per patient")
    }
    if (sum(eventnames == terminalname) > 0) {
      stop("[OR.MSsurvdata] terminal state given both in survstatus and in eventtimes")
    }
  }
  if (!is.null(keep) && nrow(keep) != n) stop("[OR.MSsurvdata] keep must have one row per patient")
  rows <- vector("list", n)
  n.rows <- integer(n)
  for (i in 1:n) {
    # this patient's events, with the terminal event at survtime if survstatus = 1
    times <- eventtimes[i, ]
    entered <- eventnames[!is.na(times)]
    times <- as.numeric(times[!is.na(times)])
    if (!is.null(survstatus) && survstatus[i] == 1) {
      times <- c(times, survtime[i])
      entered <- c(entered, terminalname)
    }
    if (sum(times <= 0) > 0) stop("[OR.MSsurvdata] event times must be positive for id ", id[i])
    if (sum(times > survtime[i]) > 0) stop("[OR.MSsurvdata] event after survtime for id ", id[i])
    if (sum(duplicated(times)) > 0) stop("[OR.MSsurvdata] tied event times for id ", id[i])
    order.times <- order(times)
    times <- times[order.times]
    entered <- entered[order.times]
    # one interval per event, then a censored interval unless the last event is at survtime
    tstop <- times
    event <- entered
    if (length(times) == 0 || times[length(times)] < survtime[i]) {
      tstop <- c(tstop, survtime[i])
      event <- c(event, censorname)
    }
    rows[[i]] <- data.frame(id = id[i], tstart = c(0, tstop[-length(tstop)]),
                            tstop = tstop, event = event)
    n.rows[i] <- length(tstop)
  }
  output <- do.call(rbind, rows)
  states <- unique(c(eventnames, if (!is.null(survstatus)) terminalname))
  output$event <- factor(output$event, levels = c(censorname, states))
  if (!is.null(keep)) output <- cbind(output, keep[rep(1:n, n.rows), , drop = FALSE])
  rownames(output) <- NULL
  return(output)
}
