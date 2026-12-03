#' TabBinaire
#'
#' Description of binary variables
#'
#' A function to describe binary variables with count and percentage (+ binomial confidence interval if supplied).
#' The difference with \code{TabQuali} is that \code{TabBinaire} only displays results for the wanted category supplied.
#'
#' You can also use it to cross it with a categorial variable and perform a comparison test (chisq or fisher test).
#'
#' @param .Data The dataset that contains the variables.
#' @param x The binary variable to describe.
#' @param y The qualitative variable to perform the bivariate description. If unspecified, univariate description.
#' @param Prec Number of decimals for the percentages.
#' @param PMissing Number of decimals of percentage from whole dataset. NULL (default value) if no percent desired.
#' @param NomCateg The value of the category which you want to display in the table.
#' @param NomLabel String giving the name of the class that you want to display in the table.
#' @param Overall TRUE if you want to add the description of the overall database in addition to the bivariate description.
#' @param ConfInter Type of confidence interval (from normal, exact = Clopper-Pearson, and jeffreys = Jeffreys). None if no confidence interval is wanted.
#' If different type of confidence intervals are desired between proportions and paired difference, specify by separating the types with "/".
#' @param ConfLevel Level of confidence for confidence intervals (by default 95%).
#' @param Poids Name of the column of .Data in which the weights are stored. Let NULL for unweighted analysis.
#' @param Test String giving the name of the comparison test performed ("none", "chisq", "fisher", ""binomial").
#' @param SMD Boolean to indicate if you want standardized mean differences. Of note, for weighted analysis, only SMD are available and no test.
#' @param P0 Either length 1 or length 2 numeric vector between 0 and 1 giving the probability(ies) under H0.
#' When 1 proportion is supplied, it is assigned to value NomCateg. If unspecified equal probability to all groups.
#' @param ChifPval Number of decimal for PValue.
#' @param NomCol Vector of strings to name each column of the output. Automatic display if unspecified.
#' @param Langue "fr" for french and "eng" for english. For the display in the table.
#' @param Grapher Boolean if you want to graph the distribution in univariate case.
#' @param Simplif Boolean. If TRUE (default value) the table will be simplified to remove number of missing data if there aren't any.
#' @param Paired NULL if data are not paired/matched, else the name of the pairing variable as character (used only for bivariate analysis).
#'
#' @export
#'
#' @seealso [Description()]
#'
#' @references Fagerland MW, Lydersen S, Laake P. Recommended tests and confidence intervals for paired binomial proportions. Stat Med. 2014 Jul 20;33(16):2850-75. doi: 10.1002/sim.6148.
#'
#' @examples
#' TabBinaire(mtcars, am)
#' TabBinaire(mtcars, am, Test = "binomial")
#' TabBinaire(mtcars, am, vs)
#' TabBinaire(mtcars, am, vs,
#'            NomCateg = "0", NomLabel = "Automatic transmission",
#'            Test = "fisher")
TabBinaire <- function(.Data,
                       x,
                       y = NULL,
                       Prec = 0,
                       PMissing = NULL,
                       NomCateg = NULL,
                       NomLabel = NULL,
                       Overall = TRUE,
                       ConfInter = "none",
                       ConfLevel = .95,
                       Poids = NULL,
                       Test = "none",
                       SMD = FALSE,
                       P0 = NULL,
                       ChifPval = 2,
                       NomCol = NULL,
                       Langue = "eng",
                       Grapher = FALSE,
                       Simplif = FALSE,
                       Paired = NULL) {

  # Interest variables defused so that it is possible to give unquoted arguments
  x <- rlang::enexpr(x)
  VarBinaire <- rlang::eval_tidy(x, data = .Data)
  NbNa <- sum(is.na(VarBinaire))
  y <- rlang::enexpr(y)
  Poids <- rlang::enexpr(Poids)

  # Verifications
  stopifnot(is.logical(Grapher), length(Grapher) == 1, is.logical(Overall), length(Overall) == 1)
  Langue <- VerifArgs(Langue)
  Prec <- VerifArgs(Prec, x)
  NomCateg <- VerifArgs(NomCateg, NomLabel, VarBinaire, x, Binaire = TRUE)
  VarBinaire <- VerifArgs(VarBinaire, NomCateg, x)
  NomLabel <- VerifArgs(NomLabel, VarBinaire, x)
  Poids <- VerifArgs(Poids, x, VarBinaire, .Data, Paired)
  if (!is.null(Paired)) {
    if (grepl("/", ConfInter)) { # ConfInterP for paired difference and ConfInter for proportions in each group
      ConfInterP <- gsub("^.*/(.*)$", "\\1", ConfInter)
      ConfInter <- gsub("^(.*)/.*$", "\\1", ConfInter)
    } else {
      ConfInterP <- ConfInter
    }
  }
  ConfInter <- VerifArgs(ConfInter, Poids, "binaire")
  ConfLevel <- VerifArgs(ConfLevel, x)
  PMissing <- VerifArgs(PMissing)
  ChifPval <- VerifArgs(ChifPval)
  HelperN <- if (all(Poids %in% c(0, 1))) "%i" else "%.2f" # Helper for formatting of N

  if (is.null(y) | Overall) { # Univariate description

    # Store statistics
    X <- sum(VarBinaire * Poids, na.rm = TRUE)
    N <- sum(as.numeric(!is.na(VarBinaire)) * Poids)
    M <- if (is.null(PMissing)) sprintf(HelperN, sum(as.numeric(is.na(VarBinaire)) * Poids)) else sprintf(paste0(HelperN, "(%.", PMissing, "f%%)"), sum(as.numeric(is.na(VarBinaire)) * Poids), 100 * sum(as.numeric(is.na(VarBinaire)) * Poids) / sum(Poids))
    Pourcent <- list(fmt = if (ConfInter == "none") paste0(HelperN, "/", HelperN, " (", Prec, "%%)") else paste0(HelperN, "/", HelperN," (", Prec, "%%[", Prec, ";", Prec, "])"),
                     X,
                     N,
                     100 * X / N)
    if (ConfInter == "normal") {
      Pourcent <- append(Pourcent,
                         lapply(c((1 - ConfLevel) / 2, (1 + ConfLevel) / 2), qnorm,
                                mean = X / N,
                                sd = sqrt(WeightedVar(VarBinaire, Poids, Corr = 0) / N)))
      Pourcent[[5]] <- 100 * max(Pourcent[[5]], 0)
      Pourcent[[6]] <- 100 * min(Pourcent[[6]], 1)
    } else if (ConfInter == "exact") {
      Pourcent <- append(Pourcent, list(
        100 * qbeta((1 - ConfLevel) / 2, X, N - X + 1),
        100 * qbeta((1 + ConfLevel) / 2, X + 1, N - X)))
    } else if (ConfInter == "jeffreys") {
      Pourcent <- append(Pourcent, list(
        100 * qbeta((1 - ConfLevel) / 2, X + .5, N - X + .5),
        100 * qbeta((1 + ConfLevel) / 2, X + .5, N - X + .5)))
    } else if (ConfInter == "bootstrap") {
      withr::with_seed(seed = 121221,
                       code = {
                         ObjBoot <- boot::boot(
                           data = data.frame(VarBinaire = VarBinaire),
                           statistic = PropBinBoot,
                           R = 10000
                         )
                       })
      InterConf <- boot::boot.ci(ObjBoot, conf = ConfLevel, type = "bca")
      Pourcent <- append(Pourcent, list(100 * InterConf$bca[4], 100 * InterConf$bca[5]))
    }
    Pourcent <- do.call("sprintf", Pourcent)
    if (Test != "none" & is.null(y)) {
      P0 <- VerifArgs(P0, VarBinaire, x)
      Test <- VerifTest(Test, "binaire", 1, VarBinaire, y, x, Poids)
      if (Test != "none") {
        NomLabel <- paste0(NomLabel, " (*&pi;~0~=", paste(round(P0, 2), collapse = "/"), "*)")
        Pval <- c(MakeTest(VarBinaire, NULL, if (Test == "ztest") "chisq" else Test, rlang::quo_name(x), rlang::quo_name(y), ChifPval, Mu = P0), "")
      }
    }

    # Table of results
    Tableau <- data.frame(var = NomLabel,
                          eff = c("n, %", ifelse(Langue == "fr", "  Manquants", ifelse(Langue == "eng", "  Missings", "  ..."))),
                          stats = c(Pourcent, M),
                          stringsAsFactors = FALSE)
    if (Test != "none" & is.null(y)) Tableau$pval <- Pval
    if (Grapher) Tableau$graphes <- list(GGBar(VarBinaire, NULL, Poids, Prec), "")
    attr(Tableau, "crossed") <- "univariate"

    # Name of columns
    if (is.null(NomCol)) {
      if (Langue == "fr") {colnames(Tableau) <- if (Grapher) c("Variable", "Label", "Total", if (Test == "none" | !is.null(y)) NULL else "PValue", "Graphes") else c("Variable", "Label", "Total", if (Test == "none" | !is.null(y)) NULL else "PValue")}
      else if (Langue == "eng") {colnames(Tableau) <- if (Grapher) c("Variable", "Label", "Total", if (Test == "none" | !is.null(y)) NULL else "PValue", "Graphs") else c("Variable", "Label", "Total", if (Test == "none" | !is.null(y)) NULL else "PValue")}
    } else {
      if (!Overall) {
        if (length(NomCol) != ncol(Tableau)) stop(paste0("\"", PrintArg("NomCol"), "\" argument isn't of length", ncol(Tableau), "."), call. = FALSE)
        colnames(Tableau) <- NomCol
      } else {
        if (length(NomCol) <= ncol(Tableau)) stop(paste0("\"", PrintArg("NomCol"), "\" argument isn't of sufficient length."), call. = FALSE)
        colnames(Tableau) <- NomCol[seq_len(ncol(Tableau))]
      }
    }

  }

  if (!is.null(y)) { # Crossed description

    VarCroise <- rlang::eval_tidy(y, data = .Data)
    VarBinaire <- VarBinaire[!is.na(VarCroise)]
    if (!Overall) NbNa <- sum(is.na(VarBinaire))
    Poids <- Poids[!is.na(VarCroise)]
    VarCroise <- VarCroise[!is.na(VarCroise)]
    if (!is.factor(VarCroise)) VarCroise <- factor(VarCroise, levels = sort(unique(VarCroise)))
    NClasses <- length(unique(VarCroise))
    Paired <- VerifArgs(Paired, .Data, NClasses, x)

    # Verifications on statistical test
    if (!is.null(Paired) & NClasses != 2) stop(paste0("For variable ", PrintVar(rlang::quo_name(x)), ", there is not 2 groups so paired analysis is not possible."), call. = FALSE)
    Test <- VerifTest(Test, "binaire", NClasses, VarBinaire, y, x, Poids, !is.null(Paired))
    if (!is.null(Paired)) ConfInterP <- VerifArgs(ConfInterP, Poids, "binaire")

    # Statistics
    X <- tapply(VarBinaire * Poids, VarCroise, sum, na.rm = TRUE)
    N <- tapply(as.numeric(!is.na(VarBinaire)) * Poids, VarCroise, sum)
    M <- if (is.null(PMissing)) {
      tapply(as.numeric(is.na(VarBinaire)) * Poids, VarCroise, \(x) sprintf(HelperN, sum(x)))
    } else {
      TempNum <- tapply(as.numeric(is.na(VarBinaire)) * Poids, VarCroise, sum, na.rm = TRUE)
      TempDenom <- tapply(Poids, VarCroise, sum, na.rm = TRUE)
      sprintf(paste0(HelperN, "(%.", PMissing, "f%%)"), TempNum, 100 * TempNum / TempDenom)
    }
    Pourcent <- list(fmt = if (ConfInter == "none") paste0(HelperN, "/", HelperN, " (", Prec, "%%)") else paste0(HelperN, "/", HelperN, " (", Prec, "%%[", Prec, ";", Prec, "])"),
                     X,
                     N,
                     100 * X / N)

    if (ConfInter == "normal") {
      StdErr <- as.numeric(by(data.frame(VarBinaire, Poids), VarCroise,
                              \(x) sqrt(WeightedVar(x$VarBinaire, x$Poids, Corr = 0) / sum(as.numeric(!is.na(x$VarBinaire)) * x$Poids))))
      Pourcent <- append(Pourcent,
                         lapply(c((1 - ConfLevel) / 2, (1 + ConfLevel) / 2), qnorm,
                                mean = X / N,
                                sd = StdErr))
      Pourcent[[5]] <- 100 * pmax(Pourcent[[5]], 0)
      Pourcent[[6]] <- 100 * pmin(Pourcent[[6]], 1)
    } else if (ConfInter == "exact") {
      Pourcent <- append(Pourcent, list(
        100 * qbeta((1 - ConfLevel) / 2, X, N - X + 1),
        100 * qbeta((1 + ConfLevel) / 2, X + 1, N - X)))
    } else if (ConfInter == "jeffreys") {
      Pourcent <- append(Pourcent, list(
        100 * qbeta((1 - ConfLevel) / 2, X + .5, N - X + .5),
        100 * qbeta((1 + ConfLevel) / 2, X + .5, N - X + .5)))
    } else if (ConfInter == "bootstrap") {
      withr::with_seed(seed = 121221,
                       code = {
                         ObjBoot <- boot::boot(
                           data = data.frame(VarBinaire = VarBinaire, VarCroise = VarCroise),
                           statistic = PropBinBivBoot,
                           strata = VarCroise,
                           R = 10000
                         )
                       })
      ConfHigh <- ConfLow <- numeric(length(levels(VarCroise)))
      for (i in seq_along(levels(VarCroise))) {
        InterConf <- boot::boot.ci(ObjBoot, index = i, conf = ConfLevel, type = "bca")
        ConfLow[i] <- InterConf$bca[4]
        ConfHigh[i] <- InterConf$bca[5]
      }
      Pourcent <- append(Pourcent, list(100 * ConfLow, 100 * ConfHigh))
    }
    Pourcent <- do.call("sprintf", Pourcent)
    if (Test != "none") Pval <- c(MakeTest(VarBinaire, VarCroise, if (Test == "ztest" & is.null(Paired)) "chisq" else Test, rlang::quo_name(x), rlang::quo_name(y), ChifPval, Apparie = !is.null(Paired), IdPairs = Paired),
                                  "", if (!is.null(Paired) && ConfInterP != "none") "" else NULL)
    if (SMD) {
      if (NClasses != 2) {
        stop(paste0("For variable \"", PrintVar(rlang::quo_name(x)), "\", there aren't 2 groups and thus pairwise SMDs aren't yet supported. Please set argument \"", PrintArg("SMD"), "\" to FALSE."), call. = FALSE)
      } else {
        LabelsCroisement <- names(table(VarCroise))
        VarTemp <- factor(VarBinaire, levels = c(0, 1))
        TempSmd <- SmdProp(VarTemp[VarCroise == LabelsCroisement[1]], Poids[VarCroise == LabelsCroisement[1]],
                           VarTemp[VarCroise == LabelsCroisement[2]], Poids[VarCroise == LabelsCroisement[2]])
        DMS <- c(FormatPval(TempSmd, ChifPval), "")
      }
    }

    # Adding paired proportions difference if needed
    if (!is.null(Paired) && ConfInterP != "none") {
      ProcessedData <- ProcessPairedQuanti(VarBinaire, VarCroise, Paired, .Data, rlang::quo_name(x))
      if (ConfInterP == "normal") {
        Difference <- ProcessedData[[1]] - ProcessedData[[2]]
        N <- sum(!is.na(Difference))
        MoyD <- mean(Difference, na.rm = TRUE)
        SdD <- sqrt(var(Difference, na.rm = TRUE))
        if (N < 30)
          warning(Attention(paste0("Less than 30 observations, ensure that assumptions are checked for variable \"", PrintVar(rlang::quo_name(x)), "\".")), immediate. = TRUE, call. = FALSE)
        IntervalleConfiance <- MoyD + qnorm(c((1 - ConfLevel) / 2, (1 + ConfLevel) / 2)) * SdD / sqrt(N)
        IntervalleConfiance[1] <- max(IntervalleConfiance[1], -1)
        IntervalleConfiance[2] <- min(IntervalleConfiance[2], 1)
        IntervalleConfiance <- sprintf(paste0("N=%i, %.3f [%.3f;%.3f]"), N, MoyD, IntervalleConfiance[1], IntervalleConfiance[2])
      } else if (ConfInterP == "newcombe") {
        IntervalleConfiance <- MoverWilsonCI(table(factor(ProcessedData[[1]], levels = c(0, 1)), factor(ProcessedData[[2]], levels = c(0, 1))), 1 - ConfLevel)
        IntervalleConfiance <- sprintf(paste0("N=%i, %.3f [%.3f;%.3f]"), IntervalleConfiance[1], IntervalleConfiance[2], IntervalleConfiance[3], IntervalleConfiance[4])
      } else if (ConfInterP == "bootstrap") {
        Difference <- ProcessedData[[1]] - ProcessedData[[2]]
        Difference <- Difference[!is.na(Difference)]
        withr::with_seed(seed = 121221,
                         code = {
                           ObjBoot <- boot::boot(
                             data = data.frame(VarBinaire = Difference),
                             statistic = PropBinBoot,
                             R = 10000
                           )
                         })
        InterConf <- boot::boot.ci(ObjBoot, conf = ConfLevel, type = "bca")
        IntervalleConfiance <- sprintf(paste0("N=%i, %.3f [%.3f;%.3f]"), length(Difference), InterConf$t0, InterConf$bca[4], InterConf$bca[5])
      }
    }

    # Table of results
    Tableau2 <- data.frame(var = NomLabel,
                           eff = c("n, %", ifelse(Langue == "fr", "  Manquants", ifelse(Langue == "eng", "  Missings", "  ...")),
                                   if (!is.null(Paired) && ConfInterP != "none") ifelse(Langue == "fr", paste0("  Différence de proportion, IC", round(100 * ConfLevel), "%"),
                                                                                        paste0("  Proportion difference, CI", round(100 * ConfLevel), "%")) else NULL),
                           stringsAsFactors = FALSE)
    Tableau2 <- cbind(Tableau2, matrix(c(Pourcent, M, if (!is.null(Paired) && ConfInterP != "none") c(IntervalleConfiance, "") else NULL),
                                       nrow = if (!is.null(Paired) && ConfInterP != "none") 3 else 2, byrow = TRUE))
    Tableau <- rbind(Tableau,
                     c(NomLabel,
                       ifelse(Langue == "fr", paste0("  Différence de proportion, IC", round(100 * ConfLevel), "%"), paste0("  Proportion difference, CI", round(100 * ConfLevel), "%")),
                       ""))
    if (Test != "none") Tableau2$pval <- Pval
    if (Grapher) message(Information("Graphs aren't supported in multivariate description."))
    # Tableau$graphes <- list(GGBar(VarBinaire, VarCroise, Prec), "")
    # Not that informative to have graphics when multivariate description. I let it only for univariate description
    if (SMD) Tableau2$smd <- DMS

    # Names of columns
    if (is.null(NomCol)) {
      if (Langue == "fr") {
        colnames(Tableau2) <- c("Variable", "Label",
                                paste0(rlang::quo_name(y), "=", unique(VarCroise)),
                                if (Test == "none") NULL else "PValue",
                                if (SMD) "SMD" else NULL)
      } else {
        colnames(Tableau2) <- c("Variable", "Label",
                                paste0(rlang::quo_name(y), "=", unique(VarCroise)),
                                if (Test == "none") NULL else "PValue",
                                if (SMD) "SMD" else NULL)
      }
    } else {
      if (!Overall) {
        if (length(NomCol) != ncol(Tableau2)) stop(paste0("\"", PrintArg("NomCol"), "\" argument isn't of length", ncol(Tableau2), "."), call. = FALSE)
        colnames(Tableau2) <- NomCol
      } else {
        if (length(NomCol) != (ncol(Tableau2) + 1)) stop(paste0("\"", PrintArg("NomCol"), "\" argument isn't of length", ncol(Tableau2) + 1, "."), call. = FALSE)
        colnames(Tableau2) <- NomCol[-3]
      }
    }

    # Merging with overall table if present
    if (Overall) {
      Tableau <- merge(Tableau, Tableau2, by = names(Tableau)[1:2], sort = FALSE)
    } else {
      Tableau <- Tableau2
    }
    attr(Tableau, "crossed") <- "multivariate"
    if (SMD) attr(Tableau, "standardized_mean_difference") <- TempSmd

  }

  if (Simplif && NbNa == 0) {
    if (!is.null(y) & !is.null(Paired) && ConfInterP != "none") {
      Tableau <- Tableau[-(nrow(Tableau) - 1), ]
    } else {
      Tableau <- Tableau[- nrow(Tableau), ]
    }
  }

  class(Tableau) <- c("tab_description", class(Tableau))
  attr(Tableau, "Grapher") <- Grapher & (is.null(y) | Overall)
  attr(Tableau, "Comparer") <- Test != "none"
  attr(Tableau, "Overall") <- Overall
  return(Tableau)

}


#' @rdname TabBinaire
#' @importFrom rlang !!
NoMessTabBinaire <- function(.Data,
                             x,
                             y = NULL,
                             Prec = 0,
                             PMissing = NULL,
                             NomCateg = NULL,
                             NomLabel = NULL,
                             ConfInter = c("none", "normal", "exact", "jeffreys"),
                             ConfLevel = .95,
                             Overall = TRUE,
                             Poids = NULL,
                             Test = "none",
                             SMD = FALSE,
                             P0 = NULL,
                             ChifPval = 2,
                             NomCol = NULL,
                             Langue = "eng",
                             Grapher = FALSE,
                             Simplif = FALSE,
                             Paired = NULL) {

  x <- rlang::enexpr(x)
  y <- rlang::enexpr(y)
  Poids <- rlang::enexpr(Poids)
  suppressMessages(Tableau <- TabBinaire(.Data = .Data,
                                         x = !!x,
                                         y = !!y,
                                         Prec = Prec,
                                         PMissing = PMissing,
                                         NomCateg = NomCateg,
                                         NomLabel = NomLabel,
                                         ConfInter = ConfInter,
                                         ConfLevel = ConfLevel,
                                         Overall = Overall,
                                         Poids = !!Poids,
                                         Test = Test,
                                         SMD = SMD,
                                         P0 = P0,
                                         ChifPval = ChifPval,
                                         NomCol = NomCol,
                                         Langue = Langue,
                                         Grapher = Grapher,
                                         Simplif = Simplif,
                                         Paired = Paired))
  return(Tableau)

}


#' @rdname TabBinaire
#' @importFrom rlang !!
SilentTabBinaire <- function(.Data,
                             x,
                             y = NULL,
                             Prec = 0,
                             PMissing = NULL,
                             NomCateg = NULL,
                             NomLabel = NULL,
                             ConfInter = c("none", "normal", "exact", "jeffreys"),
                             ConfLevel = .95,
                             Overall = TRUE,
                             Poids = NULL,
                             Test = "none",
                             SMD = FALSE,
                             P0 = NULL,
                             ChifPval = 2,
                             NomCol = NULL,
                             Langue = "eng",
                             Grapher = FALSE,
                             Simplif = FALSE,
                             Paired = NULL) {

  x <- rlang::enexpr(x)
  y <- rlang::enexpr(y)
  Poids <- rlang::enexpr(Poids)
  suppressMessages(suppressWarnings(Tableau <- TabBinaire(.Data = .Data,
                                                          x = !!x,
                                                          y = !!y,
                                                          Prec = Prec,
                                                          PMissing = PMissing,
                                                          NomCateg = NomCateg,
                                                          NomLabel = NomLabel,
                                                          ConfInter = ConfInter,
                                                          ConfLevel = ConfLevel,
                                                          Overall = Overall,
                                                          Poids = !!Poids,
                                                          Test = Test,
                                                          SMD = SMD,
                                                          P0 = P0,
                                                          ChifPval = ChifPval,
                                                          NomCol = NomCol,
                                                          Langue = Langue,
                                                          Grapher = Grapher,
                                                          Simplif = Simplif,
                                                          Paired = Paired)))
  return(Tableau)

}

