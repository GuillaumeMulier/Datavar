#' TabQuali
#'
#' Description of categorical variables
#'
#' A function to describe categorical variables with count and percentage (+ binomial confidence interval if supplied).
#' The difference with \code{TabBinaire} is that all categories are displayed.
#'
#' You can also use it to cross it with a categorical variable and perform a comparison test (chisq test, fisher test).
#'
#' @param .Data The dataset that contains the variables.
#' @param x The categorical variable to describe. Should be the name without "".
#' @param y The qualitative variable to perform the bivariate description. Should be the name without "". If unspecified, univariate description.
#' @param Prec Number of decimals for the percentages.
#' @param PMissing Number of decimals of percentage from whole dataset. NULL (default value) if no percent desired.
#' @param NomVariable The Name of the variable you want to display. If not supplied, the name of the variable in data is used.
#' @param Overall TRUE if you want to add the description of the overall database in addition to the bivariate description.
#' @param ConfInter Type of confidence interval (from normal, exact = Clopper-Pearson, and jeffreys = Jeffreys). None if no confidence interval is wanted.
#' If different type of confidence intervals are desired between proportions and paired difference, specify by separating the types with "/".
#' @param ConfLevel Level of confidence for confidence intervals (by default 95%).
#' @param Poids Name of the column of .Data in which the weights are stored. Let NULL for unweighted analysis.
#' @param Test String giving the name of the comparison test performed ("none", "chisq", "fisher", "multinomial").
#' @param SMD Boolean to indicate if you want standardized mean differences. Of note, for weighted analysis, only SMD are available and no test.
#' @param P0 Numeric vector of length the number of categories in x between 0 and 1 giving the probability(ies) under H0. If unspecified equal probability to all groups.
#' @param ChifPval Number of decimals for the Pvalue if test is performed.
#' @param NomCol Vector of strings to name each column of the output. Automatic display if unspecified.
#' @param Langue "fr" for french and "eng" for english. For the display in the table.
#' @param Ordonnee If FALSE, displays the classes of x in decreasing count order. If TRUE, displays in the original order.
#' @param Grapher Boolean if you want to graph the distribution in univariate case.
#' @param Simplif Not usefull, if TRUE will delete unused column 'Pvalue'.
#' @param Paired NULL if data are not paired/matched, else the name of the pairing variable as character (used only for bivariate analysis).
#'
#' @details
#' The standardized mean differences are computed accordingly to Yang and Dalton (2012).
#'
#' @export
#'
#' @encoding UTF-8
#'
#' @seealso [Description()]
#'
#' @references
#' Yang, D., & Dalton, J. E. (2012, April). A unified approach to measuring the effect size between two groups using SAS. In SAS global forum (Vol. 335, pp. 1-6).
#' Fagerland MW, Lydersen S, Laake P (2017) Statistical Analysis of Contingency Tables. Chapman & Hall/CRC, Boca Raton, FL
#'
#' @examples
#' TabQuali(mtcars, cyl)
#' TabQuali(mtcars, cyl, Test = "multinomial")
#' TabQuali(mtcars, cyl, am)
#' TabQuali(mtcars, cyl, am,
#'          NomVariable = "Number of cylinders",
#'          Test = "chisq", ChifPval = 3)
TabQuali <- function(.Data,
                     x,
                     y = NULL,
                     Prec = 0,
                     PMissing = NULL,
                     NomVariable = NULL,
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
                     Ordonnee = FALSE,
                     Grapher = FALSE,
                     Simplif = TRUE,
                     Paired = NULL) {

  # Interest variables defused so that it is possible to give unquoted arguments
  x <- rlang::enexpr(x)
  VarQuali <- rlang::eval_tidy(x, data = .Data)
  NbNa <- sum(is.na(VarQuali))
  y <- rlang::enexpr(y)
  Poids <- rlang::enexpr(Poids)

  # Verifications
  stopifnot(is.logical(Ordonnee), length(Ordonnee) == 1, is.logical(Grapher), length(Grapher) == 1, is.logical(Overall), length(Overall) == 1)
  Langue <- VerifArgs(Langue)
  Prec <- VerifArgs(Prec, x)
  VarQuali <- VerifArgs(VarQuali, Ordonnee, x)
  Poids <- VerifArgs(Poids, x, VarQuali, .Data, Paired)
  if (!is.null(Paired)) {
    if (grepl("/", ConfInter)) { # ConfInterP for paired difference and ConfInter for proportions in each group
      ConfInterP <- gsub("^.*/(.*)$", "\\1", ConfInter)
      ConfInter <- gsub("^(.*)/.*$", "\\1", ConfInter)
    } else {
      ConfInterP <- ConfInter
    }
  }
  ConfInter <- VerifArgs(ConfInter, Poids, "quali")
  ConfLevel <- VerifArgs(ConfLevel, x)
  NomVariable <- VerifArgs(NomVariable, x)
  PMissing <- VerifArgs(PMissing)
  HelperN <- if (all(Poids %in% c(0, 1))) "%i" else "%.2f" # Helper for formatting of N
  ChifPval <- VerifArgs(ChifPval)

  if (is.null(y) | Overall) { # Univariate description

    # Store statistics
    X <- tapply(Poids, VarQuali, sum, na.rm = TRUE)
    X[is.na(X)] <- 0
    N <- sum(X)
    M <- if (is.null(PMissing)) sprintf(HelperN, sum(as.numeric(is.na(VarQuali)) * Poids)) else sprintf(paste0(HelperN, "(%.", PMissing, "f%%)"), sum(as.numeric(is.na(VarQuali)) * Poids), 100 * sum(as.numeric(is.na(VarQuali)) * Poids) / sum(Poids))
    Pourcent <- list(fmt = if (ConfInter == "none") paste0(HelperN, "/", HelperN, " (", Prec, "%%)") else paste0(HelperN, "/", HelperN, " (", Prec, "%%[", Prec, ";", Prec, "])"),
                     X,
                     N,
                     100 * X / N)
    if (ConfInter == "normal") {
      Pourcent <- append(Pourcent,
                         list(qnorm((1 - ConfLevel) / 2,
                                    mean = X / N,
                                    sd = purrr::map_dbl(names(X), ~ sqrt(WeightedVar(VarQuali == .x, Poids, Corr = 0) / N)))))
      Pourcent <- append(Pourcent,
                         list(qnorm((1 + ConfLevel) / 2,
                                    mean = X / N,
                                    sd = purrr::map_dbl(names(X), ~ sqrt(WeightedVar(VarQuali == .x, Poids, Corr = 0) / N)))))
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
                           data = data.frame(VarQuali = VarQuali),
                           statistic = PropQualiBoot,
                           .labs = names(X),
                           R = 10000
                         )
                       })
      ConfHigh <- ConfLow <- numeric(length(names(X)))
      for (i in seq_along(names(X))) {
        InterConf <- boot::boot.ci(ObjBoot, index = i, conf = ConfLevel, type = "bca")
        ConfLow[i] <- InterConf$bca[4]
        ConfHigh[i] <- InterConf$bca[5]
      }
      Pourcent <- append(Pourcent, list(100 * ConfLow, 100 * ConfHigh))
    }
    Pourcent <- do.call("sprintf", Pourcent)
    if (Test != "none" & is.null(y)) {
      P0 <- VerifArgs(P0, VarQuali, x)
      Test <- VerifTest(Test, "quali", 1, VarQuali, y, x, Poids)
      if (Test != "none") {
        NomVariable <- paste0(NomVariable, " (n, %) [*&pi;~0~=", paste(round(P0, 2), collapse = "/"), "*]")
        Pval <- c(MakeTest(VarQuali, NULL, if (Test == "ztest") "chisq" else Test, rlang::quo_name(x), rlang::quo_name(y), ChifPval, Mu = P0), rep("", nlevels(VarQuali)))
      }
    } else {
      NomVariable <- paste0(NomVariable, " (n, %)")
    }

    # Table of results
    Tableau <- data.frame(var = NomVariable,
                          eff = c(paste0("  ", levels(VarQuali)),
                                  ifelse(Langue == "fr", "    Manquants", ifelse(Langue == "eng", "    Missings", "    ..."))),
                          stats = c(Pourcent, M),
                          stringsAsFactors = FALSE)
    if (Test != "none" & is.null(y)) Tableau$pval <- Pval
    if (Grapher) Tableau$graphes <- c(lapply(levels(VarQuali), \(x) GGBar(as.numeric(VarQuali == x), NULL, Poids, Prec)), "")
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

  if (!is.null(y)) { # Multivariate description

    VarCroise <- rlang::eval_tidy(y, data = .Data)
    VarQuali <- VarQuali[!is.na(VarCroise)]
    if (!Overall) NbNa <- sum(is.na(VarQuali))
    Poids <- Poids[!is.na(VarCroise)]
    VarCroise <- VarCroise[!is.na(VarCroise)]
    if (!is.factor(VarCroise)) VarCroise <- factor(VarCroise, levels = sort(unique(VarCroise)))
    NClasses <- length(unique(VarCroise))

    # Verifications on statistical test
    if (!is.null(Paired) & NClasses != 2) stop(paste0("For variable ", PrintVar(rlang::quo_name(x)), ", there is not 2 groups so paired analysis is not possible."), call. = FALSE)
    Test <- VerifTest(Test, "quali", NClasses, VarQuanti, y, x, Poids, !is.null(Paired))
    if (!is.null(Paired)) ConfInterP <- VerifArgs(ConfInterP, Poids, "quali")

    # Statistics
    X <- dplyr::count(data.frame(VarQuali, VarCroise, Poids), VarQuali, VarCroise, wt = Poids, name = "Freq") |>
      tidyr::complete(VarQuali, VarCroise, fill = list(Freq = 0)) |>
      as.data.frame() |>
      dplyr::filter(!is.na(VarQuali))
    N <- tapply(Poids * as.numeric(!is.na(VarQuali)), VarCroise, sum, na.rm = TRUE)
    M <- if (is.null(PMissing)) {
      sprintf(HelperN, tapply(Poids * as.numeric(is.na(VarQuali)), VarCroise, sum, na.rm = TRUE))
    } else {
      TempNum <- tapply(as.numeric(is.na(VarQuali)) * Poids, VarCroise, sum, na.rm = TRUE)
      TempDenom <- tapply(Poids, VarCroise, sum, na.rm = TRUE)
      sprintf(paste0(HelperN, "(%.", PMissing, "f%%)"), TempNum, 100 * TempNum / TempDenom)
    }
    PourcentsCrois <- purrr::pmap_dfc(
      list(.X = split(X, X$VarCroise),
           .N = N,
           .M = M),
      \(.X, .N, .M) {
        VarTempQ <- VarQuali[VarCroise == .X$VarCroise[1]]
        VarTempP <- Poids[VarCroise == .X$VarCroise[1]]
        Pourcent <- list(fmt = if (ConfInter == "none") paste0(HelperN, "/", HelperN, " (", Prec, "%%)") else paste0(HelperN, "/", HelperN, " (", Prec, "%%[", Prec, ";", Prec, "])"),
                         .X$Freq,
                         .N,
                         100 * .X$Freq / .N)
        if (ConfInter == "normal") {
          Pourcent <- append(Pourcent,
                             list(qnorm((1 - ConfLevel) / 2,
                                        mean = .X$Freq / .N,
                                        sd = purrr::map_dbl(.X$VarQuali, ~ sqrt(WeightedVar(VarTempQ == .x, VarTempP, Corr = 0) / .N)))))
          Pourcent <- append(Pourcent,
                             list(qnorm((1 + ConfLevel) / 2,
                                        mean = .X$Freq / .N,
                                        sd = purrr::map_dbl(.X$VarQuali, ~ sqrt(WeightedVar(VarTempQ == .x, VarTempP, Corr = 0) / .N)))))
          Pourcent[[5]] <- 100 * pmax(Pourcent[[5]], 0)
          Pourcent[[6]] <- 100 * pmin(Pourcent[[6]], 1)
        } else if (ConfInter == "exact") {
          Pourcent <- append(Pourcent, list(
            100 * qbeta((1 - ConfLevel) / 2, .X$Freq, .N - .X$Freq + 1),
            100 * qbeta((1 + ConfLevel) / 2, .X$Freq + 1, .N - .X$Freq)))
        } else if (ConfInter == "jeffreys") {
          Pourcent <- append(Pourcent, list(
            100 * qbeta((1 - ConfLevel) / 2, .X$Freq + .5, .N - .X$Freq + .5),
            100 * qbeta((1 + ConfLevel) / 2, .X$Freq + .5, .N - .X$Freq + .5)))
        } else if (ConfInter == "bootstrap") {
          withr::with_seed(seed = 121221,
                           code = {
                             ObjBoot <- boot::boot(
                               data = data.frame(VarQuali = VarTempQ),
                               statistic = PropQualiBoot,
                               .labs = .X$VarQuali,
                               R = 10000
                             )
                           })
          ConfHigh <- ConfLow <- numeric(length(.X$VarQuali))
          for (i in seq_along(.X$VarQuali)) {
            InterConf <- boot::boot.ci(ObjBoot, index = i, conf = ConfLevel, type = "bca")
            ConfLow[i] <- InterConf$bca[4]
            ConfHigh[i] <- InterConf$bca[5]
          }
          Pourcent <- append(Pourcent, list(100 * ConfLow, 100 * ConfHigh))
        }
        Pourcent <- do.call("sprintf", Pourcent)

        Pourcent <- c(Pourcent, .M)
        return(Pourcent)
      }
    )

    # Add marginal differences if needed
    if (!is.null(Paired) && ConfInterP != "none") {
      ProcessedData <- ProcessPairedQuali(VarQuali, VarCroise, Paired, .Data, rlang::quo_name(x))
      TableauContingence <- table(ProcessedData[[1]], ProcessedData[[2]])
      NbCateg <- ncol(TableauContingence)
      Nip <- rowSums(TableauContingence)
      Npi <- colSums(TableauContingence)
      NTot <- sum(TableauContingence)
      DeltaMarg <- (Nip - Npi) / NTot # Marginal differences
      if (ConfInterP == "bonferroni-type") { # Bonferroni like confidence intervals
        ValeurCrit <- qchisq(1 - (1 - ConfLevel) / NbCateg, 1)
        # Constants for quadratic equation
        A <- 1 + ValeurCrit / NTot
        B <- -2 * DeltaMarg
        C <- DeltaMarg ** 2 - ValeurCrit * (Nip + Npi - 2 * diag(TableauContingence)) / NTot ** 2
        L <- rep(-1, NbCateg)
        U <- rep(1, NbCateg)
        L[(B ** 2 - 4 * A * C) > 0] <- ((-B - sqrt(B ** 2 - 4 * A * C)) / (2 * A))[(B ** 2 - 4 * A * C) > 0]
        U[(B ** 2 - 4 * A * C) > 0] <- ((-B + sqrt(B ** 2 - 4 * A * C)) / (2 * A))[(B ** 2 - 4 * A * C) > 0]
        IntervalleConfiance <- sprintf("%.3f [%.3f;%.3f]", DeltaMarg, L, U)
        PourcentsCrois <- do.call("rbind", lapply(seq_len(nrow(PourcentsCrois) - 1), \(x) rbind(PourcentsCrois[x, ], c(IntervalleConfiance[x], "")))) |>
          rbind(PourcentsCrois[nrow(PourcentsCrois), ])
      } else if (ConfInterP == "scheffe-type") {
        ValeurCrit <- qchisq(ConfLevel, NbCateg - 1)
        # Constants for quadratic equation
        A <- 1 + ValeurCrit / NTot
        B <- -2 * DeltaMarg
        C <- DeltaMarg ** 2 - ValeurCrit * (Nip + Npi - 2 * diag(TableauContingence)) / NTot ** 2
        L <- rep(-1, NbCateg)
        U <- rep(1, NbCateg)
        L[(B ** 2 - 4 * A * C) > 0] <- ((-B - sqrt(B ** 2 - 4 * A * C)) / (2 * A))[(B ** 2 - 4 * A * C) > 0]
        U[(B ** 2 - 4 * A * C) > 0] <- ((-B + sqrt(B ** 2 - 4 * A * C)) / (2 * A))[(B ** 2 - 4 * A * C) > 0]
        IntervalleConfiance <- sprintf("%.3f [%.3f;%.3f]", DeltaMarg, L, U)
        PourcentsCrois <- do.call("rbind", lapply(seq_len(nrow(PourcentsCrois) - 1), \(x) rbind(PourcentsCrois[x, ], c(IntervalleConfiance[x], "")))) |>
          rbind(PourcentsCrois[nrow(PourcentsCrois), ])
      } else if (ConfInterP == "bootstrap") {
        withr::with_seed(seed = 121221,
                         code = {
                           ObjBoot <- boot::boot(
                             data = data.frame(grp1 = ProcessedData[[1]], grp2 = ProcessedData[[2]]),
                             statistic = PropQualiPaireBoot,
                             R = 10000
                           )
                         })
        ConfHigh <- ConfLow <- numeric(NClasses)
        for (i in seq_len(NClasses)) {
          InterConf <- boot::boot.ci(ObjBoot, index = i, conf = ConfLevel, type = "bca")
          ConfLow[i] <- InterConf$bca[4]
          ConfHigh[i] <- InterConf$bca[5]
        }
        IntervalleConfiance <- sprintf("%.3f [%.3f;%.3f]", DeltaMarg, ConfLow, ConfHigh)
        PourcentsCrois <- do.call("rbind", lapply(seq_len(nrow(PourcentsCrois) - 1), \(x) rbind(PourcentsCrois[x, ], c(IntervalleConfiance[x], "")))) |>
          rbind(PourcentsCrois[nrow(PourcentsCrois), ])
      }
    }

    if (Test != "none") Pval <- c(MakeTest(VarQuali, VarCroise, Test, rlang::quo_name(x), rlang::quo_name(y), ChifPval, Apparie = !is.null(Paired), IdPairs = Paired), rep("", nrow(PourcentsCrois) - 1))
    if (SMD) {
      if (NClasses != 2) {
        stop(paste0("For variable \"", PrintVar(rlang::quo_name(x)), "\", there aren't 2 groups and thus pairwise SMDs aren't yet supported. Please set argument \"", PrintArg("SMD"), "\" to FALSE."), call. = FALSE)
      } else {
        LabelsCroisement <- names(table(VarCroise))
        TempSmd <- SmdProp(VarQuali[VarCroise == LabelsCroisement[1]], Poids[VarCroise == LabelsCroisement[1]],
                           VarQuali[VarCroise == LabelsCroisement[2]], Poids[VarCroise == LabelsCroisement[2]])
        DMS <- c(FormatPval(TempSmd, ChifPval), rep("", nrow(PourcentsCrois) - 1))
      }
    }

    # Table of results
    Labelliseur <- paste0("  ", levels(VarQuali))
    if (!is.null(Paired) && ConfInterP != "none") {
      ComblerTrou <- if (Langue == "fr") paste0("  Différence marginale, IC", round(100 * ConfLevel), "%") else paste0("  Marginal difference, CI", round(100 * ConfLevel), "%")
      Labelliseur <- unlist(lapply(seq_along(Labelliseur), \(x) c(Labelliseur[x], ComblerTrou)))
    }
    Tableau2 <- data.frame(var = if (Overall) NomVariable else paste0(NomVariable, " (n, %)"),
                           eff = c(Labelliseur,
                                   ifelse(Langue == "fr", "    Manquants", ifelse(Langue == "eng", "    Missings", "    ..."))),
                           stringsAsFactors = FALSE)
    Tableau2 <- cbind(Tableau2, as.matrix(PourcentsCrois))
    if (Test != "none") Tableau2$pval <- Pval
    if (SMD) Tableau2$smd <- DMS
    attr(Tableau2, "crossed") <- "multivariate"
    if (Grapher) message(Information("Graphs aren't supported in multivariate description."))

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
      if (!is.null(Paired) && ConfInterP != "none") {
        AddLigne <- 0
        for (i in seq_len(nrow(Tableau))) {
          if (Tableau[i + AddLigne, 2] != Tableau2[i + AddLigne, 2]) {
            Tableau <- rbind(Tableau[seq_len(i + AddLigne) - 1, ],
                             c(Tableau2[i + AddLigne, 1], Tableau2[i + AddLigne, 2], rep("", ncol(Tableau) - 2)),
                             Tableau[seq(i + AddLigne, nrow(Tableau)), ])
            AddLigne <- AddLigne + 1
          }
        }
      }
      # A little tricky and dirty, but adding lines in Tableau and performing the join with multiple rows with same values
      Tableau[, 1] <- paste0(Tableau[, 1], "&&", seq_len(nrow(Tableau)))
      Tableau2[, 1] <- paste0(Tableau2[, 1], "&&", seq_len(nrow(Tableau2)))
      Tableau <- merge(Tableau, Tableau2, by = names(Tableau)[1:2], sort = FALSE)
      Tableau[, 1] <- gsub("&&\\d+$", "", Tableau[, 1])
    } else {
      Tableau <- Tableau2
    }
    attr(Tableau, "crossed") <- "multivariate"
    if (SMD) attr(Tableau, "standardized_mean_difference") <- TempSmd

  }

  if (Simplif && NbNa == 0) Tableau <- Tableau[- nrow(Tableau), ]

  class(Tableau) <- c("tab_description", class(Tableau))
  attr(Tableau, "Grapher") <- Grapher & (is.null(y) | Overall)
  attr(Tableau, "Comparer") <- Test != "none"
  attr(Tableau, "Overall") <- Overall
  return(Tableau)

}


#' @rdname TabQuali
#' @importFrom rlang !!
NoMessTabQuali <- function(.Data,
                           x,
                           y = NULL,
                           Prec = 0,
                           PMissing = NULL,
                           NomVariable = NULL,
                           Overall = TRUE,
                           ConfInter = c("none", "normal", "exact", "jeffreys"),
                           ConfLevel = .95,
                           Poids = NULL,
                           Test = "none",
                           SMD = FALSE,
                           P0 = NULL,
                           ChifPval = 2,
                           NomCol = NULL,
                           Langue = "eng",
                           Ordonnee = FALSE,
                           Grapher = FALSE,
                           Simplif = TRUE,
                           Paired = NULL) {

  x <- rlang::enexpr(x)
  y <- rlang::enexpr(y)
  Poids <- rlang::enexpr(Poids)
  suppressMessages(Tableau <- TabQuali(.Data = .Data,
                                       x = !!x,
                                       y = !!y,
                                       Prec = Prec,
                                       PMissing = PMissing,
                                       NomVariable = NomVariable,
                                       Overall = Overall,
                                       ConfInter = ConfInter,
                                       ConfLevel = ConfLevel,
                                       Poids = !!Poids,
                                       Test = Test,
                                       SMD = SMD,
                                       P0 = P0,
                                       ChifPval = ChifPval,
                                       NomCol = NomCol,
                                       Langue = Langue,
                                       Ordonnee = Ordonnee,
                                       Grapher = Grapher,
                                       Simplif = Simplif,
                                       Paired = Paired))
  return(Tableau)

}


#' @rdname TabQuali
#' @importFrom rlang !!
SilentTabQuali <- function(.Data,
                           x,
                           y = NULL,
                           Prec = 0,
                           PMissing = NULL,
                           NomVariable = NULL,
                           Overall = TRUE,
                           ConfInter = c("none", "normal", "exact", "jeffreys"),
                           ConfLevel = .95,
                           Poids = NULL,
                           Test = "none",
                           SMD = FALSE,
                           P0 = NULL,
                           ChifPval = 2,
                           NomCol = NULL,
                           Langue = "eng",
                           Ordonnee = FALSE,
                           Grapher = FALSE,
                           Simplif = TRUE,
                           Paired = NULL) {

  x <- rlang::enexpr(x)
  y <- rlang::enexpr(y)
  Poids <- rlang::enexpr(Poids)
  suppressMessages(suppressWarnings(Tableau <- TabQuali(.Data = .Data,
                                                        x = !!x,
                                                        y = !!y,
                                                        Prec = Prec,
                                                        PMissing = PMissing,
                                                        NomVariable = NomVariable,
                                                        Overall = Overall,
                                                        ConfInter = ConfInter,
                                                        ConfLevel = ConfLevel,
                                                        Poids = !!Poids,
                                                        Test = Test,
                                                        SMD = SMD,
                                                        P0 = P0,
                                                        ChifPval = ChifPval,
                                                        NomCol = NomCol,
                                                        Langue = Langue,
                                                        Ordonnee = Ordonnee,
                                                        Grapher = Grapher,
                                                        Simplif = Simplif,
                                                        Paired = Paired)))
  return(Tableau)

}

