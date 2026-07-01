raschAnalysis <- function(jaspResults, dataset, options) {

  # ============================================================
  # Helpers
  # ============================================================

  .isAssigned <- function(x) {
    !is.null(x) && length(x) > 0 && !(is.character(x) && identical(x, ""))
  }

  .getContainer <- function(root, name, title) {
    if (is.null(root[[name]])) {
      root[[name]] <- createJaspContainer(title = title)
    }
    root[[name]]
  }

  .addHtmlNote <- function(container, name, text) {
    container[[name]] <- createJaspHtml(text)
  }

  .makePlot <- function(container, name, title, fun) {
    p <- createJaspPlot(title)
    p$plotObject <- fun
    container[[name]] <- p
  }

  .safeNum <- function(x) {
    suppressWarnings(as.numeric(as.character(x)))
  }

  .safeMean <- function(x) {
    x <- x[is.finite(x)]
    if (length(x) == 0) NA_real_ else mean(x, na.rm = TRUE)
  }

  .safeSd <- function(x) {
    x <- x[is.finite(x)]
    if (length(x) < 2) NA_real_ else sd(x, na.rm = TRUE)
  }

  .safeQuant <- function(x, probs) {
    x <- x[is.finite(x)]
    if (length(x) == 0) {
      rep(NA_real_, length(probs))
    } else {
      as.numeric(stats::quantile(x, probs = probs, na.rm = TRUE, names = FALSE))
    }
  }

  .safeVar <- function(x) {
    x <- x[is.finite(x)]
    if (length(x) < 2) NA_real_ else stats::var(x, na.rm = TRUE)
  }

  .firstCol <- function(df, candidates) {
    hit <- candidates[candidates %in% colnames(df)]
    if (length(hit) == 0) return(NULL)
    hit[1]
  }

  .getModelObject <- function(modelName, modelrasch, model1pl,model2pl, model3pl,model3plu,model4pl,model5pl) {
    switch(modelName,
           "Rasch" = modelrasch,
           "1PL" = model1pl,
           "2PL" = model2pl,
           "3PL" = model3pl,
           "3PLu" = model3plu,
           "4PL" = model4pl,
           "5PL" = model5pl,
           NULL)
  }


  .safeCallNum <- function(expr, default = NA_real_) {
    out <- try(expr, silent = TRUE)
    if (inherits(out, "try-error")) default else as.numeric(out)
  }

  .safeCallDF <- function(expr) {
    out <- try(expr, silent = TRUE)
    if (inherits(out, "try-error")) NULL else out
  }

  .extractItemPars <- function(mod, modelName, itemNames) {
    if (is.null(mod$xsi)) {
      return(data.frame(
        model = modelName,
        item = itemNames,
        difficulty = rep(NA_real_, length(itemNames)),
        se = rep(NA_real_, length(itemNames)),
        stringsAsFactors = FALSE
      ))
    }

    x <- mod$xsi
    diffCol <- .firstCol(x, c("xsi", "xsi.item", "xsi1"))
    seCol   <- .firstCol(x, c("se.xsi", "se.xsi.item", "se"))

    diff <- if (!is.null(diffCol)) as.numeric(x[, diffCol]) else rep(NA_real_, nrow(x))
    se   <- if (!is.null(seCol))   as.numeric(x[, seCol])   else rep(NA_real_, nrow(x))

    items <- rownames(x)
    if (is.null(items) || length(items) != length(diff)) items <- itemNames

    data.frame(
      model = modelName,
      item = items,
      difficulty = diff,
      se = se,
      stringsAsFactors = FALSE
    )
  }


  .itemFrequency <- function(dat, itemNames) {
    do.call(rbind, lapply(seq_along(itemNames), function(j) {
      x <- dat[, j]
      data.frame(
        item = itemNames[j],
        n_0 = sum(x == 0, na.rm = TRUE),
        n_1 = sum(x == 1, na.rm = TRUE),
        missing = sum(is.na(x)),
        p_1 = mean(x == 1, na.rm = TRUE),
        stringsAsFactors = FALSE
      )
    }))
  }

  .itemPolarity <- function(dat, itemNames) {
    totalScore <- rowSums(dat, na.rm = TRUE)
    do.call(rbind, lapply(seq_along(itemNames), function(j) {
      x <- dat[, j]
      rest <- totalScore - ifelse(is.na(x), 0, x)
      r <- suppressWarnings(cor(x, rest, use = "pairwise.complete.obs"))
      data.frame(
        item = itemNames[j],
        #item_test_cor = as.numeric(r),
        direction = ifelse(is.na(r), NA_character_, ifelse(r >= 0, "positive", "negative")),
        stringsAsFactors = FALSE
      )
    }))
  }


  .reliabilityTable <- function(dat, itemNames, modelName, theta, se, estimatorLabel) {
    rawScore <- rowSums(dat, na.rm = TRUE)
    totalVar <- .safeVar(rawScore)

    alpha <- NA_real_
    semTest <- NA_real_
    sepTest <- NA_real_

    if (length(itemNames) > 1 && is.finite(totalVar) && totalVar > 0) {
      itemVars <- apply(dat, 2, var, na.rm = TRUE)
      alpha <- length(itemNames) / (length(itemNames) - 1) * (1 - sum(itemVars, na.rm = TRUE) / totalVar)
      semTest <- sd(rawScore, na.rm = TRUE) * sqrt(max(0, 1 - alpha))
      sepTest <- if (is.finite(alpha) && alpha < 1) sqrt(alpha / (1 - alpha)) else NA_real_
    }

    personRel <- NA_real_
    personSep <- NA_real_
    meanSE <- NA_real_

    if (!is.null(theta) && !is.null(se)) {
      personVar <- .safeVar(theta)
      meanSE2 <- mean(se^2, na.rm = TRUE)
      meanSE <- mean(se, na.rm = TRUE)

      if (is.finite(personVar) && personVar > 0) {
        personRel <- 1 - meanSE2 / personVar
        personSep <- if (is.finite(meanSE) && meanSE > 0) sd(theta, na.rm = TRUE) / meanSE else NA_real_
      }
    }

    data.frame(
      model = modelName,
      estimator = estimatorLabel,
      person_reliability = personRel,
      person_separation = personSep,
      mean_person_se = meanSE,
      test_reliability = alpha,
      test_se = semTest,
      test_separation = sepTest,
      stringsAsFactors = FALSE
    )
  }

  .summaryByModel <- function(x, modelName) {
    data.frame(
      model = modelName,
      mean = .safeMean(x),
      sd = .safeSd(x),
      q25 = .safeQuant(x, 0.25)[1],
      median = .safeQuant(x, 0.50)[1],
      q75 = .safeQuant(x, 0.75)[1],
      stringsAsFactors = FALSE
    )
  }

  .narrowNumeric <- function(x) {
    x <- x[is.finite(x)]
    if (length(x) == 0) numeric(0) else x
  }

  .fitSummary <- function(mod) {
    data.frame(
      logLik = .safeCallNum(logLik(mod)),
      AIC = .safeCallNum(AIC(mod)),
      BIC = .safeCallNum(BIC(mod)),
      stringsAsFactors = FALSE
    )
  }

  .safeMAD <- function(x) {
    x <- x[is.finite(x)]
    if (length(x) == 0) NA_real_ else stats::mad(x, na.rm = TRUE)
  }

  .safeMin <- function(x) {
    x <- x[is.finite(x)]
    if (length(x) == 0) NA_real_ else min(x, na.rm = TRUE)
  }

  .safeMax <- function(x) {
    x <- x[is.finite(x)]
    if (length(x) == 0) NA_real_ else max(x, na.rm = TRUE)
  }

  .safeMode <- function(x, digits = 3) {
    x <- x[is.finite(x)]
    if (length(x) == 0) return(NA_real_)
    x2 <- round(x, digits = digits)
    tt <- table(x2)
    suppressWarnings(as.numeric(names(tt)[which.max(tt)]))
  }

  .safeMAD <- function(x) {
    x <- x[is.finite(x)]
    if (length(x) == 0) NA_real_ else stats::mad(x, na.rm = TRUE)
  }

  .alignVec <- function(x, n) {
    x <- suppressWarnings(as.numeric(x))
    if (length(x) == 0) return(rep(NA_real_, n))
    if (length(x) < n) x <- c(x, rep(NA_real_, n - length(x)))
    x[seq_len(n)]
  }

  .addColumnInfos <- function(tab, infos) {
    for (i in seq_along(infos)) {
      tab$addColumnInfo(infos[[i]]$name, infos[[i]]$label, infos[[i]]$type)
    }
  }

  .extractDiscrimination <- function(mod, n, itemNames) {
    x <- NULL

    if (!is.null(mod$item_irt) && !is.null(mod$item_irt$alpha)) {
      x <- mod$item_irt$alpha
    }

    if (is.null(x) && !is.null(mod$alpha)) {
      x <- mod$alpha
    }

    if (is.null(x) && !is.null(mod$item)) {
      cn <- intersect(c("alpha", "discrimination", "a"), colnames(mod$item))
      if (length(cn) > 0) x <- mod$item[, cn[1]]
    }

    out <- .alignVec(x, n)
    names(out) <- itemNames
    out
  }

  .extractGuessing <- function(mod, n, itemNames) {
    x <- NULL

    if (!is.null(mod$item) && "guess" %in% colnames(mod$item)) {
      x <- mod$item[, "guess"]
    }

    if (is.null(x) && !is.null(mod$guess)) {
      x <- mod$guess
    }

    out <- .alignVec(x, n)
    names(out) <- itemNames
    out
  }



  .fitMetricSummary <- function(x, modelName, metricName) {
    x <- x[is.finite(x)]
    data.frame(
      model = modelName,
      metric = metricName,
      n = length(x),
      mean = .safeMean(x),
      sd = .safeSd(x),
      median = .safeQuant(x, 0.50)[1],
      min = .safeMin(x),
      max = .safeMax(x),
      stringsAsFactors = FALSE
    )
  }


  .createItemParameterTable <- function(
    parameter,
    title,
    tableName,
    central,
    dispersion,
    quant) {

    parameterData <- data.frame()

    for (m in modelNames) {

      mod <- .getModelObject(m, model1pl, model2pl, model3pl, model3plu, model4pl, model5pl)

      itemPars <- coef(
        mod,
        IRTpars = TRUE,
        simplify = TRUE
      )$items

      if (!(parameter %in% colnames(itemPars)))
        next

      x <- itemPars[, parameter]
      x <- x[!is.na(x)]

      if (length(x) <= 1)
        next

      modeValue <- as.numeric(
        names(
          which.max(
            table(round(x, 2))
          )
        )
      )

      row <- data.frame(
        estimator = m,

        n = length(x),

        M = if (central) mean(x, na.rm = TRUE) else NA,
        Md = if (central) median(x, na.rm = TRUE) else NA,
        Mo = if (central) modeValue else NA,
        Min = if (central) min(x, na.rm = TRUE) else NA,
        Max = if (central) max(x, na.rm = TRUE) else NA,

        SD = if (dispersion) sd(x, na.rm = TRUE) else NA,
        MAD = if (dispersion) mad(x, na.rm = TRUE) else NA,

        Q25 = if (quant) as.numeric(quantile(x, .25, na.rm = TRUE)) else NA,
        Q75 = if (quant) as.numeric(quantile(x, .75, na.rm = TRUE)) else NA,

        stringsAsFactors = FALSE
      )

      parameterData <- rbind(parameterData, row)
    }

    if (nrow(parameterData) == 0)
      return()

    cols <- c("estimator","n","M","Md","Mo","Min","Max")

    if (dispersion)
      cols <- c(cols,"SD","MAD")

    if (quant)
      cols <- c(cols,"Q25","Q75")

    parameterData <- parameterData[, cols, drop = FALSE]

    parameterTable <- createJaspTable(title = title)

    .addColumnInfos(parameterTable, list(
      list(name="estimator",label="Model",type="string"),
      list(name="n",label="N",type="number"),
      list(name="M",label="Mean",type="number"),
      list(name="Md",label="Median",type="number"),
      list(name="Mo",label="Mode",type="number"),
      list(name="Min",label="Minimum",type="number"),
      list(name="Max",label="Maximum",type="number")
    ))

    if (dispersion)
      .addColumnInfos(parameterTable, list(
        list(name="SD",label="SD",type="number"),
        list(name="MAD",label="MAD",type="number")
      ))

    if (quant)
      .addColumnInfos(parameterTable, list(
        list(name="Q25",label="25% Quartile",type="number"),
        list(name="Q75",label="75% Quartile",type="number")
      ))

    parameterTable$setData(parameterData)

    mesoContainer[[tableName]] <- parameterTable
  }


  .wrightMapFill <- function(mod, scoreMethod, itemhistvalue = FALSE, flip = FALSE)
  {
    theta <- as.numeric(
      mirt::fscores(mod, method = scoreMethod)[, 1]
    )
    theta <- theta[is.finite(theta)]

    pars <- mirt::coef(
      mod,
      IRTpars = TRUE,
      simplify = TRUE
    )

    items <- as.data.frame(pars$items)

    if (!"b" %in% names(items))
      stop("No difficulty parameter 'b' found.")

    itemData <- data.frame(
      item = rownames(items),
      difficulty = items$b
    )

    itemData <- itemData[is.finite(itemData$difficulty), ]

    xr <- range(c(theta, itemData$difficulty), na.rm = TRUE)

    # ==========================================================
    # NICHT GEFLIPPT
    # ==========================================================

    if (!isTRUE(flip)) {

      ## Personen (Histogramm oben)
      pPersons <-
        ggplot2::ggplot(
          data.frame(theta = theta),
          ggplot2::aes(x = theta)
        ) +
        ggplot2::geom_histogram(bins = 30) +
        ggplot2::coord_cartesian(xlim = xr) +
        ggplot2::theme_minimal() +
        ggplot2::labs(
          x = NULL,
          y = gettext("Frequency")
        )

      ## Items
      if (isTRUE(itemhistvalue)) {

        # Histogram below (opening upward)
        pItems <-
          ggplot2::ggplot(
            itemData,
            ggplot2::aes(x = difficulty)
          ) +
          ggplot2::geom_histogram(
            bins = 15,
            fill = "grey70",
            colour = "white"
          ) +
          ggplot2::coord_cartesian(xlim = xr) +
          ggplot2::scale_y_reverse() +
          ggplot2::theme_minimal() +
          ggplot2::labs(
            x = gettext("Theta"),
            y = gettext("Frequency")
          )

      } else {

        # Wright Map mit Punkten
        pItems <-
          ggplot2::ggplot(
            itemData,
            ggplot2::aes(
              x = difficulty,
              y = stats::reorder(item, difficulty)
            )
          ) +
          ggplot2::geom_point(size = 2) +
          ggplot2::coord_cartesian(xlim = xr) +
          ggplot2::theme_minimal() +
          ggplot2::labs(
            x = gettext("Theta"),
            y = NULL
          )

      }

      return(
        cowplot::plot_grid(
          pPersons,
          pItems,
          ncol = 1,
          align = "v",
          rel_heights = c(1, 1)
        )
      )
    }

    # ==========================================================
    # FLIPPED
    # ==========================================================

    ## Persons left (histogram opening left)
    pPersons <-
      ggplot2::ggplot(
        data.frame(theta = theta),
        ggplot2::aes(y = theta)
      ) +
      ggplot2::geom_histogram(bins = 30) +
      ggplot2::coord_cartesian(ylim = xr) +
      ggplot2::scale_x_reverse() +
      ggplot2::theme_minimal() +
      ggplot2::labs(
        x = gettext("Frequency"),
        y = NULL
      )

    ## Items rechts
    if (isTRUE(itemhistvalue)) {

      # Histogram opening right
      pItems <-
        ggplot2::ggplot(
          itemData,
          ggplot2::aes(y = difficulty)
        ) +
        ggplot2::geom_histogram(
          bins = 15,
          fill = "grey70",
          colour = "white"
        ) +
        ggplot2::coord_cartesian(ylim = xr) +
        ggplot2::theme_minimal() +
        ggplot2::labs(
          x = gettext("Frequency"),
          y = gettext("Theta")
        )

    } else {

      # Wright Map mit Punkten rechts
      pItems <-
        ggplot2::ggplot(
          itemData,
          ggplot2::aes(
            x = stats::reorder(item, difficulty),
            y = difficulty
          )
        ) +
        ggplot2::geom_point(size = 2) +
        ggplot2::coord_cartesian(ylim = xr) +
        ggplot2::theme_minimal() +
        ggplot2::labs(
          x = NULL,
          y = gettext("Theta")
        )

    }

    cowplot::plot_grid(
      pPersons,
      pItems,
      ncol = 2,
      align = "h",
      rel_widths = c(1, 1)
    )
  }


  .itemFitInfitOutfitScatter <- function(mod)
  {
    fit <- mirt::itemfit(
      mod,
      na.rm = TRUE,
      fit_stats = "infit"
    )

    infit  <- as.numeric(fit$infit)
    outfit <- as.numeric(fit$outfit)

    itemNames <- names(fit$infit)

    if (is.null(itemNames))
      itemNames <- paste0("Item ", seq_along(infit))

    df <- data.frame(
      item   = itemNames,
      infit  = infit,
      outfit = outfit,
      stringsAsFactors = FALSE
    )

    df <- df[is.finite(df$infit) & is.finite(df$outfit), ]

    p <- ggplot2::ggplot(
      df,
      ggplot2::aes(
        x = infit,
        y = outfit,
        label = item
      )
    ) +

      ggplot2::geom_point(
        size = 3,
        colour = "steelblue"
      ) +

      ggplot2::geom_abline(
        slope = 1,
        intercept = 0,
        linetype = 2,
        colour = "darkgrey"
      ) +

      ggplot2::geom_text(
        vjust = -0.6,
        size = 3,
        check_overlap = TRUE
      ) +

      ggplot2::theme_minimal() +

      ggplot2::labs(
        x = "Infit Mean Square",
        y = "Outfit Mean Square",
      ) +

      ggplot2::coord_cartesian(
        xlim = c(min(df$infit, na.rm = TRUE), max(df$infit, na.rm = TRUE)),
        ylim = c(min(df$outfit, na.rm = TRUE), max(df$outfit, na.rm = TRUE))
      )

    return(p)
  }


  # ============================================================
  # Fit limits
  # ============================================================

  .getFitLimits <- function(type) {

    if (is.null(type) || length(type) != 1 || is.na(type))
      type <- "medium"

    type <- as.character(type)[1]

    switch(type,
           "strict"        = c(0.8, 1.2),
           "medium"        = c(0.7, 1.3),
           "lenient"       = c(0.6, 1.4),
           "veryLenient"   = c(0.5, 1.7),
           "exploratory"   = c(0.4, 1.6),

           # fallback
           c(0.7, 1.3)
    )
  }


  # ============================================================
  # Item Fit Plot (Infit + Outfit)
  # ============================================================

  .itemFitPlotFill <- function(mod,
                               fitRange = "medium",
                               itemfitflag = FALSE)
  {

    fitLimits <- .getFitLimits(fitRange)

    lower <- fitLimits[1]
    upper <- fitLimits[2]

    fit <- mirt::itemfit(
      mod,
      na.rm = TRUE,
      fit_stats = "infit"
    )

    infit  <- as.numeric(fit$infit)
    outfit <- as.numeric(fit$outfit)

    itemNames <- names(fit$infit)

    if (is.null(itemNames))
      itemNames <- paste0("Item ", seq_along(infit))

    fitLong <- rbind(

      data.frame(
        item      = itemNames,
        statistic = "Infit",
        value     = infit,
        stringsAsFactors = FALSE
      ),

      data.frame(
        item      = itemNames,
        statistic = "Outfit",
        value     = outfit,
        stringsAsFactors = FALSE
      )
    )

    fitLong <- fitLong[is.finite(fitLong$value), ]

    fitLong$item <- factor(
      fitLong$item,
      levels = rev(itemNames)
    )

    # ----------------------------------------------------------
    # Farbsteuerung
    # ----------------------------------------------------------

    fitLong$plotColor <- fitLong$statistic

    if (isTRUE(itemfitflag)) {

      fitLong$plotColor <- ifelse(
        fitLong$value < lower | fitLong$value > upper,

        ifelse(
          fitLong$statistic == "Infit",
          "Infit Flag",
          "Outfit Flag"
        ),

        fitLong$statistic
      )
    }

    p <- ggplot2::ggplot(
      fitLong,
      ggplot2::aes(
        x = value,
        y = item
      )
    ) +

      ggplot2::geom_vline(
        xintercept = 1,
        linetype = 2,
        colour = "black"
      ) +

      ggplot2::geom_vline(
        xintercept = lower,
        colour = "darkgrey",
        linetype = "dashed"
      ) +

      ggplot2::geom_vline(
        xintercept = upper,
        colour = "darkgrey",
        linetype = "dashed"
      ) +

      ggplot2::geom_segment(
        ggplot2::aes(
          x = 1,
          xend = value,
          y = item,
          yend = item
        ),
        colour = "grey80",
        linewidth = 0.4
      ) +

      ggplot2::geom_point(
        ggplot2::aes(colour = plotColor),
        size = 3
      ) +

      ggplot2::facet_grid(
        ~ statistic
      ) +

      ggplot2::scale_colour_manual(
        values = c(
          "Infit"       = "red",
          "Outfit"      = "blue",
          "Infit Flag"  = "#E69F00",
          "Outfit Flag" = "#009E73"
        )
      ) +

      ggplot2::coord_cartesian(
        xlim = c(
          min(0.3, lower - 0.1),
          max(2.0, upper + 0.1)
        )
      ) +

      ggplot2::theme_minimal() +

      ggplot2::labs(
        x = "Mean Square",
        y = NULL,
        colour = NULL,
        caption = paste0(
          "Acceptable range: ",
          lower,
          " - ",
          upper
        )
      ) +

      ggplot2::theme(
        legend.position = "none",
        panel.grid.minor = ggplot2::element_blank(),
        strip.text = ggplot2::element_text(face = "bold")
      )

    return(p)
  }


  .itemTracePlotFill <- function(mod,
                                 itemNames,
                                 theta_range = c(-4, 4))
  {
    theta <- seq(
      theta_range[1],
      theta_range[2],
      by = 0.1
    )

    # Determine selected items
    modelItemNames <- colnames(mod@Data$data)
    print(modelItemNames)

    itemIndex <- which(
      modelItemNames %in% itemNames
    )

    if (length(itemIndex) == 0)
      stop("No selected items found in the model.")

    plotData <- list()

    for (i in seq_along(itemIndex)) {

      idx <- itemIndex[i]

      probs <- mirt::probtrace(
        mirt::extract.item(mod, idx),
        Theta = theta
      )

      plotData[[i]] <- data.frame(
        Theta = theta,
        P     = probs[, 2],
        Item  = modelItemNames[idx]
      )
    }

    d <- do.call(
      rbind,
      plotData
    )

    d$Item <- factor(
      d$Item,
      levels = itemNames[itemNames %in% d$Item]
    )

    p <- ggplot2::ggplot(
      d,
      ggplot2::aes(
        x = Theta,
        y = P,
        colour = Item
      )
    ) +
      ggplot2::geom_line(
        linewidth = 1
      ) +
      ggplot2::theme_minimal() +
      ggplot2::theme(
        legend.position = "none"
      ) +
      ggplot2::labs(
        x = "Theta",
        y = expression(P(theta)),
        colour = gettext("Item")
      )

    return(p)
  }

  .itemInformationPlotFill <- function(
    mod,
    itemNames,
    theta_range = c(-4, 4),
    showSE = FALSE,
    scale_factor = 1
  ) {

    theta <- seq(theta_range[1], theta_range[2], by = 0.1)

    modelItemNames <- colnames(mod@Data$data)

    itemIndex <- which(modelItemNames %in% itemNames)

    if (length(itemIndex) == 0)
      stop("No selected items found in the model.")

    plotData <- vector("list", length(itemIndex))

    for (i in seq_along(itemIndex)) {

      idx <- itemIndex[i]

      info <- as.numeric(
        mirt::iteminfo(
          mirt::extract.item(mod, idx),
          Theta = theta,
          total.info = TRUE
        )
      )

      tmp <- data.frame(
        Theta = theta,
        Value = info,
        Item = modelItemNames[idx],
        Type = "Information"
      )

      if (showSE) {

        se <- 1 / (sqrt(pmax(info, .Machine$double.eps)))

        se <- se * scale_factor

        tmp <- rbind(
          tmp,
          data.frame(
            Theta = theta,
            Value = se,
            Item = modelItemNames[idx],
            Type = "SE"
          )
        )
      }

      plotData[[i]] <- tmp
    }

    d <- do.call(rbind, plotData)

    d$Item <- factor(
      d$Item,
      levels = itemNames[itemNames %in% d$Item]
    )

    p <- ggplot2::ggplot(
      d,
      ggplot2::aes(
        x = Theta,
        y = Value,
        colour = Item,
        linetype = Type
      )
    ) +
      ggplot2::geom_line(linewidth = 1) +
      ggplot2::theme_minimal() +
      ggplot2::labs(
        x = "Theta",
        y = gettext("Information & SE"),
        colour = gettext("Item"),
        linetype = ""
      )

    p
  }



  .itemInformationStackedPlotFill <- function(mod,
                                              itemNames,
                                              theta_range = c(-4, 4),
                                              showSE  = FALSE
                                              )
  {
    theta <- seq(
      theta_range[1],
      theta_range[2],
      by = 0.1
    )

    modelItemNames <- colnames(mod@Data$data)

    itemIndex <- which(
      modelItemNames %in% itemNames
    )

    if (length(itemIndex) == 0)
      stop("No selected items found in the model.")

    itemData <- list()

    TIC <- rep(0, length(theta))

    for (i in seq_along(itemIndex)) {

      idx <- itemIndex[i]

      info <- mirt::iteminfo(
        mirt::extract.item(mod, idx),
        Theta = theta,
        total.info = TRUE
      )

      TIC <- TIC + info

      itemData[[i]] <- data.frame(
        Theta = theta,
        Information = info,
        Item = modelItemNames[idx]
      )
    }

    dItems <- do.call(rbind, itemData)

    dTIC <- data.frame(
      Theta = theta,
      Information = TIC
    )

    p <- ggplot2::ggplot() +

      ggplot2::geom_line(
        data = dItems,
        ggplot2::aes(
          x = Theta,
          y = Information,
          group = Item
        ),
        linetype = "dashed",
        alpha = .8
      ) +

      ggplot2::geom_line(
        data = dTIC,
        ggplot2::aes(
          x = Theta,
          y = Information
        ),
        linewidth = 1.2
      ) +

      ggplot2::theme_minimal() +

      ggplot2::labs(
        x = "Theta",
        y = gettext("Information")
      )

    return(p)
  }


  .itemInformationTICPlotFill <- function(mod,
                                          itemNames,
                                          theta_range = c(-4, 4),
                                          scale_factor = 1,
                                          showSE = TRUE)
  {
    theta <- seq(
      theta_range[1],
      theta_range[2],
      by = 0.1
    )

    modelItemNames <- colnames(mod@Data$data)

    itemIndex <- which(modelItemNames %in% itemNames)

    if (length(itemIndex) == 0)
      stop("No selected items found in the model.")

    TIC <- rep(0, length(theta))

    for (idx in itemIndex) {
      TIC <- TIC + mirt::iteminfo(
        mirt::extract.item(mod, idx),
        Theta = theta,
        total.info = TRUE
      )
    }

    d <- data.frame(
      Theta = theta,
      Value = TIC,
      Type = "Information"
    )

    if (showSE) {

      se <- 1 / sqrt(pmax(TIC, .Machine$double.eps))
      se <- se * scale_factor

      d_se <- data.frame(
        Theta = theta,
        Value = se,
        Type = "SE"
      )

      d <- rbind(d, d_se)
    }

    p <- ggplot2::ggplot(
      d,
      ggplot2::aes(
        x = Theta,
        y = Value,
        linetype = Type,
        colour = Type
      )
    ) +
      ggplot2::geom_line(linewidth = 1.2) +
      ggplot2::scale_colour_manual(values = c(
        "Information" = "black",
        "SE" = "red"
      )) +
      ggplot2::theme_minimal() +
      ggplot2::labs(
        x = "Theta",
        y = gettext("Test Information / SE"),
        colour = "",
        linetype = ""
      )

    return(p)
  }


  # ============================================================
  # DIF helper functions
  # ============================================================

  .difLordRajuModel <- function(modelNames)
  {
    if ("3PL" %in% modelNames)
      return("3PL")

    if ("2PL" %in% modelNames)
      return("2PL")

    "1PL"
  }

  .difAlignVec <- function(x, n)
  {
    if (is.null(x))
      return(rep(NA_real_, n))

    if (is.data.frame(x) || is.matrix(x))
      x <- x[, 1]

    x <- suppressWarnings(as.numeric(x))

    if (length(x) == 0)
      return(rep(NA_real_, n))

    if (length(x) < n)
      x <- c(x, rep(NA_real_, n - length(x)))

    x[seq_len(n)]
  }

  .difExtractVec <- function(res, candidates, n)
  {
    if (is.null(res))
      return(rep(NA_real_, n))

    for (nm in candidates) {
      if (!is.null(res[[nm]])) {
        x <- res[[nm]]
        if (is.data.frame(x) || is.matrix(x))
          x <- x[, 1]
        x <- suppressWarnings(as.numeric(x))
        if (length(x) == n)
          return(x)
      }
    }

    exclude <- c(
      "p.value", "DIFitems", "names", "anchor.names",
      "thr", "alpha", "purification", "match", "output",
      "save.output", "adjusted.p", "p.adjust.method",
      "correct", "exact", "member.type", "signed",
      "model", "c", "engine", "discr", "type", "criterion",
      "MHstat", "BDstat"
    )

    for (nm in setdiff(names(res), exclude)) {
      x <- res[[nm]]
      if (is.data.frame(x) || is.matrix(x)) {
        if (nrow(x) == n)
          return(suppressWarnings(as.numeric(x[, 1])))
      } else if (is.numeric(x) && length(x) == n) {
        return(suppressWarnings(as.numeric(x)))
      }
    }

    rep(NA_real_, n)
  }

  .difBuildTable <- function(res,
                             itemNames,
                             statCandidates,
                             effectCandidates = character(0))
  {
    n <- length(itemNames)

    stat <- .difExtractVec(res, statCandidates, n)
    pval <- .difAlignVec(res$p.value, n)
    effect <- if (length(effectCandidates) > 0) {
      .difExtractVec(res, effectCandidates, n)
    } else {
      rep(NA_real_, n)
    }

    thr <- if (!is.null(res$thr)) rep(as.numeric(res$thr)[1], n) else rep(NA_real_, n)

    difFlag <- rep(FALSE, n)

    if (!is.null(res$DIFitems) && length(res$DIFitems) > 0) {
      idx <- res$DIFitems[res$DIFitems >= 1 & res$DIFitems <= n]
      difFlag[idx] <- TRUE
    } else if (!all(is.na(pval))) {
      alpha <- if (!is.null(res$alpha)) as.numeric(res$alpha)[1] else 0.05
      difFlag <- !is.na(pval) & pval < alpha
    } else if (!all(is.na(stat)) && !all(is.na(thr))) {
      difFlag <- !is.na(stat) & abs(stat) >= thr
    }

    data.frame(
      item = itemNames,
      statistic = stat,
      p.value = pval,
      effect = effect,
      threshold = thr,
      DIF = ifelse(difFlag, "Yes", "No"),
      stringsAsFactors = FALSE
    )
  }

  .difMHFill <- function(items, groupVar, focalName)
  {
    res <- difR::difMH(
      Data = items,
      group = groupVar,
      focal.name = focalName
    )

    nItems <- length(res$names)

    difFlag <- rep("No", nItems)

    if (!is.character(res$DIFitems)) {

      difFlag[res$DIFitems] <- "Yes"

    }

    data.frame(
      item       = res$names,
      MH         = as.numeric(res$MH),
      p.value    = as.numeric(res$p.value),
      alphaMH    = as.numeric(res$alphaMH),
      varLambda  = as.numeric(res$varLambda),
      DIF        = difFlag,
      stringsAsFactors = FALSE
    )
  }


  .difTIDFill <- function(items, groupVar, focalName)
  {
    res <- difR::difTID(items, groupVar, focal.name = focalName)
    .difBuildTable(
      res,
      itemNames = colnames(items),
      statCandidates = c("TID", "TIDstat", "tid", "Delta"),
      effectCandidates = c("deltaTID", "TID", "Delta")
    )
  }

  .difStdFill <- function(items, groupVar, focalName)
  {
    res <- difR::difStd(
      Data = items,
      group = groupVar,
      focal.name = focalName
    )

    nItems <- length(res$names)

    difFlag <- rep("No", nItems)

    if (!is.character(res$DIFitems))
      difFlag[res$DIFitems] <- "Yes"

    data.frame(
      item      = res$names,
      PDIF      = as.numeric(res$PDIF),
      stdAlpha  = as.numeric(res$stdAlpha),
      DIF       = difFlag,
      stringsAsFactors = FALSE
    )
  }

  .difLogisticFill <- function(items, groupVar, focalName)
  {
    res <- difR::difLogistic(
      Data = items,
      group = groupVar,
      focal.name = focalName
    )

    nItems <- length(res$names)

    difFlag <- rep("No", nItems)

    if (!is.character(res$DIFitems))
      difFlag[res$DIFitems] <- "Yes"

    data.frame(
      item      = res$names,
      Logistik  = as.numeric(res$Logistik),
      p.value   = as.numeric(res$p.value),
      deltaR2   = as.numeric(res$deltaR2),
      DIF       = difFlag,
      stringsAsFactors = FALSE
    )
  }

  .difSIBTESTFill <- function(items, groupVar, focalName)
  {
    res <- difR::difSIBTEST(
      Data = items,
      group = groupVar,
      focal.name = focalName,
      type= "nudif"
    )

    nItems <- length(res$names)

    difFlag <- rep("No", nItems)

    if (!is.character(res$DIFitems))
      difFlag[res$DIFitems] <- "Yes"

    data.frame(
      item     = res$names,
      Beta     = as.numeric(res$Beta),
      SE       = as.numeric(res$SE),
      X2       = as.numeric(res$X2),
      df       = as.numeric(res$df),
      p.value  = as.numeric(res$p.value),
      DIF      = difFlag,
      stringsAsFactors = FALSE
    )
  }

  .difBDFill <- function(items, groupVar, focalName)
  {
    res <- difR::difBD(
      Data = items,
      group = groupVar,
      focal.name = focalName
    )

    nItems <- length(res$names)

    difFlag <- ifelse(seq_along(res$names) %in% res$DIFitems, "Yes", "No")

    data.frame(
      item    = res$names,
      BD      = as.numeric(res$BD[, 1]),
      p.value = as.numeric(res$BD[,3]),
      DIF     = difFlag,
      stringsAsFactors = FALSE
    )
  }

  .runDIFLord <- function(items, groupVar, focalName, modelObj)
  {
    res <- difR::difLord(
      Data = items,
      group = groupVar,
      focal.name = focalName,
      model = modelObj
    )

    nItems <- length(res$names)
    difFlag <- rep("No", nItems)

    if (!is.null(res$DIFitems)) {
      difFlag[as.integer(res$DIFitems)] <- "Yes"
    }

    data.frame(
      item    = res$names,
      LordChi = as.numeric(res$LordChi),
      p.value = as.numeric(res$p.value),
      DIF     = difFlag,
      stringsAsFactors = FALSE
    )
  }


  .runDIFRaju <- function(items, groupVar, focalName, modelObj)
  {
    res <- difR::difRaju(
      Data = items,
      group = groupVar,
      focal.name = focalName,
      model = modelObj
    )

    nItems <- length(res$names)
    difFlag <- rep("No", nItems)

    if (!is.null(res$DIFitems)) {
      difFlag[as.integer(res$DIFitems)] <- "Yes"
    }

    data.frame(
      item    = res$names,
      RajuZ   = as.numeric(res$RajuZ),
      p.value = as.numeric(res$p.value),
      DIF     = difFlag,
      stringsAsFactors = FALSE
    )
  }


  .difSimplePlot <- function(model,
                             items,
                             groupVar,
                             enginemethod,
                             focal,
                             reference, z) {

    ## -----------------------------
    ## Estimate model per group
    ## -----------------------------

    mod_focal <- mirt::mirt(
      data = items[groupVar == levels(groupVar)[1], , drop = FALSE],
      itemtype = model,
      method = enginemethod,
      SE = TRUE
    )

    mod_ref <- mirt::mirt(
      data = items[groupVar == levels(groupVar)[2], , drop = FALSE],
      itemtype = model,
      method = enginemethod,
      SE = TRUE
    )


    ## -----------------------------
    ## Parameter extrahieren
    ## -----------------------------

    pars_focal <- mirt::coef(
      mod_focal,
      IRTpars = TRUE,
      simplify = FALSE
    )

    pars_ref <- mirt::coef(
      mod_ref,
      IRTpars = TRUE,
      simplify = FALSE
    )

    pars_focal <- pars_focal[
      setdiff(names(pars_focal), "GroupPars")
    ]

    pars_ref <- pars_ref[
      setdiff(names(pars_ref), "GroupPars")
    ]

    common_items <- intersect(
      names(pars_focal),
      names(pars_ref)
    )

    if (length(common_items) == 0)
      stop("No common items found.")

    param_name <-
      if ("b" %in% colnames(pars_focal[[common_items[1]]])) {
        "b"
      } else if ("d" %in% colnames(pars_focal[[common_items[1]]])) {
        "d"
      } else {
        stop("No difficulty parameter found.")
      }

    ## -----------------------------
    ## Difficulties
    ## -----------------------------

    b_focal <- sapply(common_items, function(it) {
      pars_focal[[it]]["par", param_name]
    })

    b_ref <- sapply(common_items, function(it) {
      pars_ref[[it]]["par", param_name]
    })

    ## -----------------------------
    ## Standard Errors
    ## -----------------------------

    se_focal <- sapply(common_items, function(it) {

      mat <- pars_focal[[it]]

      (mat["CI_97.5", param_name] -
          mat["CI_2.5", param_name]) /
        (2 * stats::qnorm(.975))
    })

    se_ref <- sapply(common_items, function(it) {

      mat <- pars_ref[[it]]

      (mat["CI_97.5", param_name] -
          mat["CI_2.5", param_name]) /
        (2 * stats::qnorm(.975))
    })

    ## -----------------------------
    ## Auf Mittelwert 0 zentrieren
    ## -----------------------------

    b_focal <- b_focal - mean(b_focal, na.rm = TRUE)
    b_ref   <- b_ref   - mean(b_ref,   na.rm = TRUE)

    item_df <- data.frame(
      item = common_items,
      T1 = b_ref,
      T2 = b_focal,
      SE_T1 = se_ref,
      SE_T2 = se_focal,
      stringsAsFactors = FALSE
    )

    ## -----------------------------
    ## 95%-Unsicherheitsschlauch
    ## -----------------------------



    item_df$SE12 <-
      sqrt(item_df$SE_T1^2 + item_df$SE_T2^2)

    meanT1 <- mean(item_df$T1)
    meanT2 <- mean(item_df$T2)

    item_df$UPPER1 <-
      (item_df$T1 + item_df$T2) / 2 +
      meanT1 -
      z * item_df$SE12 / 2

    item_df$UPPER2 <-
      (item_df$T1 + item_df$T2) / 2 +
      meanT2 +
      z * item_df$SE12 / 2

    item_df$LOWER1 <-
      (item_df$T1 + item_df$T2) / 2 +
      meanT1 +
      z * item_df$SE12 / 2

    item_df$LOWER2 <-
      (item_df$T1 + item_df$T2) / 2 +
      meanT2 -
      z * item_df$SE12 / 2

    upper <- item_df[order(item_df$UPPER1), ]
    lower <- item_df[order(item_df$LOWER1), ]


    lim_min <- min(
      item_df$T1 - item_df$SE_T1,
      item_df$T2 - item_df$SE_T2,
      na.rm = TRUE
    )

    lim_max <- max(
      item_df$T1 + item_df$SE_T1,
      item_df$T2 + item_df$SE_T2,
      na.rm = TRUE
    )

    ## -----------------------------
    ## Plot
    ## -----------------------------

    ggplot2::ggplot(
      item_df,
      ggplot2::aes(
        x = T1,
        y = T2
      )
    ) +
      ggplot2::geom_point(
        colour = "#40B0A6",
        size = 1.5
      ) +
      ggplot2::geom_abline(
        intercept = 0,
        slope = 1,
        colour = "#D35FB7",
        linetype = "dashed"
      ) +
      ggplot2::geom_smooth(
        ggplot2::aes(
          x = sort(UPPER1),
          y = sort(UPPER2)
        ),
        method = "loess",
        se = FALSE,
        colour = "#D35FB7",
        linetype = "solid",
        alpha = 0.6
      ) +
      ggplot2::geom_smooth(
        ggplot2::aes(
          x = sort(LOWER1),
          y = sort(LOWER2)
        ),
        method = "loess",
        se = FALSE,
        colour = "#D35FB7",
        linetype = "solid",
        alpha = 0.6
      ) +
      ggplot2::xlim(lim_min, lim_max) +
      ggplot2::ylim(lim_min, lim_max) +
      ggplot2::coord_equal() +
      ggplot2::theme_minimal() +
      ggplot2::labs(
        x = paste0("Item difficulties (", reference, ")"),
        y = paste0("Item difficulties (", focal, ")"),
        title = "DIF-Plot of Item Difficulties Confidence Band"
      )
  }



  # ============================================================
  # 0. Basic validation
  # ============================================================

  mainContainer <- .getContainer(jaspResults, "main", "IRT Results (mirt)")

  if (!.isAssigned(options$var_dichotom)) {
    .addHtmlNote(mainContainer, "message", "Select at least one item variable.")
    return()
  }

  if (!requireNamespace("mirt", quietly = TRUE)) {
    mainContainer$setError("Package 'mirt' is not installed.")
    return()
  }

  # ============================================================
  # 1. Data prep
  # ============================================================

  itemNames <- options$var_dichotom
  datRaw <- dataset[, itemNames, drop = FALSE]
  #dat <- as.data.frame(lapply(datRaw, .safeNum), stringsAsFactors = FALSE)
  dat <- datRaw

  if (any(vapply(dat, function(x) all(is.na(x)), logical(1)))) {
    mainContainer$setError("At least one item variable could not be converted to numeric values.")
    return()
  }

  dat <- as.matrix(dat)
  storage.mode(dat) <- "numeric"

  # ============================================================
  # 2. Estimate models
  # ============================================================

  modelrasch <- NULL
  model1pl <- NULL
  model2pl <- NULL
  model3pl <- NULL
  model3plu <- NULL
  model4pl <- NULL
  model5pl <- NULL

  enginemethod <- options$method

  if (isTRUE(options$userasch)) {
    modelrasch <- try(mirt::mirt(data = dat, itemtype = "Rasch", method = enginemethod, SE = TRUE), silent = TRUE)
    if (inherits(modelrasch, "try-error")) {
      mainContainer$setError("Rasch model could not be estimated.")
      return()
    }
  }

  if (isTRUE(options$use1pl)) {
    model1pl <- try(mirt::mirt(data = dat, itemtype = "1PL", method = enginemethod, SE = TRUE), silent = TRUE)
    if (inherits(model1pl, "try-error")) {
      mainContainer$setError("1PL model could not be estimated.")
      return()
    }
  }

  if (isTRUE(options$use2pl)) {
    model2pl <- try(mirt::mirt(data = dat, itemtype = "2PL", method = enginemethod, SE = TRUE), silent = TRUE)
    if (inherits(model2pl, "try-error")) {
      mainContainer$setError("2PL model could not be estimated.")
      return()
    }
  }

  if (isTRUE(options$use3pl)) {
    model3pl <- try(mirt::mirt(data = dat, itemtype = "3PL", method = enginemethod, SE = TRUE), silent = TRUE)
    if (inherits(model3pl, "try-error")) {
      mainContainer$setError("3PL model could not be estimated.")
      return()
    }
  }

  if (isTRUE(options$use3plu)) {
    model3plu <- try(mirt::mirt(data = dat, itemtype = "3PLu", method = enginemethod, SE = TRUE), silent = TRUE)
    if (inherits(model3plu, "try-error")) {
      mainContainer$setError("3PLu model could not be estimated.")
      return()
    }
  }

  if (isTRUE(options$use4pl)) {
    model4pl <- try(mirt::mirt(data = dat, itemtype = "4PL", method = enginemethod, SE = TRUE), silent = TRUE)
    if (inherits(model4pl, "try-error")) {
      mainContainer$setError("4PL model could not be estimated.")
      return()
    }
  }

  if (isTRUE(options$use5pl)) {
    model5pl <- try(mirt::mirt(data = dat, itemtype = "5PL", method = enginemethod, SE = TRUE), silent = TRUE)
    if (inherits(model5pl, "try-error")) {
      mainContainer$setError("5PL model could not be estimated.")
      return()
    }
  }

  modelNames <- character(0)
  if (!is.null(modelrasch)) modelNames <- c(modelNames, "Rasch")
  if (!is.null(model1pl)) modelNames <- c(modelNames, "1PL")
  if (!is.null(model2pl)) modelNames <- c(modelNames, "2PL")
  if (!is.null(model3pl)) modelNames <- c(modelNames, "3PL")
  if (!is.null(model3plu)) modelNames <- c(modelNames, "3PLu")
  if (!is.null(model4pl)) modelNames <- c(modelNames, "4PL")
  if (!is.null(model5pl)) modelNames <- c(modelNames, "5PL")



  if (length(modelNames) == 0) {
    .addHtmlNote(mainContainer, "message2", "Select at least one model.")
    return()
  }

  # ============================================================
  # 3. Model comparison / fit
  # ============================================================

  fitContainer <- .getContainer(mainContainer, "fit", "Model Comparison / Fit")

  showFit <- any(c(
    options$fit_loglik,
    options$fit_AIC,
    options$fit_BIC,
    options$fit_SABIC,
    options$fit_M2,
    options$fit_CFI,
    options$fit_TLI
  ))

  if (!showFit) {

    fitContainer[["fitTable"]] <- NULL

  } else {

    needM2 <- any(c(
      options$fit_M2,
      options$fit_CFI,
      options$fit_TLI
    ))


    fitData <- do.call(rbind, lapply(modelNames, function(m) {

      mod <- .getModelObject(m, modelrasch, model1pl, model2pl, model3pl,model3plu, model4pl, model5pl)

      ll <- tryCatch(
        as.numeric(mirt::extract.mirt(mod, "logLik")),
        error = function(e) NA_real_
      )

      aicv <- tryCatch(
        as.numeric(mirt::extract.mirt(mod, "AIC")),
        error = function(e) NA_real_
      )

      bicv <- tryCatch(
        as.numeric(mirt::extract.mirt(mod, "BIC")),
        error = function(e) NA_real_
      )

      sabicv <- tryCatch(
        as.numeric(mirt::extract.mirt(mod, "SABIC")),
        error = function(e) NA_real_
      )

      M2v <- M2df <- M2p <- M2RMSEA <- M2SRMSR <- M2CFIv <- M2TLIv <- NA_real_

      if (needM2) {

        m2 <- tryCatch(
          mirt::M2(mod),
          error = function(e) NULL
        )

        if (!is.null(m2)) {

          M2v     <- tryCatch(as.numeric(m2$M2), error = function(e) NA_real_)
          M2df    <- tryCatch(as.numeric(m2$df), error = function(e) NA_real_)
          M2p     <- tryCatch(as.numeric(m2$p), error = function(e) NA_real_)
          M2RMSEA <- tryCatch(as.numeric(m2$RMSEA), error = function(e) NA_real_)
          M2SRMSR <- tryCatch(as.numeric(m2$SRMSR), error = function(e) NA_real_)
          M2CFIv  <- tryCatch(as.numeric(m2$CFI), error = function(e) NA_real_)
          M2TLIv  <- tryCatch(as.numeric(m2$TLI), error = function(e) NA_real_)
        }
      }

      data.frame(
        model = m,
        logLik = ll,
        AIC = aicv,
        BIC = bicv,
        SABIC = sabicv,

        M2 = M2v,
        df = M2df,
        p = M2p,
        RMSEA = M2RMSEA,
        SRMSR = M2SRMSR,
        CFI = M2CFIv,
        TLI = M2TLIv,

        stringsAsFactors = FALSE
      )
    }))

    fitTable <- createJaspTable("Model Fit")

    fitTable$addColumnInfo("model", "Model")

    if (isTRUE(options$fit_loglik))
      fitTable$addColumnInfo("logLik", "Log Likelihood")

    if (isTRUE(options$fit_AIC))
      fitTable$addColumnInfo("AIC", "AIC","Information Criterion")

    if (isTRUE(options$fit_BIC))
      fitTable$addColumnInfo("BIC", "BIC","Information Criterion")

    if (isTRUE(options$fit_SABIC))
      fitTable$addColumnInfo("SABIC", "SABIC","Information Criterion")

    if (isTRUE(options$fit_M2)) {
      fitTable$addColumnInfo("M2", "M2", "M2")
      fitTable$addColumnInfo("df", "df", "M2")
      fitTable$addColumnInfo("p", "p", "M2")
      fitTable$addColumnInfo("RMSEA", "RMSEA", "Root Mean Square")
      fitTable$addColumnInfo("SRMSR", "SRMSR", "Root Mean Square")
    }

    if (isTRUE(options$fit_CFI))
      fitTable$addColumnInfo("CFI", "CFI", "Fit Index")

    if (isTRUE(options$fit_TLI))
      fitTable$addColumnInfo("TLI", "TLI", "Fit Index")

    keepCols <- c("model")

    if (isTRUE(options$fit_loglik))
      keepCols <- c(keepCols, "logLik")

    if (isTRUE(options$fit_AIC))
      keepCols <- c(keepCols, "AIC")

    if (isTRUE(options$fit_BIC))
      keepCols <- c(keepCols, "BIC")

    if (isTRUE(options$fit_SABIC))
      keepCols <- c(keepCols, "SABIC")

    if (isTRUE(options$fit_M2))
      keepCols <- c(keepCols, "M2", "df", "p", "RMSEA", "SRMSR")

    if (isTRUE(options$fit_CFI))
      keepCols <- c(keepCols, "CFI")

    if (isTRUE(options$fit_TLI))
      keepCols <- c(keepCols, "TLI")

    fitTable$setData(fitData[, keepCols, drop = FALSE])

    fitContainer[["fitTable"]] <- fitTable
  }






  # ============================================================
  # 4. Micro level
  # ============================================================

  microContainer <- .getContainer(mainContainer, "micro", "Micro Level")

  # ------------------------------------------------------------
  # Frequencies
  # ------------------------------------------------------------
  if (isTRUE(options$showfrequency)) {

    freq <- try(psych::alpha(dat[, itemNames])$response.freq, silent = TRUE)

    if (!inherits(freq, "try-error") && !is.null(freq)) {

      freqData <- data.frame(
        item = rownames(freq),
        complete = psych::alpha(dat[, itemNames])$item.stats$n,
        n_0 = freq[,1] * 100,
        n_1 = freq[,2] * 100,
        missing = if (ncol(freq) >= 3) freq[,3] * 100 else NA,
        stringsAsFactors = FALSE
      )

      freqTable <- createJaspTable("Item Frequencies")
      freqTable$addColumnInfo("item", "Item")
      freqTable$addColumnInfo("complete", "Complete Cases")
      freqTable$addColumnInfo("n_0", "0 /%")
      freqTable$addColumnInfo("n_1", "1 /%")
      freqTable$addColumnInfo("missing", "Missing /%")

      freqTable$setData(freqData)

      microContainer[["frequencyTable"]] <- freqTable
    }

  } else {

    microContainer[["frequencyTable"]] <- NULL
   }


  # ------------------------------------------------------------
  # Polarity
  # ------------------------------------------------------------
  if (isTRUE(options$showpolarity)) {

    polarityTable <- createJaspTable("Item Polarity")
    polarityTable$addColumnInfo("item", "Item", "string")
    polarityTable$addColumnInfo("direction", "Direction", "string")

    polarityTable$setData(.itemPolarity(dat, itemNames))

    microContainer[["polarityTable"]] <- polarityTable

  } else {

    microContainer[["polarityTable"]] <- NULL
  }



  # ============================================================
  # 5. Meso level
  # ============================================================

    mesoContainer <- .getContainer(mainContainer, "meso", "Meso Level")

    selectedEstimators <- character(0)
    selectedEstimators <- options$engine



    # ------------------------------------------------------------
    # Person measures: Tabelle + Histogramme
    # ------------------------------------------------------------
  personData <- data.frame()

  showPerson <- any(c(
    options$Personmeasure_central,
    options$Personmeasure_dispersion,
    options$Personmeasure_quant
  ))

  if (!showPerson) {

    mesoContainer[["personTable"]] <- NULL

  } else {

    for (m in modelNames) {

      mod <- .getModelObject(m, modelrasch, model1pl, model2pl, model3pl,model3plu,model4pl,model5pl)

      theta <- mirt::fscores(mod, method = options$engine)[,1]

      if (length(theta) <= 1)
        next

      modeValue <- as.numeric(names(which.max(table(round(theta, 2)))))

      row <- data.frame(
        estimator = unique(mirt::extract.mirt(mod, "itemtype")),
        n = length(theta),

        M  = mean(theta, na.rm = TRUE),
        Md = median(theta, na.rm = TRUE),
        Mo = modeValue,
        Min = min(theta, na.rm = TRUE),
        Max = max(theta, na.rm = TRUE),

        SD  = sd(theta, na.rm = TRUE),
        MAD = mad(theta, na.rm = TRUE),

        Q25 = quantile(theta, .25, na.rm = TRUE),
        Q75 = quantile(theta, .75, na.rm = TRUE),

        stringsAsFactors = FALSE
      )

      personData <- rbind(personData, row)
    }

    if (nrow(personData) == 0) {

      mesoContainer[["personTable"]] <- NULL

    } else {

      # ------------------------------------------------------------
      # KEEP COLS (EXACTLY LIKE FIT STYLE)
      # ------------------------------------------------------------

      keepCols <- c("estimator", "n")

      if (options$Personmeasure_central)
        keepCols <- c(keepCols, "M", "Md", "Mo")

      if (options$Personmeasure_dispersion)
        keepCols <- c(keepCols, "SD", "MAD", "Min", "Max")

      if (options$Personmeasure_quant)
        keepCols <- c(keepCols, "Q25", "Q75")

      personData <- personData[, keepCols, drop = FALSE]

      # ------------------------------------------------------------
      # TABLE (MATCHES keepCols EXACTLY)
      # ------------------------------------------------------------

      personTable <- createJaspTable("Person Measures")

      personTable$addColumnInfo("estimator", "Model", "string")
      personTable$addColumnInfo("n", "N", "number")

      if (options$Personmeasure_central) {
        personTable$addColumnInfo("M", "Mean", "number")
        personTable$addColumnInfo("Md", "Median", "number")
        personTable$addColumnInfo("Mo", "Mode", "number")
      }

      if (options$Personmeasure_dispersion) {
        personTable$addColumnInfo("SD", "SD", "number")
        personTable$addColumnInfo("MAD", "MAD", "number")
        personTable$addColumnInfo("Min", "Minimum", "number")
        personTable$addColumnInfo("Max", "Maximum", "number")
      }

      if (options$Personmeasure_quant) {
        personTable$addColumnInfo("Q25", "25% Quartile", "number")
        personTable$addColumnInfo("Q75", "75% Quartile", "number")
      }

      personTable$setData(personData)

      mesoContainer[["personTable"]] <- personTable
    }
  }

    # ------------------------------------------------------------
    # Item difficulty parameter (b)
    # ------------------------------------------------------------
  itemDiffData <- data.frame()

  showItemDiff <- any(c(
    options$Itemdiff_central,
    options$Itemdiff_dispersion,
    options$Itemdiff_quant
  ))

  if (!showItemDiff) {

    mesoContainer[["itemDiffTable"]] <- NULL

  } else {

    for (m in modelNames) {

      mod <- .getModelObject(m, modelrasch, model1pl, model2pl, model3pl,model3plu,model4pl,model5pl)

      itemPars <- mirt::coef(mod, IRTpars = TRUE, simplify = TRUE)

      if (is.list(itemPars) && "items" %in% names(itemPars)) {
        itemPars <- itemPars$items
      }

      itemPars <- as.data.frame(itemPars)

      if (!("b" %in% colnames(itemPars)))
        {x <- itemPars[, "d"]
        x <- x[!is.na(x)]}

      x <- itemPars[, "b"]
      x <- x[!is.na(x)]

      if (length(x) <= 1)
        next

      modeValue <- as.numeric(names(which.max(table(round(x, 2)))))

      row <- data.frame(
        estimator = unique(mirt::extract.mirt(mod, "itemtype")),
        n = length(x),

        M  = mean(x, na.rm = TRUE),
        Md = median(x, na.rm = TRUE),
        Mo = modeValue,
        Min = min(x, na.rm = TRUE),
        Max = max(x, na.rm = TRUE),

        SD  = sd(x, na.rm = TRUE),
        MAD = mad(x, na.rm = TRUE),

        Q25 = quantile(x, .25, na.rm = TRUE),
        Q75 = quantile(x, .75, na.rm = TRUE),

        stringsAsFactors = FALSE
      )

      itemDiffData <- rbind(itemDiffData, row)
    }

    if (nrow(itemDiffData) == 0) {

      mesoContainer[["itemDiffTable"]] <- NULL

    } else {

      keepCols <- c("estimator", "n")

      if (options$Itemdiff_central)
        keepCols <- c(keepCols, "M", "Md", "Mo")

      if (options$Itemdiff_dispersion)
        keepCols <- c(keepCols, "SD", "MAD", "Min", "Max")

      if (options$Itemdiff_quant)
        keepCols <- c(keepCols, "Q25", "Q75")

      itemDiffData <- itemDiffData[, keepCols, drop = FALSE]

      itemDiffTable <- createJaspTable("Item Difficulties")

      itemDiffTable$addColumnInfo("estimator", "Model", "string")
      itemDiffTable$addColumnInfo("n", "N", "number")

      if (options$Itemdiff_central) {
        itemDiffTable$addColumnInfo("M", "Mean", "number")
        itemDiffTable$addColumnInfo("Md", "Median", "number")
        itemDiffTable$addColumnInfo("Mo", "Mode", "number")
      }

      if (options$Itemdiff_dispersion) {
        itemDiffTable$addColumnInfo("SD", "SD", "number")
        itemDiffTable$addColumnInfo("MAD", "MAD", "number")
        itemDiffTable$addColumnInfo("Min", "Minimum", "number")
        itemDiffTable$addColumnInfo("Max", "Maximum", "number")
      }

      if (options$Itemdiff_quant) {
        itemDiffTable$addColumnInfo("Q25", "25% Quartile", "number")
        itemDiffTable$addColumnInfo("Q75", "75% Quartile", "number")
      }

      itemDiffTable$setData(itemDiffData)

      mesoContainer[["itemDiffTable"]] <- itemDiffTable
    }
  }


  # ------------------------------------------------------------
  # Item discrimination parameter (a)
  # ------------------------------------------------------------

  itemDiscData <- data.frame()

  if (isTRUE(options$discrim_central) ||
      isTRUE(options$discrim_dispersion) ||
      isTRUE(options$discrim_quant)) {

    for (m in modelNames) {

      mod <- .getModelObject(m, modelrasch, model1pl, model2pl, model3pl,model3plu,model4pl,model5pl)

      itemPars <- mirt::coef(
        mod,
        IRTpars = TRUE,
        simplify = TRUE
      )

      if (is.list(itemPars) && "items" %in% names(itemPars)) {
        itemPars <- itemPars$items
      }

      itemPars <- as.data.frame(itemPars)

      if (!("a" %in% colnames(itemPars))) {
        next
      }

      x <- itemPars[, "a"]
      x <- x[!is.na(x)]

      if (length(x) <= 1) {
        next
      }

      modeValue <- as.numeric(
        names(which.max(table(round(x, 2))))
      )

      row <- data.frame(
        estimator = unique(mirt::extract.mirt(mod, "itemtype")),
        n = length(x),

        M  = if (isTRUE(options$discrim_central)) mean(x, na.rm = TRUE) else NA,
        Md = if (isTRUE(options$discrim_central)) median(x, na.rm = TRUE) else NA,
        Mo = if (isTRUE(options$discrim_central)) modeValue else NA,
        Min = if (isTRUE(options$discrim_dispersion)) min(x, na.rm = TRUE) else NA,
        Max = if (isTRUE(options$discrim_dispersion)) max(x, na.rm = TRUE) else NA,

        SD  = if (isTRUE(options$discrim_dispersion)) sd(x, na.rm = TRUE) else NA,
        MAD = if (isTRUE(options$discrim_dispersion)) mad(x, na.rm = TRUE) else NA,

        Q25 = if (isTRUE(options$discrim_quant)) quantile(x, .25, na.rm = TRUE) else NA,
        Q75 = if (isTRUE(options$discrim_quant)) quantile(x, .75, na.rm = TRUE) else NA,

        stringsAsFactors = FALSE
      )

      itemDiscData <- rbind(itemDiscData, row)
    }

    if (nrow(itemDiscData) == 0) {

      mesoContainer[["itemDiscTable"]] <- NULL

    } else {

      keepCols <- c("estimator", "n")

      if (isTRUE(options$discrim_central))
        keepCols <- c(keepCols, "M", "Md", "Mo")

      if (isTRUE(options$discrim_dispersion))
        keepCols <- c(keepCols, "SD", "MAD","Min","Max")

      if (isTRUE(options$discrim_quant))
        keepCols <- c(keepCols, "Q25", "Q75")

      itemDiscData <- itemDiscData[, keepCols, drop = FALSE]

      itemDiscTable <- createJaspTable("Item Discrimination")

      itemDiscTable$addColumnInfo("estimator", "Model", "string")
      itemDiscTable$addColumnInfo("n", "N", "number")

      if (isTRUE(options$discrim_central)) {
        itemDiscTable$addColumnInfo("M", "Mean", "number")
        itemDiscTable$addColumnInfo("Md", "Median", "number")
        itemDiscTable$addColumnInfo("Mo", "Mode", "number")
      }

      if (isTRUE(options$discrim_dispersion)) {
        itemDiscTable$addColumnInfo("SD", "SD", "number")
        itemDiscTable$addColumnInfo("MAD", "MAD", "number")
        itemDiscTable$addColumnInfo("Min", "Minimum", "number")
        itemDiscTable$addColumnInfo("Max", "Maximum", "number")
      }

      if (isTRUE(options$discrim_quant)) {
        itemDiscTable$addColumnInfo("Q25", "25% Quartile", "number")
        itemDiscTable$addColumnInfo("Q75", "75% Quartile", "number")
      }

      itemDiscTable$setData(itemDiscData)

      mesoContainer[["itemDiscTable"]] <- itemDiscTable
    }
  }




    # ------------------------------------------------------------
    # Item Guessing parameter (g)
    # ------------------------------------------------------------

  itemGuessData <- data.frame()

  showGuess <- any(c(
    options$guess_central,
    options$guess_dispersion,
    options$guess_quant
  ))

  if (!showGuess) {

    mesoContainer[["itemGuessTable"]] <- NULL

  } else {

    for (m in modelNames) {

      mod <- .getModelObject(m, modelrasch, model1pl, model2pl, model3pl,model3plu,model4pl,model5pl)

      itemPars <- mirt::coef(mod, IRTpars = TRUE, simplify = TRUE)

      if (is.list(itemPars) && "items" %in% names(itemPars)) {
        itemPars <- itemPars$items
      }

      itemPars <- as.data.frame(itemPars)

      if (!("g" %in% colnames(itemPars)))
        next

      x <- itemPars[, "g"]
      x <- x[!is.na(x)]

      if (length(x) <= 1)
        next

      modeValue <- as.numeric(names(which.max(table(round(x, 2)))))

      row <- data.frame(
        estimator = unique(mirt::extract.mirt(mod, "itemtype")),
        n = length(x),

        M  = mean(x, na.rm = TRUE),
        Md = median(x, na.rm = TRUE),
        Mo = modeValue,
        Min = min(x, na.rm = TRUE),
        Max = max(x, na.rm = TRUE),

        SD  = sd(x, na.rm = TRUE),
        MAD = mad(x, na.rm = TRUE),

        Q25 = quantile(x, .25, na.rm = TRUE),
        Q75 = quantile(x, .75, na.rm = TRUE),

        stringsAsFactors = FALSE
      )

      itemGuessData <- rbind(itemGuessData, row)
    }

    if (nrow(itemGuessData) == 0) {

      mesoContainer[["itemGuessTable"]] <- NULL

    } else {

      keepCols <- c("estimator", "n")

      if (options$guess_central)
        keepCols <- c(keepCols, "M", "Md", "Mo")

      if (options$guess_dispersion)
        keepCols <- c(keepCols, "SD", "MAD", "Min", "Max")

      if (options$guess_quant)
        keepCols <- c(keepCols, "Q25", "Q75")

      itemGuessData <- itemGuessData[, keepCols, drop = FALSE]

      itemGuessTable <- createJaspTable("Guessing parameters")

      itemGuessTable$addColumnInfo("estimator", "Model", "string")
      itemGuessTable$addColumnInfo("n", "N", "number")

      if (options$guess_central) {
        itemGuessTable$addColumnInfo("M", "Mean", "number")
        itemGuessTable$addColumnInfo("Md", "Median", "number")
        itemGuessTable$addColumnInfo("Mo", "Mode", "number")
      }

      if (options$guess_dispersion) {
        itemGuessTable$addColumnInfo("SD", "SD", "number")
        itemGuessTable$addColumnInfo("MAD", "MAD", "number")
        itemGuessTable$addColumnInfo("Min", "Minimum", "number")
        itemGuessTable$addColumnInfo("Max", "Maximum", "number")
      }

      if (options$guess_quant) {
        itemGuessTable$addColumnInfo("Q25", "25% Quartile", "number")
        itemGuessTable$addColumnInfo("Q75", "75% Quartile", "number")
      }

      itemGuessTable$setData(itemGuessData)

      mesoContainer[["itemGuessTable"]] <- itemGuessTable
    }
  }


    # ------------------------------------------------------------
    # Item fit: Tabelle, Summary, Histogramme
    # ------------------------------------------------------------

  itemFitData <- data.frame()
  itemFitSummary <- data.frame()

  showItemFit <- any(c(
    options$infit,
    options$outfit,
    options$infitz,
    options$outfitz
  ))

  if (!showItemFit) {

    mesoContainer[["itemFitTable"]] <- NULL
    mesoContainer[["itemFitSummaryTable"]] <- NULL
    mesoContainer[["infitSummaryTable"]] <- NULL
    mesoContainer[["outfitSummaryTable"]] <- NULL
    mesoContainer[["zinfitSummaryTable"]] <- NULL
    mesoContainer[["zoutfitSummaryTable"]] <- NULL

  } else {

    for (m in modelNames) {

      mod <- .getModelObject(
        m,
        modelrasch,
        model1pl,
        model2pl,
        model3pl,
        model3plu,
        model4pl,
        model5pl
      )

      fit <- tryCatch(
        mirt::itemfit(mod, fit_stats = "infit"),
        error = function(e) NULL
      )

      if (is.null(fit)) next
      fit <- as.data.frame(fit)

      required <- c("item", "infit", "outfit", "z.infit", "z.outfit")
      if (!all(required %in% names(fit))) next

      # ------------------------------------------------------------
      # RAW TABLE
      # ------------------------------------------------------------
      rawRow <- data.frame(
        model = m,
        item = fit$item,

        infit = if (isTRUE(options$infit)) fit$infit else NA,
        outfit = if (isTRUE(options$outfit)) fit$outfit else NA,
        z.infit = if (isTRUE(options$infitz)) fit$z.infit else NA,
        z.outfit = if (isTRUE(options$outfitz)) fit$z.outfit else NA,

        stringsAsFactors = FALSE
      )

      itemFitData <- rbind(itemFitData, rawRow)

      # ------------------------------------------------------------
      # SUMMARY STATS HELPERS
      # ------------------------------------------------------------

    }

    # ------------------------------------------------------------
    # TABLE 1: RAW ITEM FIT
    # ------------------------------------------------------------
    if (nrow(itemFitData) > 0) {

      itemFitTable <- createJaspTable("Item Fit (Raw)")

      itemFitTable$addColumnInfo("model", "Model", "string")
      itemFitTable$addColumnInfo("item", "Item", "string")

      keepCols <- c("model", "item")

      if (isTRUE(options$infit)) {
        itemFitTable$addColumnInfo("infit", "Infit", "number")
        keepCols <- c(keepCols, "infit")
      }

      if (isTRUE(options$outfit)) {
        itemFitTable$addColumnInfo("outfit", "Outfit", "number")
        keepCols <- c(keepCols, "outfit")
      }

      if (isTRUE(options$infitz)) {
        itemFitTable$addColumnInfo("z.infit", "z Infit", "number")
        keepCols <- c(keepCols, "z.infit")
      }

      if (isTRUE(options$outfitz)) {
        itemFitTable$addColumnInfo("z.outfit", "z Outfit", "number")
        keepCols <- c(keepCols, "z.outfit")
      }

      itemFitTable$setData(
        itemFitData[, keepCols, drop = FALSE]
      )

      mesoContainer[["itemFitTable"]] <- itemFitTable
    }

    # ------------------------------------------------------------
    # TABLE 2: SUMMARY
    # ------------------------------------------------------------

    getStats <- function(x) {

      x <- na.omit(x)

      if (length(x) == 0) {
        return(data.frame(
          M = NA_real_,
          Md = NA_real_,
          Mo = NA_real_,
          SD = NA_real_,
          MAD = NA_real_,
          Min = NA_real_,
          Max = NA_real_,
          Q25 = NA_real_,
          Q75 = NA_real_
        ))
      }

      modeFun <- function(v) {
        v <- round(v, 3)
        ux <- unique(v)
        ux[which.max(tabulate(match(v, ux)))]
      }

      data.frame(
        M = mean(x),
        Md = median(x),
        Mo = modeFun(x),
        SD = sd(x),
        MAD = mad(x),
        Min = min(x),
        Max = max(x),
        Q25 = quantile(x, 0.25),
        Q75 = quantile(x, 0.75)
      )
    }


    if (isTRUE(options$infit)) {

      infitSummary <- data.frame()

      for (m in modelNames) {

        mod <- .getModelObject(m, modelrasch, model1pl, model2pl,
                               model3pl, model3plu, model4pl, model5pl)

        fit <- tryCatch(mirt::itemfit(mod, fit_stats = "infit"), error = function(e) NULL)
        if (is.null(fit)) next

        stats <- getStats(fit$infit)

        infitSummary <- rbind(infitSummary,
                              data.frame(model = m, n = length(fit$infit), stats)
        )
      }

      if (nrow(infitSummary) > 0) {

        infitTable <- createJaspTable("Infit Summary")

        infitTable$addColumnInfo("model", "Model", "string")
        infitTable$addColumnInfo("n", "N", "number")

        infitTable$addColumnInfo("M", "Mean", "number")
        infitTable$addColumnInfo("Md", "Median", "number")
        infitTable$addColumnInfo("Mo", "Mode", "number")
        infitTable$addColumnInfo("SD", "SD", "number")
        infitTable$addColumnInfo("MAD", "MAD", "number")
        infitTable$addColumnInfo("Min", "Min", "number")
        infitTable$addColumnInfo("Max", "Max", "number")
        infitTable$addColumnInfo("Q25", "25%", "number")
        infitTable$addColumnInfo("Q75", "75%", "number")

        infitTable$setData(infitSummary)

        mesoContainer[["infitSummaryTable"]] <- infitTable
      }
    } else {

      mesoContainer[["infitSummaryTable"]] <- NULL
    }

    if (isTRUE(options$outfit)) {

      outfitSummary <- data.frame()

      for (m in modelNames) {

        mod <- .getModelObject(m, modelrasch, model1pl, model2pl,
                               model3pl, model3plu, model4pl, model5pl)

        fit <- tryCatch(mirt::itemfit(mod, fit_stats = "infit"), error = function(e) NULL)
        if (is.null(fit)) next

        stats <- getStats(fit$outfit)

        outfitSummary <- rbind(outfitSummary,
                               data.frame(model = m, n = length(fit$outfit), stats)
        )
      }

      if (nrow(outfitSummary) > 0) {

        outfitTable <- createJaspTable("Outfit Summary")

        outfitTable$addColumnInfo("model", "Model", "string")
        outfitTable$addColumnInfo("n", "N", "number")

        outfitTable$addColumnInfo("M", "Mean", "number")
        outfitTable$addColumnInfo("Md", "Median", "number")
        outfitTable$addColumnInfo("Mo", "Mode", "number")
        outfitTable$addColumnInfo("SD", "SD", "number")
        outfitTable$addColumnInfo("MAD", "MAD", "number")
        outfitTable$addColumnInfo("Min", "Min", "number")
        outfitTable$addColumnInfo("Max", "Max", "number")
        outfitTable$addColumnInfo("Q25", "25%", "number")
        outfitTable$addColumnInfo("Q75", "75%", "number")

        outfitTable$setData(outfitSummary)

        mesoContainer[["outfitSummaryTable"]] <- outfitTable
      }
    } else {

      mesoContainer[["outfitSummaryTable"]] <- NULL
    }


    if (isTRUE(options$infitz)) {

      zinfitSummary <- data.frame()

      for (m in modelNames) {

        mod <- .getModelObject(m, modelrasch, model1pl, model2pl,
                               model3pl, model3plu, model4pl, model5pl)

        fit <- tryCatch(mirt::itemfit(mod, fit_stats = "infit"), error = function(e) NULL)
        if (is.null(fit)) next

        stats <- getStats(fit$z.infit)

        zinfitSummary <- rbind(zinfitSummary,
                               data.frame(model = m, n = length(fit$z.infit), stats)
        )
      }

      if (nrow(zinfitSummary) > 0) {

        zinfitTable <- createJaspTable("z-Infit Summary")

        zinfitTable$addColumnInfo("model", "Model", "string")
        zinfitTable$addColumnInfo("n", "N", "number")

        zinfitTable$addColumnInfo("M", "Mean", "number")
        zinfitTable$addColumnInfo("Md", "Median", "number")
        zinfitTable$addColumnInfo("Mo", "Mode", "number")
        zinfitTable$addColumnInfo("SD", "SD", "number")
        zinfitTable$addColumnInfo("MAD", "MAD", "number")
        zinfitTable$addColumnInfo("Min", "Min", "number")
        zinfitTable$addColumnInfo("Max", "Max", "number")
        zinfitTable$addColumnInfo("Q25", "25%", "number")
        zinfitTable$addColumnInfo("Q75", "75%", "number")
        zinfitTable$setData(zinfitSummary)

        mesoContainer[["zinfitSummaryTable"]] <- zinfitTable
      }
    } else {

      mesoContainer[["zinfitSummaryTable"]] <- NULL
    }




    if (isTRUE(options$outfitz)) {

      zoutfitSummary <- data.frame()

      for (m in modelNames) {

        mod <- .getModelObject(m, modelrasch, model1pl, model2pl,
                               model3pl, model3plu, model4pl, model5pl)

        fit <- tryCatch(mirt::itemfit(mod, fit_stats = "infit"), error = function(e) NULL)
        if (is.null(fit)) next

        stats <- getStats(fit$z.outfit)

        zoutfitSummary <- rbind(zoutfitSummary,
                                data.frame(model = m, n = length(fit$z.outfit), stats)
        )
      }

      if (nrow(zoutfitSummary) > 0) {

        zoutfitTable <- createJaspTable("z-Outfit Summary")

        zoutfitTable$addColumnInfo("model", "Model", "string")
        zoutfitTable$addColumnInfo("n", "N", "number")

        zoutfitTable$addColumnInfo("M", "Mean", "number")
        zoutfitTable$addColumnInfo("Md", "Median", "number")
        zoutfitTable$addColumnInfo("Mo", "Mode", "number")
        zoutfitTable$addColumnInfo("SD", "SD", "number")
        zoutfitTable$addColumnInfo("MAD", "MAD", "number")
        zoutfitTable$addColumnInfo("Min", "Min", "number")
        zoutfitTable$addColumnInfo("Max", "Max", "number")
        zoutfitTable$addColumnInfo("Q25", "25%", "number")
        zoutfitTable$addColumnInfo("Q75", "75%", "number")


        if (isTRUE(options$outfitz)) {
          zoutfitTable$setData(zoutfitSummary)
        }

        mesoContainer[["zoutfitSummaryTable"]] <- zoutfitTable
      }
    } else {

      mesoContainer[["zoutfitSummaryTable"]] <- NULL

    }

  }




    # ------------------------------------------------------------
    # Item-test correlation: nur Tabelle
    # ------------------------------------------------------------
  if (isTRUE(options$showitemtestcorr)) {

    alphaObj <- try(
      psych::alpha(dat[, itemNames]),
      silent = TRUE
    )

    if (!inherits(alphaObj, "try-error") &&
        !is.null(alphaObj) &&
        !is.null(alphaObj$item.stats)) {

      itemtestcorrData <- data.frame(
        item  = rownames(alphaObj$item.stats),
        raw.r = alphaObj$item.stats$raw.r,
        r.cor = alphaObj$item.stats$r.cor,
        stringsAsFactors = FALSE
      )

      if (nrow(itemtestcorrData) > 0) {

        itemtestcorrTable <- createJaspTable("Item-Test Correlations")

        itemtestcorrTable$addColumnInfo("item", "Item", "string")
        itemtestcorrTable$addColumnInfo("raw.r", "Item test corr", "number")
        itemtestcorrTable$addColumnInfo("r.cor", "Corrected item test corr", "number")

        itemtestcorrTable$setData(itemtestcorrData)

        mesoContainer[["itemtestcorr"]] <- itemtestcorrTable

      } else {

        mesoContainer[["itemtestcorr"]] <- NULL

      }

    } else {

      mesoContainer[["itemtestcorr"]] <- NULL

    }

  } else {

    mesoContainer[["itemtestcorr"]] <- NULL

  }



  # ============================================================
  # 7. Plots and figures
  # ============================================================


  plotContainer <- .getContainer(mainContainer, "plots", "Plots and Figures")



    # ------------------------------------------------------------
    # Wright Map
    # ------------------------------------------------------------
  if (!isTRUE(options$showWrightMap)) {

    plotContainer[["wrightMaps"]] <- NULL

  } else {

    # IMPORTANT: rebuild when itemhist changes
    if (
      is.null(plotContainer[["wrightMaps"]]) ||
      isTRUE(attr(plotContainer[["wrightMaps"]], "itemhist") != isTRUE(options$itemhist))
    ) {

      plotContainer[["wrightMaps"]] <- createJaspContainer(
        gettext("Wright Maps"),
        dependencies = c(
          "showWrightMap",
          "engine",
          "itemhist"
        )
      )

      attr(plotContainer[["wrightMaps"]], "itemhist") <- isTRUE(options$itemhist)
    }

    container <- plotContainer[["wrightMaps"]]

    for (m in modelNames) {

      if (!is.null(container[[m]]))
        next

      plot <- createJaspPlot(
        title = paste0(gettext("Wright Map - "), m),
        width = 600,
        height = 500
      )

      container[[m]] <- plot

      mod <- .getModelObject(
        m,
        modelrasch,
        model1pl,
        model2pl,
        model3pl,
        model3plu,
        model4pl,
        model5pl
      )

      p <- try(
        .wrightMapFill(
          mod,
          options$engine,
          isTRUE(options$itemhist),
          flip = options$WM_flip
        ),
        silent = TRUE
      )

      if (isTryError(p))
        plot$setError(.extractErrorMessage(p))
      else
        plot$plotObject <- p
    }
  }

    # ------------------------------------------------------------
    # ItemFitPlots
    # ------------------------------------------------------------


    if (!isTRUE(options$showitemfitplot)) {

      plotContainer[["itemFitPlots"]] <- NULL

    } else {

      if (is.null(plotContainer[["itemFitPlots"]])) {

        plotContainer[["itemFitPlots"]] <- createJaspContainer(
          gettext("Item Fit Plots"),
          dependencies = c(
            "showItemFitPlot",
            "fitRange",
            "itemfitflag",
            "rasch",
            "onePL",
            "twoPL",
            "threePL",
            "threePLu",
            "fourPL",
            "fivePL"
          )
        )
      }

      container <- plotContainer[["itemFitPlots"]]

      for (m in modelNames) {

        if (!is.null(container[[m]]))
          next

        mod <- .getModelObject(
          m,
          modelrasch,
          model1pl,
          model2pl,
          model3pl,
          model3plu,
          model4pl,
          model5pl
        )

        itemFitPlot <- createJaspPlot(
          title = paste0("Item Fit Plot - ", m),
          width = 700,
          height = 500
        )

        container[[m]] <- itemFitPlot

        p <- try(
          .itemFitPlotFill(
            mod,
            fitRange = options$fitRange,
            itemfitflag = options$itemfitflag
          ),
          silent = TRUE
        )

        if (isTryError(p))
          itemFitPlot$setError(.extractErrorMessage(p))
        else
          itemFitPlot$plotObject <- p
      }
    }



    if (!isTRUE(options$showInfitOutfitScatter)) {

      plotContainer[["itemFitPlotscaterrinfitoutfit"]] <- NULL

    } else {

      if (is.null(plotContainer[["itemFitPlotscaterrinfitoutfit"]])) {

        plotContainer[["itemFitPlotscaterrinfitoutfit"]] <- createJaspContainer(
          gettext("Infit vs Outfit Scatterplot"),
          dependencies = c(
            "showInfitOutfitScatter",
            "fitRange",
            "rasch",
            "onePL",
            "twoPL",
            "threePL",
            "threePLu",
            "fourPL",
            "fivePL"
          )
        )
      }

      container <- plotContainer[["itemFitPlotscaterrinfitoutfit"]]

      for (m in modelNames) {

        if (!is.null(container[[m]]))
          next

        mod <- .getModelObject(
          m,
          modelrasch,
          model1pl,
          model2pl,
          model3pl,
          model3plu,
          model4pl,
          model5pl
        )

        scatterPlot <- createJaspPlot(
          title = paste0("Infit vs Outfit - ", m),
          width = 700,
          height = 500
        )

        container[[m]] <- scatterPlot

        p <- try(
          .itemFitInfitOutfitScatter(
            mod
          ),
          silent = TRUE
        )

        if (isTryError(p))
          scatterPlot$setError(.extractErrorMessage(p))
        else
          scatterPlot$plotObject <- p
      }
    }



  # ------------------------------------------------------------
  # Item Probability Curves
  # ------------------------------------------------------------


  if (!isTRUE(options$showprobcurve)) {

    plotContainer[["itemTracePlots"]] <- NULL

  } else {

    if (is.null(plotContainer[["itemTracePlots"]])) {

      plotContainer[["itemTracePlots"]] <- createJaspContainer(
        gettext("Item Trace Plots"),
        dependencies = c(
          "showprobcurve",
          "var_dichotom",
          "var_icc",
          "rasch",
          "onePL",
          "twoPL",
          "threePL",
          "threePLu",
          "fourPL",
          "fivePL"
        )
      )
    }

    container <- plotContainer[["itemTracePlots"]]

    for (m in modelNames) {

      if (!is.null(container[[m]]))
        next

      mod <- .getModelObject(
        m,
        modelrasch,
        model1pl,
        model2pl,
        model3pl,
        model3plu,
        model4pl,
        model5pl
      )

      tracePlot <- createJaspPlot(
        title = paste0("Item Probability Curves - ", m),
        width = 700,
        height = 500
      )

      container[[m]] <- tracePlot


      p <- try(
        .itemTracePlotFill(
          mod       = mod,
          itemNames = options$var_icc,
          theta_range = c(-4, 4)
        ),
        silent = TRUE
      )

      if (isTryError(p))
        tracePlot$setError(.extractErrorMessage(p))
      else
        tracePlot$plotObject <- p
    }
  }



  if (!isTRUE(options$showICCs)) {

    plotContainer[["itemInformationPlots"]] <- NULL

  } else {

    if (is.null(plotContainer[["itemInformationPlots"]])) {

      plotContainer[["itemInformationPlots"]] <- createJaspContainer(
        gettext("Item Information Curves"),
        dependencies = c(
          "showICCs",
          "ICC_SE_scale_factor",
          "var_icc",
          "showICCs_SE",
          "var_dichotom",
          "rasch",
          "onePL",
          "twoPL",
          "threePL",
          "threePLu",
          "fourPL",
          "fivePL"
        )
      )
    }

    container <- plotContainer[["itemInformationPlots"]]

    for (m in modelNames) {

      if (!is.null(container[[m]]))
        next

      mod <- .getModelObject(
        m,
        modelrasch,
        model1pl,
        model2pl,
        model3pl,
        model3plu,
        model4pl,
        model5pl
      )

      infoPlot <- createJaspPlot(
        title = paste0("Item Information Curves - ", m),
        width = 700,
        height = 500
      )

      container[[m]] <- infoPlot

      p <- try(
        .itemInformationPlotFill(
          mod       = mod,
          itemNames = options$var_icc,
          theta_range = c(-4, 4),
          showSE = isTRUE(options$showICCs_SE),
          scale_factor = options$ICC_SE_scale_factor
        ),
        silent = TRUE
      )

      if (isTryError(p))
        infoPlot$setError(.extractErrorMessage(p))
      else
        infoPlot$plotObject <- p
    }
  }


  if (!isTRUE(options$showstackedICCTCC)) {

    plotContainer[["stackedICCTCC"]] <- NULL

  } else {

    if (is.null(plotContainer[["stackedICCTCC"]])) {

      plotContainer[["stackedICCTCC"]] <- createJaspContainer(
        gettext("Item and Test Information Curves"),
        dependencies = c(
          "showstackedICCTCC",
          "var_icc",
          "showstackedICCTCC_SE",
          "var_dichotom",
          "rasch",
          "onePL",
          "twoPL",
          "threePL",
          "threePLu",
          "fourPL",
          "fivePL"
        )
      )
    }

    container <- plotContainer[["stackedICCTCC"]]

    for (m in modelNames) {

      if (!is.null(container[[m]]))
        next

      mod <- .getModelObject(
        m,
        modelrasch,
        model1pl,
        model2pl,
        model3pl,
        model3plu,
        model4pl,
        model5pl
      )

      plot <- createJaspPlot(
        title = paste0("IIC + TIC - ", m),
        width = 700,
        height = 500
      )

      container[[m]] <- plot

      p <- try(
        .itemInformationStackedPlotFill(
          mod,
          options$var_icc,
          showSE  = isTRUE(options$showstackedICCTCC_SE)
          ),
        silent = TRUE
      )

      if (isTryError(p))
        plot$setError(.extractErrorMessage(p))
      else
        plot$plotObject <- p
    }
  }


  if (!isTRUE(options$showstackedICCTCC)) {

    plotContainer[["ticPlots"]] <- NULL

  } else {

    if (is.null(plotContainer[["ticPlots"]])) {

      plotContainer[["ticPlots"]] <- createJaspContainer(
        gettext("Test Information Curves"),
        dependencies = c(
          "showstackedICCTCC",
          "var_icc",
          "TCC_SE_scale_factor",
          "showstackedICCTCC_SE",
          "var_dichotom",
          "rasch",
          "onePL",
          "twoPL",
          "threePL",
          "threePLu",
          "fourPL",
          "fivePL"
        )
      )
    }

    container <- plotContainer[["ticPlots"]]

    for (m in modelNames) {

      if (!is.null(container[[m]]))
        next

      mod <- .getModelObject(
        m,
        modelrasch,
        model1pl,
        model2pl,
        model3pl,
        model3plu,
        model4pl,
        model5pl
      )

      plot <- createJaspPlot(
        title = paste0("TIC - ", m),
        width = 700,
        height = 500
      )

      container[[m]] <- plot

      p <- try(
        .itemInformationTICPlotFill(
          mod,
          options$var_icc,
          showSE = isTRUE(options$showstackedICCTCC_SE),
          scale_factor = options$TCC_SE_scale_factor
        ),
        silent = TRUE
      )

      if (isTryError(p))
        plot$setError(.extractErrorMessage(p))
      else
        plot$plotObject <- p
    }
  }


  # ============================================================
  # DIF
  # ============================================================

  difContainer <- .getContainer(mainContainer, "dif", "DIF")

  showDIF <- any(c(
    options$dif_mh,
    options$dif_tid,
    options$dif_std,
    options$dif_logistic,
    options$dif_sibtest,
    options$dif_bd,
    options$dif_lord,
    options$dif_raju
  ))

  if (!showDIF) {

    difContainer[["mhTable"]]        <- NULL
    difContainer[["tidTable"]]       <- NULL
    difContainer[["stdTable"]]       <- NULL
    difContainer[["logisticTable"]]  <- NULL
    difContainer[["sibtestTable"]]   <- NULL
    difContainer[["bdTable"]]        <- NULL
    difContainer[["lordTable"]]      <- NULL
    difContainer[["rajuTable"]]      <- NULL

  } else {

    if (!.isAssigned(options$var_dif)) {
      .addHtmlNote(difContainer, "difNote", "Please select a grouping variable for DIF.")
      return()
    }

    items <- as.data.frame(dat)
    groupVar <- dataset[[options$var_dif]]
    groupVar <- as.factor(groupVar)

    keep <- !is.na(groupVar) & complete.cases(items)
    items <- items[keep, , drop = FALSE]
    groupVar <- droplevels(groupVar[keep])

    if (nlevels(groupVar) != 2) {
      .addHtmlNote(
        difContainer,
        "difNote2",
        "DIF analyses require exactly two groups here."
      )
      return()
    }

    focalName <- levels(groupVar)[1]

    lordRajuModel <- .difLordRajuModel(modelNames)

    # ----------------------------------------------------------
    # Mantel-Haenszel
    # ----------------------------------------------------------
    if (isTRUE(options$dif_mh)) {

      mhRes <- try(
        .difMHFill(
          items,
          groupVar,
          focalName
        ),
        silent = TRUE
      )

      if (isTryError(mhRes)) {

        difContainer[["mhTable"]] <- NULL

      } else {

        mhTable <- createJaspTable(
          "Mantel-Haenszel DIF"
        )

        mhTable$addColumnInfo(
          "item",
          "Item",
          "string"
        )

        mhTable$addColumnInfo(
          "MH",
          "MH Statistic",
          "number"
        )

        mhTable$addColumnInfo(
          "p.value",
          "p-value",
          "number"
        )

        mhTable$addColumnInfo(
          "alphaMH",
          "Common Odds Ratio",
          "number"
        )

        mhTable$addColumnInfo(
          "varLambda",
          "Variance Log Odds Ratio",
          "number"
        )

        mhTable$addColumnInfo(
          "DIF",
          "DIF Detected",
          "string"
        )

        mhTable$setData(mhRes)

        difContainer[["mhTable"]] <- mhTable
      }

    } else {

      difContainer[["mhTable"]] <- NULL

    }

    # ----------------------------------------------------------
    # TID
    # ----------------------------------------------------------
    if (isTRUE(options$dif_tid)) {

      tidRes <- try(
        .difTIDFill(items, groupVar, focalName),
        silent = TRUE
      )

      if (isTryError(tidRes) || is.null(tidRes)) {
        difContainer[["tidTable"]] <- NULL
      } else {
        tidTable <- createJaspTable("TID DIF")
        tidTable$addColumnInfo("item", "Item", "string")
        tidTable$addColumnInfo("statistic", "TID", "number")
        tidTable$addColumnInfo("p.value", "p-value", "number")
        tidTable$addColumnInfo("effect", "Effect", "number")
        tidTable$addColumnInfo("threshold", "Threshold", "number")
        tidTable$addColumnInfo("DIF", "DIF", "string")
        tidTable$setData(tidRes)
        difContainer[["tidTable"]] <- tidTable
      }

    } else {
      difContainer[["tidTable"]] <- NULL
    }

    # ----------------------------------------------------------
    # Standardization
    # ----------------------------------------------------------
    if (isTRUE(options$dif_std)) {

      stdRes <- try(
        .difStdFill(items, groupVar, focalName),
        silent = TRUE
      )

      if (isTryError(stdRes)) {
        difContainer[["stdTable"]] <- NULL
      } else {
        stdTable <- createJaspTable("Standardization DIF")
        stdTable$addColumnInfo("item", "Item", "string")
        stdTable$addColumnInfo("PDIF", "P-DIF", "number")
        stdTable$addColumnInfo("stdAlpha", "Standardized Alpha", "number")
        stdTable$addColumnInfo("DIF", "DIF Detected", "string")
        stdTable$setData(stdRes)
        difContainer[["stdTable"]] <- stdTable
      }

    } else {
      difContainer[["stdTable"]] <- NULL
    }

    # ----------------------------------------------------------
    # Logistic regression
    # ----------------------------------------------------------
    if (isTRUE(options$dif_logistic)) {

      logRes <- try(
        .difLogisticFill(items, groupVar, focalName),
        silent = TRUE
      )

      if (isTryError(logRes)) {
        difContainer[["logisticTable"]] <- NULL
      } else {
        logTable <- createJaspTable("Logistic Regression DIF")

        logTable$addColumnInfo("item", "Item", "string")
        logTable$addColumnInfo("Logistik", "Logistic Statistic", "number")
        logTable$addColumnInfo("p.value", "p-value", "number")
        logTable$addColumnInfo("deltaR2", "Delta R²", "number")
        logTable$addColumnInfo("DIF", "DIF Detected", "string")
        logTable$setData(logRes)
        difContainer[["logisticTable"]] <- logTable
      }

    } else {
      difContainer[["logisticTable"]] <- NULL
    }

    # ----------------------------------------------------------
    # SIBTEST
    # ----------------------------------------------------------
    if (isTRUE(options$dif_sibtest)) {

      sibRes <- try(
        .difSIBTESTFill(items, groupVar, focalName),
        silent = TRUE
      )

      if (isTryError(sibRes)) {
        difContainer[["sibtestTable"]] <- NULL
      } else {
        sibTable <- createJaspTable("SIBTEST DIF")

        sibTable$addColumnInfo("item", "Item", "string")
        sibTable$addColumnInfo("Beta", "Beta", "number")
        sibTable$addColumnInfo("SE", "SE", "number")
        sibTable$addColumnInfo("X2", "X2", "number")
        sibTable$addColumnInfo("df", "df", "number")
        sibTable$addColumnInfo("p.value", "p-value", "number")
        sibTable$addColumnInfo("DIF", "DIF Detected", "string")
        sibTable$setData(sibRes)
        difContainer[["sibtestTable"]] <- sibTable
      }

    } else {
      difContainer[["sibtestTable"]] <- NULL
    }

    # ----------------------------------------------------------
    # Breslow-Day
    # ----------------------------------------------------------
    if (isTRUE(options$dif_bd)) {

      bdRes <- try(
        .difBDFill(items, groupVar, focalName),
        silent = FALSE
      )

      if (isTryError(bdRes)) {
        difContainer[["bdTable"]] <- NULL
      } else {
        bdTable <- createJaspTable(
          "Breslow-Day DIF"
        )

        bdTable$addColumnInfo(
          "item",
          "Item",
          "string"
        )

        bdTable$addColumnInfo(
          "BD",
          "Breslow-Day Statistic",
          "number"
        )

        bdTable$addColumnInfo(
          "p.value",
          "p-value",
          "number"
        )

        bdTable$addColumnInfo(
          "DIF",
          "DIF Detected",
          "string"
        )

        bdTable$setData(bdRes)

        difContainer[["bdTable"]] <- bdTable
        bdTable$setData(bdRes)
        difContainer[["bdTable"]] <- bdTable
      }

    } else {
      difContainer[["bdTable"]] <- NULL
    }


    # ----------------------------------------------------------
    # DIF (Lord + Raju) MULTI-MODEL
    # ----------------------------------------------------------

    for (m in modelNames) {



      # ========================================================
      # LORD DIF
      # ========================================================
      if (isTRUE(options$dif_lord)) {


        if (m %in% c("3PL","3PLu", "4PL", "5PL")) {
          stop(paste("Model not supported for DIF:", m))
        }

        # --------------------------------------------------------
        # GET MODEL (mirt object)
        # --------------------------------------------------------
        mod <- .getModelObject(
          m,
          modelrasch,
          model1pl,
          model2pl,
          model3pl,
          model3plu,
          model4pl,
          model5pl
        )

        if (m %in% c("3PL","3PLu", "4PL", "5PL")) {
          stop(paste("Model not supported for DIF:", m))
        }



        # --------------------------------------------------------
        # SKIP IF INVALID MODEL
        # --------------------------------------------------------
        #if (is.null(mod))
          #next


        lordRes <- try(
          difR::difLord(
            Data = items,
            group = groupVar,
            focal.name = focalName,
            model = m   # <<<<<< WICHTIG: STRING, NICHT mod
          ),
          silent = FALSE
        )

        #if (!inherits(lordRes, "try-error")) {

          nItems <- length(lordRes$names)
          difFlag <- rep("No", nItems)

          if (!is.null(lordRes$DIFitems)) {
            difFlag[as.integer(lordRes$DIFitems)] <- "Yes"
          }

          lordTable <- createJaspTable(paste("Lord DIF", m))

          lordTable$addColumnInfo("item", "Item", "string")
          lordTable$addColumnInfo("LordChi", "Lord Chi-square", "number")
          lordTable$addColumnInfo("p.value", "p-value", "number")
          lordTable$addColumnInfo("DIF", "DIF Detected", "string")

          lordTable$setData(
            data.frame(
              item    = lordRes$names,
              LordChi = as.numeric(lordRes$LordChi),
              p.value = as.numeric(lordRes$p.value),
              DIF     = difFlag,
              stringsAsFactors = FALSE
            )
          )

          difContainer[[paste0("lordTable_", m)]] <- lordTable
        #}
      }

      # ========================================================
      # RAJU DIF
      # ========================================================
      if (isTRUE(options$dif_raju)) {

        if (m %in% c("3PL","3PLu", "4PL", "5PL")) {
          stop(paste("Model not supported for DIF:", m))
        }


        # --------------------------------------------------------
        # GET MODEL (mirt object)
        # --------------------------------------------------------
        mod <- .getModelObject(
          m,
          modelrasch,
          model1pl,
          model2pl,
          model3pl,
          model3plu,
          model4pl,
          model5pl
        )

        if (m %in% c("3PL","3PLu", "4PL", "5PL")) {
          stop(paste("Model not supported for DIF:", m))
        }

        # --------------------------------------------------------
        # SKIP IF INVALID MODEL
        # --------------------------------------------------------
        if (is.null(mod))
          next

        rajuRes <- try(
          difR::difRaju(
            Data = items,
            group = groupVar,
            focal.name = focalName,
            model = m   # <<<<<< WICHTIG: STRING
          ),
          silent = TRUE
        )

        if (!inherits(rajuRes, "try-error")) {

          nItems <- length(rajuRes$names)
          difFlag <- rep("No", nItems)

          if (!is.null(rajuRes$DIFitems)) {
            difFlag[as.integer(rajuRes$DIFitems)] <- "Yes"
          }

          rajuTable <- createJaspTable(paste("Raju DIF", m))

          rajuTable$addColumnInfo("item", "Item", "string")
          rajuTable$addColumnInfo("RajuZ", "Raju Z", "number")
          rajuTable$addColumnInfo("p.value", "p-value", "number")
          rajuTable$addColumnInfo("DIF", "DIF Detected", "string")

          rajuTable$setData(
            data.frame(
              item    = rajuRes$names,
              RajuZ   = as.numeric(rajuRes$RajuZ),
              p.value = as.numeric(rajuRes$p.value),
              DIF     = difFlag,
              stringsAsFactors = FALSE
            )
          )

          difContainer[[paste0("rajuTable_", m)]] <- rajuTable
        }
      }
    }

  }


  # -----
  # IRTsimple DIF
  # -----




  ## ==========================================================
  ## Common preparation for DIF table and DIF plots
  ## ==========================================================

  if (isTRUE(options$dif_IRTSimple) || isTRUE(options$DIF_plot)) {

    groupVar <- as.factor(dataset[[options$var_dif]])

    items <- as.data.frame(dat)

    keep <- !is.na(groupVar) & complete.cases(items)

    items <- items[keep, , drop = FALSE]
    groupVar <- droplevels(groupVar[keep])

    if (nlevels(groupVar) == 2) {
      focal <- levels(groupVar)[1]
      reference <- levels(groupVar)[2]
    }
  }

  ## ==========================================================
  ## Simple DIF (IRT) Tabelle
  ## ==========================================================

  if (isTRUE(options$dif_IRTSimple)) {

    if (nlevels(groupVar) != 2) {

      .addHtmlNote(
        difContainer,
        "difNote2",
        "DIF analyses require exactly two groups."
      )

    } else {

      difRows <- list()

      for (m in modelNames) {

        mod <- .getModelObject(
          m,
          model1pl,
          model2pl,
          model3pl,
          model3plu,
          model4pl,
          model5pl
        )

        mod_focal <- try(
          mirt::mirt(
            data = items[groupVar == levels(groupVar)[1], , drop = FALSE],
            itemtype = mod,
            method = enginemethod,
            SE = TRUE
          ),
          silent = TRUE
        )

        mod_ref <- try(
          mirt::mirt(
            data = items[groupVar == levels(groupVar)[2], , drop = FALSE],
            itemtype = mod,
            method = enginemethod,
            SE = TRUE
          ),
          silent = TRUE
        )

        if (inherits(mod_focal, "try-error") ||
            inherits(mod_ref, "try-error"))
          next

        ## ---------------------------
        ## Extract parameters
        ## ---------------------------

        pars_focal <- mirt::coef(
          mod_focal,
          IRTpars = TRUE,
          simplify = FALSE
        )

        pars_ref <- mirt::coef(
          mod_ref,
          IRTpars = TRUE,
          simplify = FALSE
        )

        pars_focal <- pars_focal[
          setdiff(names(pars_focal), "GroupPars")
        ]

        pars_ref <- pars_ref[
          setdiff(names(pars_ref), "GroupPars")
        ]

        common_items <- intersect(
          names(pars_focal),
          names(pars_ref)
        )

        if (length(common_items) == 0)
          next

        param_name <-
          if ("b" %in% colnames(pars_focal[[common_items[1]]])) {
            "b"
          } else if ("d" %in% colnames(pars_focal[[common_items[1]]])) {
            "d"
          } else {
            stop("Neither 'b' nor 'd' found.")
          }

        ## Difficulties

        b_focal <- sapply(common_items, function(it) {
          pars_focal[[it]]["par", param_name]
        })

        b_ref <- sapply(common_items, function(it) {
          pars_ref[[it]]["par", param_name]
        })

        ## Standard errors

        se_focal <- sapply(common_items, function(it) {

          mat <- pars_focal[[it]]

          (mat["CI_97.5", param_name] -
              mat["CI_2.5", param_name]) /
            (2 * stats::qnorm(.975))
        })

        se_ref <- sapply(common_items, function(it) {

          mat <- pars_ref[[it]]

          (mat["CI_97.5", param_name] -
              mat["CI_2.5", param_name]) /
            (2 * stats::qnorm(.975))
        })

        ## Center

        b_focal <- b_focal - mean(b_focal, na.rm = TRUE)
        b_ref   <- b_ref   - mean(b_ref,   na.rm = TRUE)

        ## DIF statistics

        diff <- b_focal - b_ref

        se_pooled <- sqrt((se_focal^2 + se_ref^2) / 2)

        std_diff <- diff / se_pooled

        z_diff <- diff / sqrt(se_focal^2 + se_ref^2)

        difRows[[m]] <- data.frame(
          model = m,
          item = common_items,
          difficulty_focal = b_focal,
          se_focal = se_focal,
          difficulty_reference = b_ref,
          se_reference = se_ref,
          se_pooled = se_pooled,
          difference = diff,
          standardized_difference = std_diff,
          z_difference = z_diff,
          stringsAsFactors = FALSE
        )
      }

      difData <- do.call(rbind, difRows)

      if (is.null(difData) || nrow(difData) == 0) {

        difContainer[["difSimpleTable"]] <- NULL

      } else {

        tab <- createJaspTable("Simple DIF (IRT)")

        tab$addColumnInfo("model", "Model", "string")
        tab$addColumnInfo("item", "Item", "string")

        tab$addColumnInfo(
          "difficulty_focal",
          paste0("Difficulty (", focal, ")"),
          "number"
        )

        tab$addColumnInfo(
          "se_focal",
          paste0("SE (", focal, ")"),
          "number"
        )

        tab$addColumnInfo(
          "difficulty_reference",
          paste0("Difficulty (", reference, ")"),
          "number"
        )

        tab$addColumnInfo(
          "se_reference",
          paste0("SE (", reference, ")"),
          "number"
        )

        tab$addColumnInfo("se_pooled", "Pooled SE", "number")
        tab$addColumnInfo("difference", "Difference", "number")
        tab$addColumnInfo("standardized_difference", "Std. Difference", "number")
        tab$addColumnInfo("z_difference", "z", "number")

        tab$setData(difData)

        difContainer[["difSimpleTable"]] <- tab
      }
    }

  } else {

    difContainer[["difSimpleTable"]] <- NULL
  }

  ## ==========================================================
  ## DIF-Plots
  ## ==========================================================

  if (!isTRUE(options$DIF_plot)) {

    plotContainer[["difPlots"]] <- NULL

  } else {

    if (nlevels(groupVar) != 2) {

      .addHtmlNote(
        difContainer,
        "difNote2",
        "DIF analyses require exactly two groups."
      )

    } else {

      if (is.null(plotContainer[["difPlots"]])) {

        plotContainer[["difPlots"]] <- createJaspContainer(
          gettext("DIF Plots"),
          dependencies = c(
            "DIF_plot",
            "var_dif"
          )
        )
      }

      container <- plotContainer[["difPlots"]]

      for (m in modelNames) {

        container[[m]] <- createJaspPlot(
          title = paste0(gettext("DIF Plot - "), m),
          width = 600,
          height = 600
        )

        mod <- .getModelObject(
          m,
          modelrasch,
          model1pl,
          model2pl,
          model3pl,
          model3plu,
          model4pl,
          model5pl
        )

        p <- try(

          .difSimplePlot(
            model = m,
            items = items,
            groupVar = groupVar,
            enginemethod = enginemethod,
            focal = focal,
            reference = reference,
            z = as.numeric(options$DIF_plot_CI)
          ),

          silent = TRUE
        )

        if (inherits(p, "try-error"))
          container[[m]]$setError(.extractErrorMessage(p))
        else
          container[[m]]$plotObject <- p
      }
    }
  }




  return()
}
