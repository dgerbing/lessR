.bc.plotly <-
function(x, x_name, y_name, by_name, x_lab, y_lab,
         fill, border, opacity = NULL,
         beside, horiz, ax, gridT, digits_d, main=NULL,
         labels=c("%", "input", "prop", "off"),
         labels_size = 12,
         labels_color = NULL,
         labels_autocontrast = TRUE,
         style_opts = .plotly_style()) {

  # did the caller actually supply labels= ?
  missing.labels <- missing(labels)

  labels <- match.arg(labels)
  alpha.fill <- if (is.null(opacity)) 0.92 else as.numeric(opacity)

  # labels_size arrives as a Base R cex value (e.g. 0.75); convert to pixels
  labels_size <- max(8, round(labels_size * 13))

  # Show % lines in hover only when data are counts (i.e., user did NOT
  # explicitly pass labels="input", which signals means / deviations).
  # missing.labels=TRUE covers the 1-D default path that overrides to "input"
  # for tabulated counts — percentages are still meaningful there.
  show.pct.hover <- missing.labels || labels != "input"

  .row_customdata <- function(a, b = NULL) {
    a <- as.numeric(a)
    if (is.null(b)) unname(lapply(a, function(z) c(z)))
    else {
      b <- as.numeric(b)
      unname(Map(function(z1, z2) c(z1, z2), a, b))
    }
  }

  .pick <- function(v, nm, i) {
    v   <- as.character(v)
    nms <- names(v)
    if (!is.null(nms) && nm %in% nms) return(v[[nm]])
    if (length(v) >= i) return(v[[i]])
    if (!length(v)) return("black")
    v[[ ((i - 1L) %% length(v)) + 1L ]]
  }

  .fmt_val <- function(v, d) .fmt(v, d = d)

  # we'll capture the category order from the incoming data
  cat.vals <- NULL

  # ------------------ 1-D ------------------
  if (length(dim(x)) == 1L) {
    df <- setNames(data.frame(names(x), as.numeric(x), check.names = FALSE),
                   c(x_name, y_name))

    # the order of names(x) here already reflects any sort done upstream
    cat.vals <- as.character(df[[x_name]])

    total.n <- sum(df[[y_name]], na.rm = TRUE)
    share   <- if (total.n > 0) df[[y_name]] / total.n else rep(NA_real_, nrow(df))

    # only force "input" when the user did NOT specify labels=
    if (missing.labels) {
      labels <- "input"
    }

    tick.fmt <- .get.tick.fmt(df[[y_name]], digits_d)

    pct.line <- if (show.pct.hover) "<br>% of total: %{customdata:.1%}" else ""

    hover <- if (!horiz)
      paste0(x_name, ": %{x}<br>",
             y_name, ": %{y:", tick.fmt, "}",
             pct.line, "<extra></extra>")
    else
      paste0(x_name, ": %{y}<br>",
             y_name, ": %{x:", tick.fmt, "}",
             pct.line, "<extra></extra>")

    fill.vec   <- .to_hex(rep_len(fill, nrow(df)))
    border.hex <- .to_hex(rep_len(border, nrow(df)))

    if (labels == "off") {
      txt <- rep("", nrow(df))
    } else if (labels == "input") {
      txt <- .fmt_val(df[[y_name]], digits_d)
    } else if (labels == "%") {
      txt <- sprintf("%.0f%%", 100 * share)
    } else {  # "prop"
      txt <- sprintf("%.2f", share)
    }

    if (length(labels_color)) {
      txt.col <- rep_len(.to_hex(labels_color), nrow(df))
    } else if (isTRUE(labels_autocontrast)) {
      txt.col <- vapply(fill.vec, .contrast_text_for_hex, "")
    } else {
      txt.col <- NULL
    }

    plt <- plotly::plot_ly(
      type        = "bar",
      x           = if (!horiz) df[[x_name]] else df[[y_name]],
      y           = if (!horiz) df[[y_name]] else df[[x_name]],
      orientation = if (!horiz) NULL else "h",
      marker = list(
        color   = fill.vec,
        opacity = alpha.fill,
        line    = list(color = border.hex, width = 1)
      ),
      customdata       = .row_customdata(share),
      hovertemplate    = hover,
      text             = txt,
      textposition     = "inside",
      insidetextanchor = "middle",
      textfont         = list(size = labels_size, color = txt.col),
      cliponaxis       = FALSE
    )

  } else {
    # ------------------ 2-D ------------------
    if (is.table(x)) df <- as.data.frame(x)
    else if (is.matrix(x)) df <- as.data.frame(as.table(x))
    else stop("For 2-D input, x must be a table or matrix.")

    names(df) <- c(by_name, x_name, y_name)

    # preserve row/column order of the incoming table/matrix,
    # which upstream code may already have sorted by totals
    df[[by_name]] <- factor(df[[by_name]], levels = rownames(x))
    df[[x_name]]  <- factor(df[[x_name]],  levels = colnames(x))

    cat.vals <- levels(df[[x_name]])

    # mirror 1-D behaviour: default to showing input values, not percentages,
    # when the caller did not explicitly specify labels= (e.g. means/deviations)
    if (missing.labels) labels <- "input"

    total.n <- sum(df[[y_name]], na.rm = TRUE)
    df$share_total <- if (total.n > 0) df[[y_name]] / total.n else rep(NA_real_, nrow(df))

    x.totals <- tapply(df[[y_name]], df[[x_name]], sum, na.rm = TRUE)
    x.denom  <- as.numeric(x.totals[as.character(df[[x_name]])])
    df$share_within_x <- ifelse(x.denom != 0, df[[y_name]] / x.denom, NA_real_)

    grp    <- df[[by_name]]
    groups <- levels(grp)

    tick.fmt <- .get.tick.fmt(df[[y_name]], digits_d)

    pct.lines_2d <- if (show.pct.hover)
      paste0("<br>% of ", x_name, ": %{customdata[1]:.1%}",
             "<br>% of total: %{customdata[0]:.1%}")
    else ""

    hover <- if (!horiz)
      paste0(
        x_name, ": %{x}<br>",
        by_name, ": %{fullData.name}<br>",
        y_name, ": %{y:", tick.fmt, "}",
        pct.lines_2d, "<extra></extra>"
      )
    else
      paste0(
        x_name, ": %{y}<br>",
        by_name, ": %{fullData.name}<br>",
        y_name, ": %{x:", tick.fmt, "}",
        pct.lines_2d, "<extra></extra>"
      )

    plt <- plotly::plot_ly()

    for (i in seq_along(groups)) {
      gname <- groups[i]
      rows  <- which(grp == gname)
      if (!length(rows)) next

      fill.i   <- .to_hex(.pick(fill, gname, i))
      border.i <- .to_hex(.pick(border, gname, i))

      cd.list <- .row_customdata(df$share_total[rows], df$share_within_x[rows])

      xv <- if (!horiz) df[[x_name]][rows] else df[[y_name]][rows]
      yv <- if (!horiz) df[[y_name]][rows] else df[[x_name]][rows]

      if (labels == "off") {
        txt <- rep("", length(rows))
      } else if (labels == "input") {
        txt <- .fmt_val(df[[y_name]][rows], digits_d)
      } else if (labels == "%") {
        txt <- sprintf("%.0f%%", 100 * df$share_total[rows])
      } else {  # "prop"
        txt <- sprintf("%.2f", df$share_total[rows])
      }

      if (length(labels_color)) {
        txt.col <- rep_len(.to_hex(labels_color), length(rows))
      } else if (isTRUE(labels_autocontrast)) {
        txt.col <- rep_len(.contrast_text_for_hex(fill.i), length(rows))
      } else {
        txt.col <- NULL
      }

      plt <- plotly::add_trace(
        plt,
        type        = "bar",
        x           = xv,
        y           = yv,
        orientation = if (!horiz) NULL else "h",
        name        = gname,
        legendgroup = gname,
        marker = list(
          color   = fill.i,
          opacity = alpha.fill,
          line    = list(color = border.i, width = 1)
        ),
        customdata       = cd.list,
        hovertemplate    = hover,
        text             = txt,
        textposition     = "inside",
        insidetextanchor = "middle",
        textfont         = list(size = labels_size, color = txt.col),
        cliponaxis       = FALSE
      )
    }

    plt <- plotly::layout(
      plt,
      barmode = if (beside) "group" else "stack"
    )
  }

  # --- axes & background ------------------------------------------------
  border.shapes <- plot_border()

  # unique category order taken from incoming (potentially sorted) table
  cat.array <- unique(as.character(cat.vals))

  if (horiz) {
    # categories along y-axis
    y.axis.cat <- c(
      axis_cat(x_lab),
      list(
        categoryorder = "array",
        categoryarray = cat.array
      )
    )

    plt <- plotly::layout(
      plt,
      xaxis  = axis_num(y_lab, ax$axT2, ax$axL2),
      yaxis  = y.axis.cat,
      shapes = c(x_grid(gridT), border.shapes),
      template = NULL
    )
  } else {
    # categories along x-axis
    x.axis.cat <- c(
      axis_cat(x_lab),
      list(
        categoryorder = "array",
        categoryarray = cat.array
      )
    )

    plt <- plotly::layout(
      plt,
      xaxis  = x.axis.cat,
      yaxis  = axis_num(y_lab, ax$axT1, ax$axL1),
      shapes = c(y_grid(gridT), border.shapes),
      template = NULL
    )
  }

  plt <- plotly::layout(
    plt,
    plot_bgcolor  = .to_hex(style_opts$panel_fill),
    paper_bgcolor = .to_hex(style_opts$window_fill)
  )

  if (!is.null(by_name) && nzchar(by_name)) {
    plt <- plotly::layout(
      plt,
      legend = list(
        title = list(text = by_name),
        bgcolor     = "rgba(255,255,255,0.9)",
        bordercolor = "#CCCCCC",
        borderwidth = 1
      )
    )
  }

  if (!is.null(main) && nzchar(main)) {
    plt <- plotly::layout(plt, title=list(text=main, x=0.5,
                          xanchor="center", y=0.99, yanchor="top"))
  }

  plt <- .finalize_plotly_widget(
    plt,
    kind         = "barchart",
    x_name       = x_name,
    by_name      = by_name,
    add_title    = FALSE,
    nudge_viewer = TRUE
  )

  invisible(plt)
}
