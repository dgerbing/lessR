bubble.plotly <- function(
  x, x_name, y_name, by_name, x_lab, y_lab, main = NULL,
  fill, border, opacity,
  power, radius,
  digits_d = 0,
  labels = c("%", "input", "prop", "off"),
  labels_position = "in", labels_color, labels_size,
  labels_decimals = NULL,
  label_min_px = 26,
  label_autocontrast = TRUE,
  style_opts = .plotly_style()
) {

  labels <- match.arg(labels)

  # ---------- helpers ----------
  .pick_col <- function(v, i, key) {
    if (!length(v)) return("black")
    nms <- names(v)
    if (!is.null(nms) && length(nms) && key %in% nms) return(v[[key]])
    if (length(v) >= i) return(v[[i]])
    v[[ ((i - 1L) %% length(v)) + 1L ]]
  }

  dpi <- style_opts$plotly_dpi
  bubble.diam.builder <- function(all_values, power, radius, dpi) {
    v <- pmax(0, as.numeric(all_values))
    max.ru <- max(v^power, na.rm = TRUE)
    max.px.diam <- 2 * radius * dpi
    function(vals) {
      vals <- pmax(0, as.numeric(vals))
      if (!is.finite(max.ru) || max.ru <= 0) return(rep(0, length(vals)))
      max.px.diam * (vals^power) / max.ru
    }
  }

  alpha.fill <- if (is.null(opacity)) 0.85 else as.numeric(opacity)
  if (!is.finite(alpha.fill)) alpha.fill <- 0.85
  alpha.fill <- max(0, min(1, alpha.fill))

  # ---------- data prep ----------
  one.d <- (length(dim(x)) == 0L) || (length(dim(x)) == 1L)
  if (one.d) {
    xv <- names(x)
    yv <- suppressWarnings(as.numeric(x))
    if (is.null(xv) || !length(xv)) xv <- as.character(seq_along(yv))
    df <- data.frame(..x = factor(xv, levels = xv), ..val = yv)

    n.x <- nlevels(df$..x)
    if (is.null(fill)) {
      theme <- style_opts$theme
      fill <- .color_range(.get_fill(theme), n.x)
    } else {
      fill <- .color_range(fill, n.x)
    }
  } else {
    if (is.table(x)) df <- as.data.frame(x)
    else if (is.matrix(x)) df <- as.data.frame(as.table(x))
    else stop("For 2-D bubble plot, x must be a table or matrix.")
    names(df)[1:3] <- c("..by", "..x", "..val")

    if (!is.null(rownames(x))) df$..by <- factor(df$..by, levels = rownames(x))
    else df$..by <- factor(df$..by)

    if (!is.null(colnames(x))) df$..x  <- factor(df$..x,  levels = colnames(x))
    else df$..x <- factor(df$..x)

    n.g <- nlevels(df$..by)
    if (is.null(fill)) {
      theme <- style_opts$theme
      fill <- .color_range(.get_fill(theme), n.g)
    } else {
      fill <- .color_range(fill, n.g)
    }
  }

  # ---------- shares ----------
  total <- sum(df$..val, na.rm = TRUE)
  share.tot <- if (total > 0) df$..val / total else rep(0, nrow(df))
  if (one.d) {
    share.x <- share.tot
  } else {
    col.tot <- tapply(df$..val, df$..x, sum, na.rm = TRUE)
    share.x <- df$..val / as.numeric(col.tot[as.character(df$..x)])
    share.x[!is.finite(share.x)] <- 0
  }

  custom.rows <- Map(function(xc, yc, px, pt) {
    list(xcat = as.character(xc), bycat = as.character(yc),
         pct_x = as.numeric(px), pct_tot = as.numeric(pt))
  },
  df$..x,
  if (one.d) rep("", nrow(df)) else df$..by,
  share.x, share.tot)

  # ---------- sizes & colors ----------
  diam.fun   <- bubble.diam.builder(df$..val, power, radius, dpi)
  diam.px    <- diam.fun(df$..val)
  border.hex <- .to_hex(border)
  fmt.val    <- .fmt(df$..val, d = digits_d)

  if (one.d) {
    col.map          <- setNames(rep_len(as.character(fill), n.x),
                                 levels(df$..x))
    cat.hex          <- .to_hex(unname(col.map))
    names(cat.hex)   <- names(col.map)
    cat.text.col     <- vapply(cat.hex, .contrast_text_for_hex, "",
                               USE.NAMES = TRUE)
    labels.color.vec <- unname(cat.text.col[as.character(df$..x)])
    fill.rgba        <- .maketrans_plotly(unname(col.map[as.character(df$..x)]),
                                          alpha = alpha.fill)
  } else {
    col.map <- setNames(rep_len(as.character(fill), n.g), levels(df$..by))
    grp.hex <- .to_hex(unname(col.map))
    names(grp.hex) <- names(col.map)
    grp.text.col <- vapply(grp.hex, .contrast_text_for_hex, "", USE.NAMES = TRUE)
    labels.color.vec <- unname(grp.text.col[as.character(df$..by)])
    fill.rgba <- .maketrans_plotly(unname(col.map[as.character(df$..by)]), alpha = alpha.fill)
  }

  if (length(labels_color)) {
    labels.color.vec <- rep_len(.to_hex(labels_color), length(labels.color.vec))
  } else if (!isTRUE(label_autocontrast)) {
    labels.color.vec <- rep(NA_character_, length(labels.color.vec))
  }

  # resolve decimal places for label text
  lbl.d <- if (!is.null(labels_decimals)) as.integer(labels_decimals) else as.integer(digits_d)

  if (!identical(labels, "off")) {
    if (identical(labels, "input")) {
      label.txt <- fmt.val
    } else if (identical(labels, "%")) {
      label.txt <- sprintf(paste0("%.", lbl.d, "f%%"), 100 * share.tot)
    } else {
      label.txt <- sprintf(paste0("%.", lbl.d, "f"), share.tot)
    }
    label.show <- ifelse(is.finite(diam.px) & (diam.px >= label_min_px), label.txt, "")
  } else {
    label.show <- rep("", length(fmt.val))
  }

  trace.mode <- if (identical(labels, "off")) "markers" else "markers+text"

  txt.pos  <- if (identical(tolower(as.character(labels_position[1])), "in"))
                "middle center" else "top center"
  base.size <- 12
  txt.size  <- round(base.size * (if (length(labels_size) && is.numeric(labels_size))
                                    labels_size[1] else 1), 0)

  # replace any NA label colors with a safe default
  labels.color.vec[is.na(labels.color.vec)] <- "black"
  # IMPORTANT: do NOT create an empty trace up front (can trigger axis-type warnings)
  plt <- plotly::plot_ly(
    hoverlabel = list(align = "left")
  )

  if (one.d) {

    hover <- paste0(
      x_name, ": %{customdata.xcat}",
      "<br>", y_name, ": %{hovertext}",
      "<br>% of ", x_name, ": %{customdata.pct_x:.1%}",
      "<br>% of total: %{customdata.pct_tot:.1%}<extra></extra>"
    )

    plt <- plotly::add_trace(
      plt,
      type = "scatter",
      mode = trace.mode,
      x = df$..x,
      y = rep(0, nrow(df)),                 # numeric (avoid category axis warnings)
      hovertext     = fmt.val,
      hovertemplate = hover,
      customdata    = custom.rows,
      marker = list(
        symbol   = "circle",
        size     = diam.px,
        sizemode = "diameter",
        color    = fill.rgba,
        line     = list(color = border.hex, width = 1),
        sizemin  = 12
      ),
      text         = label.show,
      textposition = txt.pos,
      textfont     = list(size = txt.size, color = labels.color.vec),
      cliponaxis   = FALSE,
      showlegend   = FALSE
    )

    # ---- vertical stem lines: bottom of plot up to base of each bubble -----
    # Self-consistent sizing: treat max bubble radius as a fixed fraction of the
    # y-range so the calculation is independent of rendered pixel height.
    # target.r = desired max-bubble radius in data units.
    # Each bubble's base is at y = -(diam.px[i]/max.diam.px) * target.r.
    target.r   <- 0.35
    max.diam   <- max(diam.px, na.rm = TRUE)
    if (!is.finite(max.diam) || max.diam <= 0) max.diam <- 1
    radius.data <- (diam.px / max.diam) * target.r   # per-bubble radius in data units
    y.top       <- target.r * 1.20                   # 20% padding above largest bubble

    seg.color   <- .to_hex(style_opts$grid_color)
    stem.shapes <- lapply(seq_len(nrow(df)), function(i) {
      list(type  = "line",
           x0    = i - 1L, x1 = i - 1L, xref = "x",
           y0    = -1, y1 = -radius.data[i], yref = "y",
           line  = list(color = seg.color, width = 1),
           layer = "below")
    })

plt <- plotly::layout(
  plt,
  xaxis = list(
    type     = "category",
    title    = list(
      text = x_lab,
      standoff = 10
    ),
    showgrid = FALSE,
    zeroline = FALSE,
    showline = TRUE,
    ticks    = "outside"
  ),
  yaxis = list(
    visible    = FALSE,
    fixedrange = TRUE,
    range      = c(-1, y.top)
  ),
  shapes   = stem.shapes,
  template = NULL
)

  } else {

    hover <- paste0(
      x_name, ": %{customdata.xcat}",
      "<br>", by_name, ": %{customdata.bycat}",
      "<br>", y_name, ": %{hovertext}",
      "<br>% of ", x_name, ": %{customdata.pct_x:.1%}",
      "<br>% of total: %{customdata.pct_tot:.1%}<extra></extra>"
    )

    by.levels <- levels(df$..by)

    for (i in seq_along(by.levels)) {
      g <- by.levels[i]
      sel <- df$..by == g
      if (!any(sel)) next

      plt <- plotly::add_trace(
        plt,
        type = "scatter",
        mode = trace.mode,
        x = df$..x[sel],
        y = df$..by[sel],
        hovertext     = fmt.val[sel],
        hovertemplate = hover,
        customdata    = custom.rows[sel],
        marker = list(
          symbol   = "circle",
          size     = diam.px[sel],
          sizemode = "diameter",
          color    = fill.rgba[sel][1],
          line     = list(color = .to_hex(.pick_col(border, i, g)), width = 1)
        ),
        text         = label.show[sel],
        textposition = txt.pos,
        textfont     = list(size = txt.size, color = labels.color.vec[sel]),
        cliponaxis   = FALSE,
        showlegend   = FALSE
      )
    }

    plt <- plotly::layout(
      plt,
      xaxis = list(
        type      = "category",
        title     = list(text = x_lab),
        showgrid  = TRUE,
        gridcolor = .to_hex(style_opts$grid_color),
        gridwidth = 1,
        zeroline  = FALSE
      ),
      yaxis = list(
        type = "category",
        title = list(text = y_lab),
        showgrid = FALSE,
        zeroline = FALSE,
        categoryorder = "array",
        categoryarray = rev(levels(df$..by))
      ),
      template = NULL,
      shapes = list(list(
        type = "rect",
        xref = "paper", yref = "paper",
        x0 = 0, x1 = 1, y0 = 0, y1 = 1,
        line = list(color = .to_hex(style_opts$panel_border), width = 1),
        layer = "below"
      ))
    )
  }

  # backgrounds
  plt$x$layout$plot_bgcolor  <- .to_hex(style_opts$panel_fill)
  plt$x$layout$paper_bgcolor <- .to_hex(style_opts$window_fill)

  # title: only if main= is explicitly provided (default is none)
  if (!is.null(main) && length(main) && nzchar(main[1])) {
    plt <- plotly::layout(
      plt,
      title  = list(text = main[1], x = 0.5, xanchor = "center", y = 0.98, yanchor = "top"),
      margin = list(t = 50, r = 25, b = 30, l = 25)
    )
  }

  invisible(plt)
}
