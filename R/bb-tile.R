##' @rdname layer
##' @export
bb_tile <- function(mapping = NULL, data = NULL, inherit = TRUE, ...) {
    build_layer(mapping, data, inherit = inherit, ...,  layer = ly_tile)
}


ly_tile <- function(plot, mapping = NULL, data = NULL, inherit = TRUE, ...) {
    data <- bb_layer_data(plot, data, mapping)
    params <- list(...)
    width <- params$width %||% 1
    height <- params$height %||% 1
    params$width <- NULL
    params$height <- NULL
    if (!is.numeric(width) || length(width) != 1L || !is.finite(width) || width <= 0) {
        bb_abort("`width` in `bb_tile()` must be a positive finite number.")
    }
    if (!is.numeric(height) || length(height) != 1L || !is.finite(height) || height <= 0) {
        bb_abort("`height` in `bb_tile()` must be a positive finite number.")
    }

    mapping <- bb_layer_aesthetics(plot, mapping, inherit, params)

    xy <- if (is.null(data)) list(x = NULL, y = NULL) else bb_eval_xy(mapping, data)
    if (is.null(xy$x) && !is.null(data) && !is.null(xvar(mapping))) xy$x <- data[[xvar(mapping)]]
    if (is.null(xy$y) && !is.null(data) && !is.null(yvar(mapping))) xy$y <- data[[yvar(mapping)]]
    x_raw <- xy$x
    y_raw <- xy$y

    x_discrete <- !is.null(x_raw) && (is.factor(x_raw) || is.character(x_raw))
    y_discrete <- !is.null(y_raw) && (is.factor(y_raw) || is.character(y_raw))
    x_labels <- if (x_discrete) bb_discrete_levels(x_raw) else NULL
    y_labels <- if (y_discrete) bb_discrete_levels(y_raw) else NULL
    x_num <- if (x_discrete) match(as.character(x_raw), x_labels) else x_raw
    y_num <- if (y_discrete) match(as.character(y_raw), y_labels) else y_raw

    prepared <- bb_prepare_aes(x_num, y_num, mapping, data, "bb_tile", params)
    x <- as.numeric(prepared$x)
    y <- as.numeric(prepared$y)
    ok <- prepared$keep
    n <- prepared$n
    params <- bb_layer_constants(params, ok, n)

    if (x_discrete || y_discrete) {
        plot$canvas <- function(xlim = NULL, ylim = NULL, log = "",
                                xaxt = NULL, yaxt = NULL) {
            xlim <- xlim %||% c(min(x - width / 2), max(x + width / 2))
            ylim <- ylim %||% c(min(y - height / 2), max(y + height / 2))
            args <- list(
                NA, NA, type = "n", xlim = xlim, ylim = ylim,
                xlab = "", ylab = "",
                xaxt = if (x_discrete) "n" else (xaxt %||% "s"),
                yaxt = if (y_discrete) "n" else (yaxt %||% "s")
            )
            if (nzchar(log)) args$log <- log
            do.call(graphics::plot.default, args)
            if (x_discrete && is.null(xaxt)) {
                graphics::axis(1, at = seq_along(x_labels), labels = x_labels)
            }
            if (y_discrete && is.null(yaxt)) {
                graphics::axis(2, at = seq_along(y_labels), labels = y_labels)
            }
        }
    }

    ly <- function() {
        fill_col <- params$fill %||% params$col
        if (is.null(fill_col)) {
            fill_col <- if (!is.null(mapping$fill)) {
                bb_fill(mapping, data, plot = plot)
            } else {
                bb_col(mapping, data, plot = plot)
            }
        }
        if (is.null(fill_col)) fill_col <- rep(NA, length(x))
        if (length(fill_col) == n) fill_col <- fill_col[ok]
        else if (length(fill_col) == 1L) fill_col <- rep(fill_col, length(x))

        border_col <- params$border
        if (is.null(border_col) && !is.null(mapping$fill) && !is.null(mapping$col) &&
            is.null(params$col)) {
            border_col <- bb_aes_subset(bb_col(mapping, data, plot = plot), ok, n)
        }

        extra <- params
        extra$fill <- NULL
        extra$col <- NULL
        extra$border <- NULL

        if (!length(extra)) {
            graphics::rect(
                xleft = x - width / 2,
                ybottom = y - height / 2,
                xright = x + width / 2,
                ytop = y + height / 2,
                col = fill_col,
                border = border_col
            )
        } else {
            do.call(graphics::rect, c(
                list(
                    xleft = x - width / 2,
                    ybottom = y - height / 2,
                    xright = x + width / 2,
                    ytop = y + height / 2,
                    col = fill_col,
                    border = border_col
                ),
                extra
            ))
        }
        invisible(NULL)
    }
    layer_name <- "heatmap layer"
    plot <- add_layer(plot, ly, layer_name)
    return(plot)
}

##' @importFrom graphics polygon
rectangle <- function(x, y, col, ...) {
    r0 = 0.5
    xx <- c(x - r0, x - r0, x + r0, x + r0)
    yy <- c(y - r0, y + r0, y + r0, y - r0)
    graphics::rect(x - r0, y - r0, x + r0, y + r0, col = col, ...)
}
