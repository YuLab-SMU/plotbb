##' polygon layer
##'
##' `bb_polygon()` draws one polygon per group. It follows the grammar contract:
##' it inherits the plot data and mapping, accepts its own, draws in `+` order,
##' honours constants and mappings, and contributes `x` and `y` to the ranges.
##'
##' Rows with a missing or non-finite `x` or `y` are dropped. A group needs at
##' least three vertices; smaller groups are skipped with a warning. `fill`
##' sets the interior and `col` the border, each either a layer-wide constant
##' or a mapping. `lwd` and `lty` may likewise be layer-wide or one value per
##' row, in which case the first value of each group is used. Any further
##' arguments are passed to \code{graphics::polygon}.
##'
##' @title bb_polygon
##' @rdname layer
##' @param mapping aesthetic mapping
##' @param data layer data
##' @param inherit whether to inherit the plot mapping
##' @param ... additional parameters passed to \code{graphics::polygon}, such
##'   as \code{lwd}, \code{lty}, \code{density} or \code{angle}
##' @return A modified bbplot object
##' @importFrom graphics polygon
##' @export
##' @author Guangchuang Yu
bb_polygon <- function(mapping = NULL, data = NULL, inherit = TRUE, ...) {
    build_layer(mapping, data, inherit = inherit, ..., layer = ly_polygon)
}

ly_polygon <- function(plot, mapping = NULL, data = NULL, inherit = TRUE, ...) {
    data <- bb_layer_data(plot, data, mapping)
    params <- list(...)
    mapping <- bb_layer_aesthetics(plot, mapping, inherit, params)

    xy <- if (is.null(data)) list(x = NULL, y = NULL) else bb_eval_xy(mapping, data)
    if (is.null(xy$x) || is.null(xy$y)) {
        bb_abort("`bb_polygon()` requires `x` and `y` mappings.")
    }
    prepared <- bb_prepare_aes(xy$x, xy$y, mapping, data, "bb_polygon", params)
    x <- prepared$x
    y <- prepared$y
    keep <- prepared$keep
    n <- prepared$n
    n_ok <- sum(keep)
    params <- bb_layer_constants(params, keep, n)

    grp <- bb_group_values(mapping, data)
    if (!is.null(grp)) grp <- as.character(rep(grp, length.out = n)[keep])

    ly <- function() {
        fill <- params$fill
        if (is.null(fill)) {
            fill <- if (!is.null(mapping$fill)) {
                bb_fill(mapping, data, plot = plot)
            } else {
                rep("grey60", n)
            }
            fill <- fill[keep]
        } else {
            fill <- rep(fill, length.out = n_ok)
        }

        border <- params$col
        if (is.null(border) && !is.null(mapping$col)) {
            border <- bb_col(mapping, data, plot = plot)[keep]
        } else if (!is.null(border)) {
            border <- rep(border, length.out = n_ok)
        }

        lwd <- rep(params$lwd %||% 1, length.out = n)[keep]
        lty <- rep(params$lty %||% 1, length.out = n)[keep]

        extra <- params
        extra$fill <- NULL
        extra$col <- NULL
        extra$lwd <- NULL
        extra$lty <- NULL

        ## Draw order follows the order groups first appear, not their names:
        ## polygons are layered shapes, so sorting ("1", "10", "2") would let a
        ## later shape cover one that was meant to sit on top of it.
        draws <- if (is.null(grp)) {
            list(seq_along(x))
        } else {
            lapply(unique(grp[!is.na(grp)]), function(g) {
                which(!is.na(grp) & grp == g)
            })
        }

        skipped <- character()
        for (i in seq_along(draws)) {
            idx <- draws[[i]]
            if (length(idx) < 3L) {
                label <- if (is.null(grp)) "all" else as.character(grp[idx[[1]]])
                skipped <- c(skipped, label)
                next
            }
            args <- c(
                list(x = x[idx], y = y[idx], col = fill[idx[[1]]],
                     lwd = lwd[idx[[1]]], lty = lty[idx[[1]]]),
                extra
            )
            if (!is.null(border)) args$border <- border[idx[[1]]]
            do.call(graphics::polygon, args)
        }
        if (length(skipped)) {
            bb_warn("group(s) with fewer than three vertices were skipped ",
                    "in `bb_polygon()`: ",
                    paste(utils::head(skipped, 3), collapse = ", "))
        }
        invisible(NULL)
    }

    add_layer(plot, ly, "polygon layer")
}
