##' @rdname layer
##' @export
bb_line <- function(mapping = NULL, data = NULL, inherit = TRUE, ...) {
    build_layer(mapping, data, inherit = inherit, ..., layer = ly_line)
}

ly_line <- function(plot, mapping = NULL, data = NULL, inherit = TRUE, ...) {
    data <- bb_layer_data(plot, data, mapping)
    params <- list(...)
    mapping <- bb_layer_aesthetics(plot, mapping, inherit, params)


    xy <- bb_eval_xy(mapping, data)
    x <- xy$x
    y <- xy$y

    prepared <- bb_prepare_aes(x, y, mapping, data, "bb_line", params)
    if (is.null(prepared)) {
        return(add_layer(plot, function() invisible(NULL), "line layer"))
    }
    x <- prepared$x
    y <- prepared$y
    keep <- prepared$keep
    params <- bb_layer_constants(params, keep, prepared$n)

    group <- eval_mapping(mapping, "group", data)

    ly <- function() {
        col_vec <- NULL
        if (is.null(params$col) && !is.null(mapping$col)) {
            col_vec <- bb_aes_subset(bb_col(mapping, data, plot = plot),
                                     keep, prepared$n)
        }
        lty_vec <- NULL
        if (is.null(params$lty) && !is.null(mapping$lty)) {
            lty_vec <- bb_aes_subset(bb_lty(mapping, data, plot = plot),
                                     keep, prepared$n)
        }

        if (!is.null(group)) {
            grp <- as.character(rep(group, length.out = prepared$n)[keep])
            valid_group <- !is.na(grp)
            if (!any(valid_group)) return(invisible(NULL))
            grp <- grp[valid_group]
            xg <- x[valid_group]
            yg <- y[valid_group]
            if (!is.null(col_vec)) col_vec <- col_vec[valid_group]
            if (!is.null(lty_vec)) lty_vec <- lty_vec[valid_group]
            ug <- unique(grp)
            idx_list <- unname(split(seq_along(xg), factor(grp, levels = ug)))

            ## Fast path: when all groups share uniform colour and line type,
            ## interleave NA separators and dispatch a single lines() call.
            uniform_col <- is.null(col_vec) || length(unique(col_vec)) == 1L
            uniform_lty <- is.null(lty_vec) || length(unique(lty_vec[!is.na(lty_vec)])) <= 1L
            if (uniform_col && uniform_lty && length(idx_list) > 1L) {
                x_chunks <- lapply(idx_list, function(ii) c(xg[ii], NA_real_))
                y_chunks <- lapply(idx_list, function(ii) c(yg[ii], NA_real_))
                x_all <- unlist(x_chunks, use.names = FALSE)
                y_all <- unlist(y_chunks, use.names = FALSE)
                args <- params
                args$x <- x_all[-length(x_all)]
                args$y <- y_all[-length(y_all)]
                if (!is.null(col_vec)) args$col <- col_vec[[1]]
                if (!is.null(lty_vec)) {
                    lv <- unique(lty_vec[!is.na(lty_vec)])
                    if (length(lv)) args$lty <- lv[[1]]
                }
                do.call(graphics::lines, args)
                return(invisible(NULL))
            }

            for (idx in idx_list) {
                args <- params
                args$x <- xg[idx]
                args$y <- yg[idx]
                if (!is.null(col_vec)) args$col <- col_vec[idx[[1]]]
                if (!is.null(lty_vec)) args$lty <- lty_vec[idx[[1]]]
                do.call(graphics::lines, args)
            }
            return(invisible(NULL))
        }

        args <- params
        if (!is.null(col_vec) && length(unique(col_vec)) == 1) {
            args$col <- col_vec[[1]]
        }
        if (!is.null(lty_vec)) {
            ## One polyline is one graphical element: a mapped line type uses
            ## the first value, like `col` does. Row-level line types belong to
            ## `bb_segment()`.
            values <- unique(lty_vec[!is.na(lty_vec)])
            if (length(values)) args$lty <- values[[1]]
        }
        args$x <- x
        args$y <- y
        do.call(graphics::lines, args)
        invisible(NULL)
    }
    add_layer(plot, ly, "line layer")
}
