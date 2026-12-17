#' Correlation plot
#'
#' Visualize the relationship between numerical variables using scatter plots
#' and fitted regression curves. Correlation coefficients, p-values and sample
#' sizes are displayed on the plot.
#'
#' @details
#' If `y` is `NULL`, the first two columns of `x` are used to create a
#' scatter plot. If `x` contains more than two columns, only the first two
#' are plotted.
#'
#' If `y` is provided, its first column is plotted against `x`.
#' When `x` contains multiple columns, each column is plotted against `y`,
#' with a separate color and regression curve. Correlation statistics are
#' calculated for each variable.
#'
#' The regression curves are fitted using the method specified by `model`.
#' The correlation coefficient is calculated using the method specified
#' by `method` in the single-pair case.
#'
#' @param x Numeric vector, matrix or data frame containing the variables
#'  to plot. Must contain at least two columns when `y` is `NULL`.
#' @param y Optional numeric vector, matrix or data frame containing the
#'  response variable. If it has multiple columns, only the first is used.
#' @param method Character string specifying the correlation method used
#'  when plotting a single pair of variables. See `cor.test` for available
#'  methods. Defaults to `"spearman"`.
#' @param color Color or vector of colors used for points and regression
#'  curves. In the multiple-variable case, one color is used per variable.
#' @param alpha Double value controlling the transparency of points and
#'  regression confidence intervals. Defaults to `0.5`.
#' @param cex Double multiplier controlling the size of plot text elements.
#' @param pch_size Integer value specifying the size of the points.
#'  Defaults to `cex * 3`.
#' @param xlab Character string specifying the x-axis label. If `NULL`,
#'  the column name is used when available.
#' @param ylab Character string specifying the y-axis label. If `NULL`,
#'  the column name is used when available.
#' @param legend Character string specifying the legend title in the
#'  multiple-variable case. Defaults to `"Legend"`.
#' @param dec Integer specifying the number of decimal places used to
#'  display correlation coefficients and p-values.
#' @param wrap Integer value specifying the maximum number of characters
#'  per line for axis labels.
#' @param model Character string specifying the method used to fit the
#'  regression curves. Passed to `geom_smooth()` and `stat_smooth()`.
#'  Defaults to `"lm"`.
#'
#' @return A ggplot object.
#'
#' @seealso
#' \code{\link[stats]{cor.test}} for testing correlations between two variables.
#'
#' @export
plot_cor <- function(
        x,
        y = NULL,
        method = "spearman",
        color = "red",
        alpha = 0.5,
        cex = 1,
        pch_size = cex * 3,
        xlab = NULL,
        ylab = NULL,
        legend = NULL,
        dec = 1,
        wrap = 20,
        model = "lm"
) {
    x <- as.data.frame(x)
    if (is.null(y)) {
        if (NCOL(x) < 2) {
            stop("x must be have at least two columns.")
        } else if (NCOL(x) > 2) {
            warning(
                "If x has more than two variables and y is null",
                "only the two first are plotted."
            )
        }
        if (is.null(xlab)) {
            xlab <- colnames(x)[1]
        }
        if (is.null(ylab)) {
            ylab <- colnames(x)[2]
        }
        df <- select(x, seq(2)) %>% set_colnames(c("x", "y"))
        n <- na.omit(df) %>% nrow()
    } else {
        y <- as.data.frame(y)
        if (NCOL(y) > 1) {
            warning(
                "If y is non-null",
                "only the first column of y is plotted."
            )
        }
        if (is.null(ylab) && !is.null(colnames(y))) {
            ylab <- colnames(y)[1]
        }
        if (NCOL(x) > 1) {
            n <- nrow(x)

        } else {
            if (is.null(xlab) && !is.null(colnames(x))) {
                xlab <- colnames(x)
            }
            df <- data.frame(x = x, y = y) %>% set_colnames(c("x", "y"))
            n <- na.omit(df) %>% nrow()
        }
    }

    if (NCOL(x) > 2 && !is.null(y)) {
        cor <- mcor_test(x, y, TRUE, TRUE)
    } else {
        cor <- cor.test(pull(df, x), pull(df, y), method = method, use = "complete.obs")
    }

    pval <- paste("=", format(cor$p.value, digits = dec))
    sign <- as.vector(cor$p.value) %>%
        data.frame() %>%
        add_significance0(".") %>%
        pull(2) %>%
        str_replace_all("ns", "") %>%
        str_replace_all("\\*\\*\\*\\*", "\\*\\*\\*")
    pval[cor$p.value < 0.001] <- "< 0.001"

    if (NCOL(x) > 2 && !is.null(y)) {
        subtitle0 <- paste0("R = ", round(cor$estimate, dec + 1) * sign(cor$estimate), sign) %>%
            paste0(colnames(x), "\n", .)
        subtitle <- NULL
        df <- cbind(x, y) %>% gather(, , -!!sym(colnames(y)))
        colnames(df)[1] <- "y"
        if (is.null(legend))
            legend <- "Legend"
        if(length(unique(color)) != ncol(x))
            color <- palette_discrete()
        p <- ggplot(df, aes(x = value, y = y, colour = key)) +
            geom_point(aes(color = key), size = pch_size, alpha = alpha) +
            geom_smooth(
                method = model,
                aes(fill = key),
                alpha = alpha / 3,
                size = 0,
                na.rm = TRUE
            ) +
            stat_smooth (
                method = model,
                aes(color = key),
                geom = "line",
                lwd = 1.25
            ) +
            scale_fill_manual(values = color, name = legend, labels = subtitle0) +
            scale_color_manual(values = color, name = legend, labels = subtitle0)
    } else {
        subtitle <- paste0("R = ", round(cor$estimate, dec + 1) * sign(cor$estimate), ", ", "p ", pval, sign, ", N = ", n)

        df <- na.omit(df)
        p <- ggplot(df, aes(x = x, y = y)) +
            geom_point(color = color, size = pch_size, alpha = alpha, na.rm = TRUE) +
            # geom_spline(color = color) +
            geom_smooth(
                method = model,
                fill = color,
                alpha = alpha / 3,
                size = 0,
                na.rm = TRUE
            ) +
            stat_smooth (
                method = model,
                color = color,
                geom = "line",
                lwd = 1.25
            )
    }

    p +
        labs(
            x = str_wrap(xlab, wrap),
            y = str_wrap(ylab, wrap),
            subtitle = subtitle
        ) +
        theme_minimal() +
        theme(
            plot.subtitle = element_text(
                hjust = 0.5,
                size = cex * 14,
                color = "gray50",
                face = "italic"
            ),
            axis.title = element_text(
                hjust = 0.5,
                size = cex * 16,
                color = "gray50",
                face = "bold.italic"
            ),
            axis.text = element_text(
                size = cex * 10,
                color = "gray50"
            ),
            legend.title = element_text(
                size = cex * 14,
                color = "gray50",
                face = "bold.italic"
            )
        )
}
