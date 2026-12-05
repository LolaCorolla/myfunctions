#' Title: Function for plotting uv-vis curves*
#'
#' For plotting uv-vis data.
#'
#' @usage
#' It takes a data frame pre-arranged in wavelength and absorbance columns and plots it. It has legend and saving options.
#'
#' @param df A data frame.
#' @param legend Logical vector indicating the inclusion of a legend in the plot.
#' @param legend_items A string vector with the legend elements. The legend must of equal length as the number of columns.
#' @param x_name A string vector indicating the x-axis name.
#' @param y_name A string vector indicating the y-axis name.
#' @param y_min A numeric value indicating the min limit for y-axis.
#' @param y_max A numeric value indicating the max limit for y-axis.
#' @param legend_name A string vector indicating the legend name.
#' @param save Logical element for optional saving. Default is T.
#' @param savepath A string indicating path for saving.
#' @param smooth A logical vector indicating whether the curve should be smoothed, default is T. It uses \code{\link{smoothen.uvvis}} from this package.
#' @param smooth_method Smoothing method, either \code{sgolayfilt} for polynomial or \code{spline} for a cubic smoothing spline.
#' @param spar Numerical value indicating amount of smoothing. See \code{\link{smooth.spline}}. Default is 0.5.
#' @param p For \code{sgolayfilt}, polynomial order.
#' @param n For \code{sgolayfilt}, filter length.
#'
#' @return A plot.
#'
#' @examples
#'library(tidyverse)
#'library(signal)
#'library(myfunctions)
#'
#'
# uv.plot function -------
#' @export
uv.plot <- function(df, legend = T, legend_items = 0,
                    x_name, y_name, legend_name,
                    y_min, y_max,
                    smooth = T, smooth_method = "spline",
                    spar = 0.5, p = 3, n = 17,
                    save = T, savepath){

  if (length(legend_items) != ncol(df)-1 && legend_items != 0) {
    stop("Elements in legend do not match the number of plot elements. Make sure the legend matches the column names or do not add a legend argument.")
  } else if (length(legend_items) == ncol(df)-1) {
    colnames(df)[-1] <- legend_items
  }

  if (smooth == F) {
    df_graph <- tidyr::pivot_longer(df, -1)
  } else {
    df_graph <- df %>%
      myfunctions::smoothen.uvvis(method = smooth_method, spar = spar, p = p, n = n) %>%
      tidyr::pivot_longer(-1)
  }

  plt <- ggplot2::ggplot(df_graph,
                aes(x = nm,
                    y = value,
                    colour = name)) +
    geom_line(
      linewidth = 1,
      show.legend = legend
    ) +
    scale_y_continuous(
      limits = c(y_min, y_max)
    ) +
    labs(
      y = y_name,
      x = x_name,
      colour = legend_name
    ) +
    thesis.theme() +
    theme(
      legend.title = element_blank()
    )

  if (save == T) {
    ggplot2::ggsave(savepath, width = 4.5, height = 3, scale = 2)
  }

  plt

}
