
library(ggplot2)
show_palette <- function(pal, cols = 4) {
  pal <- rev(pal)
  series <- 0 : (length(pal)-1)
  df <- data.frame(my_pal = pal, x=(series+1)%%cols, y=series%/%cols, stringsAsFactors = F)
  #print(df)
  p <- ggplot() +
    scale_x_continuous(name="", breaks=NULL, expand=c(0, 0)) +
    scale_y_continuous(name="", breaks=NULL, expand=c(0, 0)) +
    scale_fill_identity() +
    geom_rect(data = df, mapping=aes(xmin=x, xmax=x+1, ymin=y, ymax=y+1), fill="white") +
    geom_rect(data = df, mapping=aes(xmin=x+0.05, xmax=x+0.95, ymin=y, ymax=y+1, fill=my_pal)) +
    geom_text(data = df, mapping=aes(x=x+0.5, y=y+0.5, label=my_pal), colour="white", hjust=0.5, vjust=1.3, size=4)
    print(p)
}

#custom_col <- c("#FFDB6D", "#C4961A", "#F4EDCA",
#                "#D16103", "#C3D7A4", "#52854C", "#4E84C4", "#293352")
#show_palette(custom_col)

## ---------------------------------------------------------------------------
## Output-format helpers: interactive widgets in HTML, static versions elsewhere (epub).
## The book is built as HTML gitbook (interactive) and epub (static).
## Note: knitr::is_html_output() counts epub as HTML (epub is XHTML inside), so exclude it.

#' TRUE when rendering to a web page that can run JavaScript widgets (not epub).
is_web_output <- function() {
  knitr::is_html_output(excludes = c("epub", "epub2", "epub3"))
}

#' Show a data frame as an interactive DT table in HTML, as a plain table otherwise.
#' @param df a data frame or tibble
#' @param ... passed on to DT::datatable() (HTML only)
#' @param n_static maximum number of rows shown in non-HTML output
#' Wide tables scroll horizontally (`scrollX = TRUE`, added to `options` unless given), so they never run out of the
#' text column into the "On this page" menu.
show_table <- function(df, ..., n_static = 15) {
  if (is_web_output()) {
    args <- list(...)
    args$options <- utils::modifyList(list(scrollX = TRUE), args$options %||% list())
    do.call(DT::datatable, c(list(df), args))
  } else {
    knitr::kable(utils::head(df, n_static))
  }
}

#' Show an interactive widget (e.g. plotly) in HTML, and a static alternative otherwise.
#' @param widget an htmlwidget, e.g. the result of plotly::plot_ly() or plotly::ggplotly()
#' @param static a static equivalent, e.g. a ggplot object; only evaluated for non-HTML output
show_interactive <- function(widget, static) {
  if (is_web_output()) widget else static
}
