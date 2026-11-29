# Step 22. House look of the exhibits: a chart has no title, subtitle or source line of its own, because the caption in the text carries title, unit,
# limit and source. labs() keeps the axis labels and the titles of the panels of a multi-panel figure (a title that carries the unit marker of
# the earlier editions, "Unit:", is the title of the whole exhibit and is left out). Reads nothing; writes nothing.

labs <- function(..., title = NULL, subtitle = NULL, caption = NULL) {
  panel_title <- !is.null(title) && !any(grepl("Unit:|^Figure [A-Z]", title))
  ggplot2::labs(..., title = if (panel_title) title else NULL)
}
plot_annotation <- function(..., title = NULL, subtitle = NULL, caption = NULL) patchwork::plot_annotation(...)
