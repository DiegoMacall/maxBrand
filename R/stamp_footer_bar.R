#' Add a bottom-left footer bar like infographic branding (static PNG/JPG)
#'
#' @param p A ggplot object.
#' @param data_source Character. Text shown after "Data:".
#' @param linkedin_handle Character. Your LinkedIn handle (no URL).
#' @param github_handle Character. Your GitHub handle.
#' @param footer_height Fraction of total figure height reserved for footer.
#' @param pad Padding from edges (0-1).
#' @param text_size Footer text size.
#' @param icon_size Icon size (0-1, relative to full figure).
#' @param gap Horizontal gap between elements (0-1).
#' @return A cowplot ggdraw object.
#' @export
stamp_footer_bar <- function(
    p,
    data_source = NULL,
    linkedin_handle = "diego-macall",
    github_handle = "DiegoMacall",
    footer_height = 0.10,
    pad = 0.02,
    text_size = 9,
    icon_size = 0.025,
    gap = 0.010
) {
  # Icon paths inside the installed package
  li_path <- system.file("extdata/icons/linkedin.png", package = "maxBrand")
  gh_path <- system.file("extdata/icons/github.png", package = "maxBrand")

  # Build base canvas
  g <- cowplot::ggdraw()

  # Draw main plot in the upper area (leaves footer space below)
  g <- g + cowplot::draw_plot(
    p, x = 0, y = footer_height, width = 1, height = 1 - footer_height
  )

  # Footer baseline (bottom-left)
  y0 <- pad

  # "Data:" line
  if (!is.null(data_source) && nzchar(data_source)) {
    g <- g + cowplot::draw_text(
      text = paste0("Data: ", data_source),
      x = pad,
      y = y0 + 0.035,
      hjust = 0,
      vjust = 0,
      size = text_size,
      fontface = "plain"
    )
  }

  # Social row: icons + handles
  x_cursor <- pad

  # LinkedIn
  if (file.exists(li_path) && nzchar(linkedin_handle)) {

    # Icon
    g <- g + cowplot::draw_image(
      li_path,
      x = x_cursor,
      y = y0,
      width = icon_size,
      height = icon_size,
      hjust = 0,
      vjust = 0
    )

    x_cursor <- x_cursor + icon_size + gap

    # Text
    g <- g + cowplot::draw_text(
      text = linkedin_handle,
      x = x_cursor,
      y = y0 + 0.002,
      hjust = 0,
      vjust = 0,
      size = text_size
    )

    # Advance cursor approximately based on text length
    x_cursor <- x_cursor + (nchar(linkedin_handle) * 0.008) + gap
  }

  # GitHub immediately follows
  if (file.exists(gh_path) && nzchar(github_handle)) {

    # Icon
    g <- g + cowplot::draw_image(
      gh_path,
      x = x_cursor,
      y = y0,
      width = icon_size,
      height = icon_size,
      hjust = 0,
      vjust = 0
    )

    x_cursor <- x_cursor + icon_size + gap

    # Text
    g <- g + cowplot::draw_text(
      text = github_handle,
      x = x_cursor,
      y = y0 + 0.002,
      hjust = 0,
      vjust = 0,
      size = text_size
    )
  }

  # Return the composed plot
  g
}
