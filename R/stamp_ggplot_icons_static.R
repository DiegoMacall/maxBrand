#' Stamp a ggplot with static icons (for PNG/JPG exports)
#'
#' Icons are not clickable in PNG/JPG. This function places icon images
#' consistently in the bottom-right corner.
#'
#' @param p A ggplot object.
#' @param show_name Logical. Add your name next to icons.
#' @param name Override default name.
#' @param icon_size Relative size of icons (0-1). Try 0.03 to 0.06.
#' @param pad Padding from edges (0-1).
#' @param gap Space between icons (0-1).
#' @return A ggplot object (cowplot drawing).
#' @export
stamp_ggplot_icons_static <- function(
    p,
    show_name = TRUE,
    name = NULL,
    icon_size = 0.04,
    pad = 0.015,
    gap = 0.010
) {
  b <- dm_get_brand()
  name <- if (is.null(name)) b$name else name

  # Locate icon files shipped with your package
  orcid_path <- system.file("extdata/icons/orcid.png", package = "maxBrand")
  li_path    <- system.file("extdata/icons/linkedin.png", package = "maxBrand")
  web_path   <- system.file("extdata/icons/website.png", package = "maxBrand")

  # Keep only icons that actually exist
  paths <- c(web_path, li_path, orcid_path)
  paths <- paths[file.exists(paths)]

  # Start drawing
  g <- cowplot::ggdraw(p)

  # Optional name text, anchored bottom-right
  if (isTRUE(show_name)) {
    g <- g + cowplot::draw_text(
      text = name,          # FIX: cowplot uses `text`, not `label`
      x = 1 - pad,
      y = pad,
      hjust = 1,
      vjust = 0,
      size = 9
    )
    # Move icons slightly left if name is present
    x_right <- 1 - pad - 0.22  # tune if your name is long
  } else {
    x_right <- 1 - pad
  }

  # Place icons right-to-left
  if (length(paths) > 0) {
    for (i in seq_along(paths)) {
      g <- g + cowplot::draw_image(
        paths[i],
        x = x_right - (i - 1) * (icon_size + gap),
        y = pad,
        hjust = 1,
        vjust = 0,
        width = icon_size,
        height = icon_size
      )
    }
  }

  g
}
