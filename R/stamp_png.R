#' Stamp a PNG file with brand text (bottom-right)
#'
#' @param input_path Path to input PNG.
#' @param output_path Path to output PNG (defaults to overwrite input).
#' @param text Override stamp text. If NULL, uses defaults.
#' @param size Text size (points).
#' @param opacity 0-100 opacity.
#' @export
stamp_png <- function(
    input_path,
    output_path = input_path,
    text = NULL,
    size = 18,
    opacity = 70
) {
  if (!requireNamespace("magick", quietly = TRUE)) {
    stop("Package 'magick' is required for stamp_png(). Install it first.")
  }

  if (is.null(text)) {
    b <- dm_get_brand()
    parts <- c(b$name)
    if (nzchar(b$orcid)) parts <- c(parts, paste0("ORCID: ", b$orcid))
    if (nzchar(b$linkedin)) parts <- c(parts, paste0("LinkedIn: ", b$linkedin))
    if (nzchar(b$website)) parts <- c(parts, b$website)
    text <- paste(parts, collapse = " | ")
  }

  img <- magick::image_read(input_path)

  # SouthEast = bottom-right
  stamped <- magick::image_annotate(
    img,
    text = text,
    gravity = "southeast",
    size = size,
    color = paste0("rgba(0,0,0,", opacity/100, ")"),
    boxcolor = "rgba(255,255,255,0.0)"
  )

  magick::image_write(stamped, path = output_path, format = "png")
  invisible(output_path)
}
