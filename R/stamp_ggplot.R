#' Stamp a ggplot with name + links in the bottom-right corner
#'
#' @param p A ggplot object.
#' @param name Override default name.
#' @param orcid Override default ORCID.
#' @param linkedin Override default LinkedIn.
#' @param website Override default website.
#' @param size Numeric. Text size.
#' @param alpha Numeric between 0 and 1. Text transparency.
#' @param pad Numeric. Padding from the edge (in npc units).
#' @param line_sep Character. Separator between parts.
#'
#' @return A ggplot object.
#' @export
#' @importFrom ggplot2 annotate
stamp_ggplot <- function(
    p,
    name = NULL,
    orcid = NULL,
    linkedin = NULL,
    website = NULL,
    size = 3,
    alpha = 0.8,
    pad = 0.01,
    line_sep = " | "
) {
  b <- dm_get_brand()
  name <- if (is.null(name)) b$name else name
  orcid <- if (is.null(orcid)) b$orcid else orcid
  linkedin <- if (is.null(linkedin)) b$linkedin else linkedin
  website <- if (is.null(website)) b$website else website

  parts <- c(name)

  if (nzchar(orcid)) parts <- c(parts, paste0("ORCID: ", orcid))
  if (nzchar(linkedin)) parts <- c(parts, paste0("LinkedIn: ", linkedin))
  if (nzchar(website)) parts <- c(parts, website)

  label <- paste(parts, collapse = line_sep)

  # Bottom-right, using -Inf/Inf with hjust/vjust nudges
  p +
    ggplot2::annotate(
      "text",
      x = Inf, y = -Inf,
      label = label,
      hjust = 1 + pad,
      vjust = -pad,
      size = size,
      alpha = alpha
    )
}
