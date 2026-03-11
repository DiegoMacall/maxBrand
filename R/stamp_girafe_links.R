#' Create an interactive ggiraph plot with clickable brand links in bottom-right
#'
#' @param p A ggplot object.
#' @param orcid, linkedin, website Override defaults.
#' @param label_orcid,label_linkedin,label_website Labels shown (you can replace with icons later).
#' @param size Text size for footer links.
#' @return A ggiraph widget.
#' @export
stamp_girafe_links <- function(
    p,
    orcid = NULL,
    linkedin = NULL,
    website = NULL,
    label_orcid = "ORCID",
    label_linkedin = "in",
    label_website = "www",
    size = 4
) {
  b <- dm_get_brand()
  orcid <- if (is.null(orcid)) b$orcid else orcid
  linkedin <- if (is.null(linkedin)) b$linkedin else linkedin
  website <- if (is.null(website)) b$website else website

  if (nzchar(orcid) && !grepl("^https?://", orcid)) {
    orcid <- paste0("https://orcid.org/", orcid)
  }

  # We'll place 3 clickable "texts" along the bottom-right using Inf/-Inf anchors
  footer <- data.frame(
    x = c(Inf, Inf, Inf),
    y = c(-Inf, -Inf, -Inf),
    label = c(label_orcid, label_linkedin, label_website),
    url = c(orcid, linkedin, website),
    # horizontal offsets so they don't overlap (tune if you want)
    hjust = c(1.0, 3.0, 5.2)
  )

  footer <- footer[nzchar(footer$url), , drop = FALSE]

  p2 <- p +
    ggiraph::geom_text_interactive(
      data = footer,
      aes(
        x = x, y = y, label = label,
        onclick = paste0("window.open('", url, "', '_blank')")
      ),
      inherit.aes = FALSE,
      size = size,
      hjust = footer$hjust,
      vjust = -0.6
    )

  ggiraph::girafe(ggobj = p2)
}
