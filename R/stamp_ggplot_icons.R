#' Stamp a ggplot with clickable icon links (HTML outputs)
#'
#' Works best in Quarto/R Markdown HTML, Shiny, Viewer pane.
#' PNG exports are not clickable.
#'
#' @param p A ggplot object.
#' @param name,orcid,linkedin,website Override defaults.
#' @param icon_size CSS font-size (e.g., "12px").
#' @param sep Separator between icons.
#' @return A ggplot object.
#' @export
stamp_ggplot_icons <- function(
    p,
    name = NULL,
    orcid = NULL,
    linkedin = NULL,
    website = NULL,
    icon_size = "12px",
    sep = "&nbsp;&nbsp;"
) {
  b <- dm_get_brand()
  name <- if (is.null(name)) b$name else name
  orcid <- if (is.null(orcid)) b$orcid else orcid
  linkedin <- if (is.null(linkedin)) b$linkedin else linkedin
  website <- if (is.null(website)) b$website else website

  # Normalize ORCID: allow either full URL or bare ID
  if (nzchar(orcid) && !grepl("^https?://", orcid)) {
    orcid <- paste0("https://orcid.org/", orcid)
  }

  # Build HTML icons (Font Awesome)
  # Note: fontawesome::fa() returns HTML, which ggtext can render.
  icon_link <- function(icon, url) {
    if (!nzchar(url)) return("")
    sprintf('<a href="%s" style="text-decoration:none;">%s</a>', url, as.character(fontawesome::fa(icon)))
  }

  orcid_html <- icon_link("orcid", orcid)
  li_html    <- icon_link("linkedin", linkedin)
  web_html   <- icon_link("globe", website)

  icons <- Filter(nzchar, list(orcid_html, li_html, web_html))
  icons_html <- paste(icons, collapse = sep)

  caption_html <- sprintf(
    '<span style="font-size:%s;">%s%s%s</span>',
    icon_size,
    name,
    if (nzchar(icons_html)) "&nbsp;&nbsp;" else "",
    icons_html
  )

  p +
    ggplot2::labs(caption = caption_html) +
    ggplot2::theme(
      plot.caption = ggtext::element_markdown(hjust = 1),
      plot.caption.position = "plot"
    )
}
