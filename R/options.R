#' Set dm_brand defaults
#'
#' @param name Character. Your display name.
#' @param orcid Character. ORCID iD (e.g., "0000-0002-1825-0097").
#' @param linkedin Character. Your LinkedIn handle or URL.
#' @param website Character. Optional website URL.
#' @export
dm_set_brand <- function(
    name = "Diego M. Macall",
    orcid = "https://orcid.org/0000-0002-9436-8740",
    linkedin = "https://www.linkedin.com/in/diego-macall/",
    website = "https://diegomacall.github.io"
) {
  options(
    dm_brand.name = name,
    dm_brand.orcid = orcid,
    dm_brand.linkedin = linkedin,
    dm_brand.website = website
  )
  invisible(TRUE)
}

dm_get_brand <- function() {
  list(
    name = getOption("dm_brand.name", "Diego M. Macall"),
    orcid = getOption("dm_brand.orcid", ""),
    linkedin = getOption("dm_brand.linkedin", ""),
    website = getOption("dm_brand.website", "")
  )
}
