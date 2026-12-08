# ==============================================================================
# File: R/utils-schools.R
# Purpose: Easily group schools into specific school types and phases
#
# Functions:
#   - grouping_school_type()  : Groups schools into broader school type categories
#   - grouping_school_phase() : Groups schools into broader school phase categories
#
# Dependencies: dplyr
# ==============================================================================

#' Group Schools by School Type
#'
#' Categorises individual school types into broader school type groups
#' to support consistent reporting, and analysis.
#'
#' Schools are grouped into the following categories:
#' - Sponsored
#' - Converter
#' - Free School
#' - Studio school
#' - University technical college
#' - LA Maintained
#' - Other
#'
#' School types that do not match a defined category are assigned "Other".
#'
#' @param school_type Character vector containing school type descriptions.
#'
#' @return A character vector containing the grouped school type categories.
#'
#' @seealso [grouping_school_phase()]
#' @export

grouping_school_type <- function(school_type) {
  dplyr::case_when(
    school_type %in%
      c(
        "Academy 16 to 19 sponsor led",
        "Academy 16-19 sponsor led",
        "Academy alternative provision sponsor led",
        "Academy special sponsor led",
        "Academy sponsor led"
      ) ~ "Sponsored",

    school_type %in%
      c(
        "Academy 16-19 converter",
        "Academy alternative provision converter",
        "Academy converter",
        "Academy special converter"
      ) ~ "Converter",

    school_type %in%
      c(
        "Free schools",
        "Free schools 16 to 19",
        "Free schools 16-19",
        "Free schools alternative provision",
        "Free schools special"
      ) ~ "Free School",

    school_type %in%
      c("Studio schools") ~ "Studio school",

    school_type %in%
      c("University technical college") ~ "University technical college",

    school_type %in%
      c(
        "Community school",
        "Community special school",
        "Foundation school",
        "Foundation special school",
        "Pupil referral unit",
        "Voluntary aided school",
        "Voluntary controlled school"
      ) ~ "LA Maintained",

    TRUE ~ "Other"
  )
}


#' Group Schools by School Phase
#'
#' Categorises schools into broader school phase groups using their
#' phase of education and school type.
#'
#' Schools are grouped into the following categories:
#' - Alternative Provision
#' - Special
#' - Secondary
#' - Primary
#' - Other
#'
#' Alternative Provision and Special schools are identified using
#' school type before applying the standard phase classifications.
#'
#' Schools that do not match a defined category are assigned "Other".
#'
#' @param phase Character vector containing school phase descriptions.
#' @param school_type Character vector containing school type descriptions.
#'
#' @return A character vector containing the grouped school phase categories.
#'
#' @seealso [grouping_school_type()]
#' @export

grouping_school_phase <- function(phase, school_type) {
  dplyr::case_when(
    school_type %in%
      c(
        "Academy alternative provision sponsor led",
        "Academy alternative provision converter",
        "Free schools alternative provision",
        "Pupil referral unit"
      ) ~ "Alternative Provision",

    school_type %in%
      c(
        "Academy special converter",
        "Academy special sponsor led",
        "Community special school",
        "Foundation special school",
        "Free schools special"
      ) ~ "Special",

    phase %in%
      c(
        "16 plus",
        "All-through",
        "Middle deemed secondary",
        "Secondary"
      ) ~ "Secondary",

    phase %in%
      c(
        "Middle deemed primary",
        "Primary"
      ) ~ "Primary",

    TRUE ~ "Other"
  )
}
