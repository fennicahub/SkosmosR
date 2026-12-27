#' SkosmosR: explore controlled vocabularies published with Skosmos
#'
#' Skosmos is open-source software for publishing controlled vocabularies and
#' thesauri: concepts with labels in several languages and links between
#' broader, narrower and related concepts. Services such as Finto, the UNESCO
#' Thesaurus and AGROVOC run on it. SkosmosR queries any of these services
#' from R through their REST API and returns tibbles.
#'
#' Start with [skosmos_client()] to connect to a service, then use
#' [skosmos_lookup()] or [skosmos_search()] to find concepts and
#' [skosmos_concept()] with [skosmos_narrower()], [skosmos_broader()] and
#' [skosmos_label()] to explore them. See `vignette("getting-started",
#' package = "SkosmosR")`.
#' @keywords internal
"_PACKAGE"
