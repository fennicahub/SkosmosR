# SkosmosR

**Explore and use structured knowledge from open vocabulary services directly in R.**

Researchers often work with data described using different words, languages and levels of detail. For example, a bibliographic search for *forests* may miss records indexed with more specific terms, while Finnish and English descriptions of the same subject may be difficult to combine. Controlled vocabularies help address these problems by providing consistent concepts, multilingual labels and explicit relationships between concepts.

## What is Skosmos?

[Skosmos](https://skosmos.org/) is open-source software, developed at the National Library of Finland, for publishing controlled vocabularies and thesauri on the web: lists of concepts with labels in several languages and links between broader, narrower and related concepts. Services such as [Finto](https://finto.fi/), the [UNESCO Thesaurus](https://vocabularies.unesco.org/) and [FAO AGROVOC](https://agrovoc.fao.org/browse/) run on it. They all store their vocabularies in the [SKOS](https://www.w3.org/2004/02/skos/) standard and offer the same web API, which is what SkosmosR uses.

**SkosmosR** brings these resources into R, allowing researchers, librarians and data analysts to incorporate structured knowledge into reproducible data analysis without writing their own API requests.

## Why use SkosmosR?

- Find concepts and their preferred labels in different languages.
- Discover broader, narrower and related concepts to expand searches or group detailed topics.
- Harmonize metadata using stable concept identifiers (URIs), rather than relying only on text labels.
- Explore links between vocabularies and retrieve machine-readable RDF data where available.
- Reuse the same R interface across compatible vocabulary services in different research domains.

## Installation

SkosmosR is not yet on CRAN. Install it from GitHub:

```r
# install.packages("remotes")
remotes::install_github("fennicahub/SkosmosR")
```

## Getting started

Suppose we want to explore how forests are described in a controlled vocabulary. We look up the Finnish term *metsät* in the General Finnish Ontology (YSO) through Finto, then ask for its English label and its more specific concepts.

```r
library(SkosmosR)

finto <- skosmos_client("https://api.finto.fi/rest/v1/")

# Find the concept by its Finnish label (check `hits` if it matches several)
hits <- skosmos_lookup(finto, "yso", "metsät", lang = "fi")
forest <- skosmos_concept(finto, "yso", hits$uri[1])

skosmos_label(forest, "en")
#> # A tibble: 1 × 1
#>   prefLabel
#>   <chr>    
#> 1 forests  

skosmos_narrower(forest, "en")
#> # A tibble: 26 × 2
#>    uri                                prefLabel            
#>    <chr>                              <chr>                
#>  1 http://www.yso.fi/onto/yso/p15949  taiga forests        
#>  2 http://www.yso.fi/onto/yso/p18783  groves               
#>  3 http://www.yso.fi/onto/yso/p20346  protection forests   
#>  4 http://www.yso.fi/onto/yso/p21426  energy forests       
#>  5 http://www.yso.fi/onto/yso/p11322  private forests      
#>  6 http://www.yso.fi/onto/yso/p11320  state forests        
#>  7 http://www.yso.fi/onto/yso/p11323  jointly owned forests
#>  8 http://www.yso.fi/onto/yso/p040846 secondary forests    
#>  9 http://www.yso.fi/onto/yso/p3621   old growth forests   
#> 10 http://www.yso.fi/onto/yso/p22582  experimental forests 
#> # ℹ 16 more rows
```

The URI identifies the same concept in every language: `skosmos_label(forest, "sv")` gives the Swedish *skogar*. Each narrower concept is a search term that a plain search for *forests* would miss, and `skosmos_broader()` goes the other way, grouping detailed subjects into larger themes.

## Applied example: analysing Fennica bibliographic data

How much of Fennica, the Finnish national bibliography, does a subject search for *metsät* (forests) miss? The article [Finding more of Fennica with a controlled vocabulary](https://fennicahub.github.io/SkosmosR/articles/fennica-workflow.html) answers this with three packages:

| Package | Role |
| --- | --- |
| SkosmosR | Finds the concept *forests* and its narrower concepts, with Finnish, Swedish and English labels. |
| [finna](https://fennicahub.github.io/finna/) | Counts and retrieves Fennica records through the Finna API. |
| [finto](https://fennicahub.github.io/finto/) | Adds Finto-specific person data: names, life dates and professions of authors from KANTO. |

The article compares a search for the single term with searches that add the narrower concepts and their Swedish labels, using full Fennica record counts. It plots the difference by decade and lists examples of records the single-term search missed. The page is rebuilt from the live services with the website, so its numbers stay current. The same approach works for other subjects, collections and vocabulary services.

## Beyond Finto

SkosmosR is a general R client for compatible Skosmos REST API v1 deployments. Supply the REST base URL of the vocabulary service you wish to use. For example, the same search function can be used with the UNESCO Thesaurus:

```r
unesco <- skosmos_client("https://vocabularies.unesco.org/rest/v1/")
skosmos_search(unesco, "education", lang = "en", maxhits = 10)
```

Explore the bundled registry of public compatibility examples:

```r
skosmos_instances()
```

The registry includes services in cultural heritage, agriculture, linguistics, psychology, climate and other domains; the [Compatible services](https://fennicahub.github.io/SkosmosR/articles/compatible-services.html) article has an example for each. Endpoints and capabilities may change, and the registry is not an exhaustive list of installations.

## Working with the results

High-level JSON functions return tibbles, with nested structures retained as list-columns. RDF helpers return RDF text/raw data or `rdflib` graphs. For advanced or deployment-specific requests, `skosmos_request()` provides access to the original JSON payload. Supported routes and languages depend on the selected service and vocabulary.

## Documentation and contributions

- [Getting started](https://fennicahub.github.io/SkosmosR/articles/getting-started.html)
- [Finding more of Fennica with a controlled vocabulary](https://fennicahub.github.io/SkosmosR/articles/fennica-workflow.html)
- [Compatible services](https://fennicahub.github.io/SkosmosR/articles/compatible-services.html)
- [Function guide](https://fennicahub.github.io/SkosmosR/articles/function-reference.html) and [reference](https://fennicahub.github.io/SkosmosR/reference/index.html)
- [Report an issue or suggest an improvement](https://github.com/fennicahub/SkosmosR/issues)

When reusing vocabulary data, cite the source service and follow its licensing and attribution requirements.
