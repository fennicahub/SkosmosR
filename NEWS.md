# SkosmosR 0.1.0

- General Skosmos REST v1 client.
- High-level JSON endpoints now return tibbles consistently; nested structures are preserved as list-columns.
- Added explicit vocabulary- and concept-RDF helpers while retaining the low-level `skosmos_request()` escape hatch.
- Expanded validation of scalar vocabulary IDs and URIs for clearer errors.
- Expanded public-instance registry.

## Documentation

- Reworked the landing page to explain what Skosmos and controlled vocabularies are and why they matter, with example output.
- New article "Finding more of Fennica with a controlled vocabulary": combines SkosmosR, finna and finto, compares full Fennica record counts for single-term and expanded subject searches, and is rebuilt from the live services with the website.
- Shortened "Getting started" and moved the per-service examples to a new "Compatible services" article.
