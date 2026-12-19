# Reference tables built by hand

`epa_concurred_fire_monitor_days.csv` lists the monitor-days that EPA agreed to treat as wildfire or prescribed-fire exceptional events, one row per monitor and day. We read them from EPA's concurrence letters and technical support documents, which EPA links from its exceptional events pages (https://www.epa.gov/air-quality-analysis/exceptional-events-submissions-table). The `source` column names the document each row came from.

`epa_exceptional_event_document_links.tsv` lists the EPA page, document title and download link for each of those documents.

Kansas April 2011 (decided under the 2007 rule) is not included, and Kennewick, Washington is left out because that event was wind-blown dust. The Louisiana, Pennsylvania and Maryland documents were scans, read by eye. `R/15x_exceptional_events_smoke.R` reads the CSV.
