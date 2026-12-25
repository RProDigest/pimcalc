# pimcalc 2.1.0

* New: other receive bands at the same site, such as another operator's uplink or a GNSS
  timing receiver. Products that land in them are flagged in amber in the chart, in their own
  table column and value box, and in the CSV (`in_other`, `other_band`).
* `parse_bands()` accepts a name in front of a band (`GNSS L1: 1559-1610`) and returns a
  `name` column; `pim_hits()` and `pim_plot()` take an optional `other` argument.
* New `gnss_bands()` with the 1559-1610 and 1164-1215 MHz RNSS bands and the GPS L1 and L5
  segments, offered as presets in the app.
* The app explains why the site's own uplink is the main receiver to protect and when other
  receivers matter.

# pimcalc 2.0.1

- The web version now saves the CSV export reliably. Some browsers sent the download
  link to the web server instead of the app running in the page and saved an error page
  ("download.xml"); downloads are now fetched inside the page and saved under the right name.

# pimcalc 2.0.0

- Rewritten as an R package with tests, a modern bslib interface, and an in-browser
  (shinylive) version.
- Correct PIM formulas for any order from 2 to 9 and for 2 to 4 carriers (the first version
  listed 2|f2 - f1| twice and had no IM5 or IM7 products).
- Products are spread by carrier bandwidth and checked against receive bands you type or pick
  from common FDD bands.
- New spectrum view with one lane per order, a product table and a CSV export on request (the
  first version started a download on every calculation).
