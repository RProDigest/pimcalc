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
