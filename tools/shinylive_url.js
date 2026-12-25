// Print a shinylive.io link that runs the bundled app in the browser.
// From the repository root:
//   Rscript tools/build_app.R site_app
//   npm install --no-save lz-string
//   node tools/shinylive_url.js site_app/app.R
const lz = require("lz-string");
const fs = require("fs");
const code = fs.readFileSync(process.argv[2] || "site_app/app.R", "utf8");
const files = JSON.stringify([{ name: "app.R", content: code }]);
console.log("https://shinylive.io/r/app/#code=" + lz.compressToEncodedURIComponent(files));
