# Downloads in the browser version
#
# In the web version the app runs inside the browser (webR and shinylive). A
# download link there is answered by a service worker, and some browsers send
# a click on the link straight to the web server instead, which then saves an
# error page (for example "download.xml") in place of the file. The script
# below fetches the file through the page, where the service worker always
# answers, and saves it under the name the app gave it. It is only added when
# the app runs in webR; a normal Shiny session downloads as usual.

in_webr <- function() {
  grepl("emscripten|wasm", paste(R.version$os, R.version$platform), ignore.case = TRUE)
}

browser_download_fix <- function(force = FALSE) {
  if (!force && !in_webr()) return(NULL)
  shiny::tags$script(shiny::HTML(browser_download_js))
}

browser_download_js <- "
document.addEventListener('click', function (e) {
  var a = e.target && e.target.closest ? e.target.closest('a.shiny-download-link') : null;
  if (!a || a.classList.contains('disabled')) return;
  e.preventDefault();
  e.stopImmediatePropagation();
  fetch(a.getAttribute('href'))
    .then(function (r) {
      if (!r.ok) throw new Error('the app answered ' + r.status);
      var cd = r.headers.get('Content-Disposition') || '';
      var m = /filename\\*=UTF-8''([^;]+)/i.exec(cd) || /filename=\"?([^\";]+)\"?/i.exec(cd);
      var name = m ? decodeURIComponent(m[1]) : (a.id || 'download');
      return r.blob().then(function (b) {
        var url = URL.createObjectURL(b);
        var t = document.createElement('a');
        t.href = url;
        t.download = name;
        t.style.display = 'none';
        document.body.appendChild(t);
        t.click();
        t.remove();
        window.lastAppDownload = { name: name, size: b.size, type: b.type };
        setTimeout(function () { URL.revokeObjectURL(url); }, 60000);
      });
    })
    .catch(function (err) { alert('The download did not work: ' + err.message); });
}, true);
"
