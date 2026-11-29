/* Header: download-code menu (shared by all pages). */
(function () {
  "use strict";
  var el = function (id) { return document.getElementById(id); };
  // Download-code menu in the header
  var dlToggle = el("dl-toggle"), dlList = el("dl-list");
  function setMenu(open) {
    dlToggle.setAttribute("aria-expanded", open ? "true" : "false");
    dlList.hidden = !open;
  }
  dlToggle.addEventListener("click", function (e) {
    e.stopPropagation();
    var open = dlList.hidden;
    setMenu(open);
    if (open) dlList.querySelector("a").focus();
  });
  document.addEventListener("click", function (e) { if (!dlList.contains(e.target)) setMenu(false); });
  document.addEventListener("keydown", function (e) {
    if (dlList.hidden) return;
    var items = Array.prototype.slice.call(dlList.querySelectorAll("a"));
    var i = items.indexOf(document.activeElement);
    if (e.key === "Escape") { setMenu(false); dlToggle.focus(); }
    else if (e.key === "ArrowDown") { e.preventDefault(); items[(i + 1) % items.length].focus(); }
    else if (e.key === "ArrowUp") { e.preventDefault(); items[(i - 1 + items.length) % items.length].focus(); }
  });
  dlList.addEventListener("click", function () { setTimeout(function () { setMenu(false); }, 0); });

})();
