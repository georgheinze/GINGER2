// GINGER2: show Ginger as browser-tab icon also on shinyapps.io.
// shinyapps.io runs the app inside an iframe of a wrapper page (same origin), whose
// own favicon would otherwise be shown. Replace the wrapper's icon links by ours.
(function () {
  function setIcons(doc) {
    var ico = new URL('favicon.ico', document.baseURI).href;
    var png = new URL('favicon-32.png', document.baseURI).href;
    var old = doc.querySelectorAll('link[rel~="icon"], link[rel="shortcut icon"]');
    for (var i = 0; i < old.length; i++) old[i].parentNode.removeChild(old[i]);
    [['icon', 'image/png', png, '32x32'], ['icon', 'image/x-icon', ico, null]].forEach(function (d) {
      var l = doc.createElement('link');
      l.rel = d[0]; l.type = d[1]; l.href = d[2]; if (d[3]) l.sizes = d[3];
      doc.head.appendChild(l);
    });
  }
  function run() {
    try { if (window.parent && window.parent !== window) setIcons(window.parent.document); }
    catch (e) { /* different origin: nothing to do */ }
  }
  if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded', run); else run();
})();
