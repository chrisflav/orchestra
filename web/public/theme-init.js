// Applies a saved theme before first paint. Loaded by a plain, synchronous <script> in the head
// on purpose: anything deferred to the bundle would let the system theme render first and then
// swap, which is the flash this exists to prevent. A file of its own rather than inline, because
// the dashboard's Content-Security-Policy allows scripts from the site only. No saved preference
// means the system decides, which the stylesheet handles on its own.
(function () {
  try {
    var saved = localStorage.getItem("orchestra-theme");
    if (saved === "light" || saved === "dark") {
      document.documentElement.setAttribute("data-theme", saved);
    }
  } catch (e) {
    /* private mode: fall through to the system theme */
  }
})();
