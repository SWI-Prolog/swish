/*  Light/dark theme selection for SWISH, see css/theme.css

    This is a plain script rather than a RequireJS module.  It is
    loaded in <head>, so the stored choice is applied before the page
    is rendered.  The choice is kept in localStorage (key swish-theme).
    Without a stored choice the theme follows the browser
    (prefers-color-scheme).

    A button.theme-toggle cycles auto -> dark -> light -> auto, or
    auto -> light -> dark -> auto if the system preference is dark,
    such that the first click always changes the appearance.

    The manual is shown in an iframe (see modal.js).  PlDoc's CSS
    follows color-scheme, which we set on the frame's document.
*/

(function() {
  "use strict";

  var key  = "swish-theme";
  var root = document.documentElement;
  var dark = window.matchMedia ?
	       window.matchMedia("(prefers-color-scheme: dark)") : null;

  function stored() {
    try {
      var v = localStorage.getItem(key);
      return v === "light" || v === "dark" ? v : "auto";
    } catch(e) {
      return "auto";
    }
  }

  function apply(theme) {
    if ( theme === "auto" )
      root.removeAttribute("data-theme");
    else
      root.setAttribute("data-theme", theme);
    syncFrames();
  }

  function store(theme) {
    try {
      if ( theme === "auto" )
	localStorage.removeItem(key);
      else
	localStorage.setItem(key, theme);
    } catch(e) {}
  }

  function next(theme) {
    var first  = dark && dark.matches ? "light" : "dark";
    var second = first === "dark" ? "light" : "dark";

    return theme === "auto" ? first : theme === first ? second : "auto";
  }

  function describe(theme) {
    return theme === "auto" ? "automatic (as your system)" : theme;
  }

  function label(button) {
    var theme = stored();
    var text  = "Theme: " + describe(theme) +
		". Click for " + describe(next(theme)) + ".";

    button.setAttribute("title", text);
    button.setAttribute("aria-label", text);
  }

  function labelAll() {
    document.querySelectorAll("button.theme-toggle").forEach(label);
  }

  /* Make a same-origin iframe follow the theme */
  function syncFrame(iframe) {
    try {
      var doc = iframe.contentDocument;
      var theme = stored();

      if ( doc && doc.documentElement )
	doc.documentElement.style.colorScheme =
	  theme === "auto" ? "light dark" : theme;
    } catch(e) {}			/* cross-origin */
  }

  function syncFrames() {
    document.querySelectorAll("iframe.swish-embedded-manual")
	    .forEach(syncFrame);
  }

  window.swishTheme = { syncFrame: syncFrame };

  apply(stored());

  /* Another tab changed the theme */
  window.addEventListener("storage", function(ev) {
    if ( ev.key === key || ev.key === null ) {
      apply(stored());
      labelAll();
    }
  });

  document.addEventListener("click", function(ev) {
    var button = ev.target.closest && ev.target.closest("button.theme-toggle");

    if ( button ) {
      var theme = next(stored());

      store(theme);
      apply(theme);
      labelAll();
    }
  });

  document.addEventListener("DOMContentLoaded", labelAll);
})();
