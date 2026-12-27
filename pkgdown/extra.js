// Let the <picture> images of the README follow the light switch of the site.
//
// The light switch sets data-bs-theme on <html>, but a <picture> only follows the
// setting of the system. So take the light and the dark address from each
// <picture>, drop its <source>, and point the <img> at the one that matches the
// theme. Figures in the articles use extra.css instead.
(function () {
  function collect() {
    document.querySelectorAll("picture").forEach(function (picture) {
      var img = picture.querySelector("img");
      var source = picture.querySelector('source[media*="prefers-color-scheme"]');
      if (!img || !source || img.dataset.themeLight) return;
      img.dataset.themeLight = img.getAttribute("src");
      img.dataset.themeDark = source.getAttribute("srcset");
      source.parentNode.removeChild(source);
    });
  }
  function apply() {
    var dark = document.documentElement.getAttribute("data-bs-theme") === "dark";
    document.querySelectorAll("img[data-theme-light]").forEach(function (img) {
      var want = dark ? img.dataset.themeDark : img.dataset.themeLight;
      if (img.getAttribute("src") !== want) img.setAttribute("src", want);
    });
  }
  function init() {
    collect();
    apply();
    new MutationObserver(apply).observe(document.documentElement, {
      attributes: true,
      attributeFilter: ["data-bs-theme"],
    });
  }
  if (document.readyState !== "loading") init();
  else document.addEventListener("DOMContentLoaded", init);
})();
