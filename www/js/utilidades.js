// =============================================================================
// utilidades.js
// Listeners JS para la app Shiny.
// =============================================================================

window.addEventListener("load", function() {
  if (window.Shiny && Shiny.addCustomMessageHandler) {
    Shiny.addCustomMessageHandler("sidebar-active", function(id) {
      var links = document.querySelectorAll(".app-sidebar .sidebar-link");
      links.forEach(function(link) {
        link.classList.remove("active");
      });
      var target = document.getElementById("abrir_" + id);
      if (target) target.classList.add("active");
    });
  }
});