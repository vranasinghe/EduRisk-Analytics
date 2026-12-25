// On narrow screens the result is below the form, so move to it (or to the list of errors) after Estimate.
(function () {
  let asked = false;
  $(document).on("click", "#score", function () { asked = true; });
  $(document).on("shiny:value", function (event) {
    if (event.name !== "risk_card" || !asked) return;
    asked = false;
    if (!window.matchMedia("(max-width: 991px)").matches) return;
    setTimeout(function () {
      const target = document.querySelector("#form_errors .note") || document.querySelector(".results");
      window.scrollTo({ top: target.getBoundingClientRect().top + window.scrollY - 90, behavior: "instant" });
    }, 60);
  });
})();

// A chosen page starts at its top, and the menu of small screens closes again.
(function () {
  $(document).on("shown.bs.tab", "#nav a", function () {
    window.scrollTo({ top: 0, behavior: "instant" });
    const menu = document.querySelector(".navbar-collapse.show");
    if (menu) bootstrap.Collapse.getOrCreateInstance(menu).hide();
  });
})();

// A web host ends the connection after a quiet time. Say so instead of only greying the page out.
(function () {
  $(document).on("shiny:disconnected", function () {
    if (document.getElementById("connection-lost")) return;
    const box = document.createElement("div");
    box.id = "connection-lost";
    box.setAttribute("role", "alert");
    const text = document.createElement("span");
    text.textContent = "The connection to the app has ended. Your entries are gone.";
    const button = document.createElement("button");
    button.type = "button";
    button.className = "btn btn-primary";
    button.textContent = "Start again";
    button.addEventListener("click", function () { window.location.reload(); });
    box.append(text, button);
    document.body.append(box);
  });
})();
