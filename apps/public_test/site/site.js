// Behaviour for the test copy of mmcd.org: the drop-down menus, the phone menu, "back to top",
// and the height of the embedded "where we're working" lists.
// (The real site's theme does this with jQuery and about 700 KB of scripts; this copy needs none of it.)
(function () {
  "use strict";

  var PHONE_WIDTH = 768;                       // the theme switches to the phone menu below this width
  var menu = document.getElementById("menu");
  var slide = document.getElementById("Side_slide");
  var overlay = document.getElementById("body_overlay");
  var menuButton = document.querySelector(".responsive-menu-toggle");
  var menuHome = document.querySelector("#Top_bar .menu_wrapper");
  var slideMenuHome = document.querySelector("#Side_slide .menu_wrapper");

  // ---- drop-down menus ----
  function submenuOf(item) { return item.querySelector(":scope > ul.sub-menu"); }

  function setSubmenu(item, isOpen) {
    var submenu = submenuOf(item);
    if (!submenu) return;
    item.classList.toggle("hover", isOpen);
    submenu.style.display = isOpen ? "block" : "";
    submenu.setAttribute("aria-expanded", isOpen ? "true" : "false");
  }

  if (menu) {
    menu.querySelectorAll("li.submenu").forEach(function (item) {
      // mouse, on a wide screen
      item.addEventListener("mouseenter", function () { if (window.innerWidth >= PHONE_WIDTH) setSubmenu(item, true); });
      item.addEventListener("mouseleave", function () { if (window.innerWidth >= PHONE_WIDTH) setSubmenu(item, false); });
      // keyboard: open while focus is inside, close when it leaves
      item.addEventListener("focusin", function () { if (window.innerWidth >= PHONE_WIDTH) setSubmenu(item, true); });
      item.addEventListener("focusout", function (event) {
        if (window.innerWidth >= PHONE_WIDTH && !item.contains(event.relatedTarget)) setSubmenu(item, false);
      });
      item.addEventListener("keydown", function (event) {
        if (event.key === "Escape") { setSubmenu(item, false); item.querySelector(":scope > a").focus(); }
      });
      // phone: the little arrow opens and closes the sub-menu
      var toggle = item.querySelector(":scope > a.menu-toggle");
      if (toggle) toggle.addEventListener("click", function (event) {
        event.preventDefault();
        setSubmenu(item, !item.classList.contains("hover"));
      });
    });
  }

  // ---- phone menu: the menu moves into the slide-in panel on a narrow screen ----
  function setSlide(isOpen) {
    slide.style.right = isOpen ? "0px" : "";
    slide.setAttribute("aria-expanded", isOpen ? "true" : "false");
    overlay.style.setProperty("display", isOpen ? "block" : "none", "important");
    if (menuButton) menuButton.classList.toggle("active", isOpen);
  }

  function placeMenu() {
    if (!menu || !slide) return;
    var isPhone = window.innerWidth < PHONE_WIDTH;
    var target = isPhone ? slideMenuHome : menuHome;
    if (menu.parentNode !== target) target.insertBefore(menu, isPhone ? null : target.firstChild);
    if (!isPhone) setSlide(false);
  }

  if (menuButton && slide) {
    menuButton.addEventListener("click", function (event) { event.preventDefault(); setSlide(!menuButton.classList.contains("active")); });
    slide.querySelector(".close-wrapper .close").addEventListener("click", function (event) { event.preventDefault(); setSlide(false); });
    overlay.addEventListener("click", function () { setSlide(false); });
    document.addEventListener("keydown", function (event) { if (event.key === "Escape") setSlide(false); });
    window.addEventListener("resize", placeMenu);
    placeMenu();
  }

  // ---- back to top ----
  var backToTop = document.getElementById("back_to_top");
  if (backToTop) {
    window.addEventListener("scroll", function () { backToTop.classList.toggle("focus", window.scrollY > 200); });
    backToTop.addEventListener("click", function (event) { event.preventDefault(); window.scrollTo({ top: 0 }); });
  }

  // ---- embedded "where we're working" pages ----
  // The lists page tells its parent how tall it is (a page cannot read that from inside another site's frame).
  var workFrames = document.querySelectorAll("iframe.work-today-frame");
  window.addEventListener("message", function (event) {
    workFrames.forEach(function (frame) {
      var fromThisFrame = event.source === frame.contentWindow && event.origin === new URL(frame.src, window.location.href).origin;
      var message = event.data;
      if (fromThisFrame && message && message.type === "working-today-height" && message.height > 0) {
        frame.style.height = message.height + "px";
      }
    });
  });
})();
