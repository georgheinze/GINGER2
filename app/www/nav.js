$(function () {
  $(document).scroll(function () {
    var $nav = $(".navbar-fixed-top");
    $nav.toggleClass('scrolled', $(this).scrollTop() > $nav.height());
  });
});

var width = 0;
$(document).on("shiny:connected", function(e) {
  width = window.innerWidth;
  Shiny.onInputChange("width", width);
});
$(window).resize(function(e) {
  width = window.innerWidth;
  Shiny.onInputChange("width", width);
});