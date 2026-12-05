// ams.js -- side rail navigation + photo header rotation.
// The app UI is rendered after login, so nothing here assumes elements exist
// at page load: clicks are delegated and the rotation looks the header up
// on every tick.

// Side rail: highlight the clicked tab and tell the server to switch to it.
function amsNav(btn) {
  document.querySelectorAll('.ams-nav-btn').forEach(function (b) {
    b.classList.toggle('active', b === btn);
    b.setAttribute('aria-current', b === btn ? 'page' : 'false');
  });
  if (window.Shiny) {
    Shiny.setInputValue('nav_to', btn.getAttribute('data-nav'),
                        {priority: 'event'});
  }
}

// Photo header: show slide i, update the dots.
function amsShowSlide(hero, i) {
  var slides = hero.querySelectorAll('.hero-slide');
  var dots = hero.querySelectorAll('.hero-dot');
  if (!slides.length) return;
  i = ((i % slides.length) + slides.length) % slides.length;
  slides.forEach(function (s, k) { s.classList.toggle('on', k === i); });
  dots.forEach(function (d, k) { d.classList.toggle('on', k === i); });
  hero.setAttribute('data-current', i);
}

document.addEventListener('click', function (e) {
  var dot = e.target.closest('.hero-dot');
  if (!dot) return;
  var hero = dot.closest('.ams-hero');
  amsShowSlide(hero, parseInt(dot.getAttribute('data-slide'), 10));
  hero.setAttribute('data-paused-until', Date.now() + 20000);
});

setInterval(function () {
  document.querySelectorAll('.ams-hero').forEach(function (hero) {
    if (Date.now() < parseInt(hero.getAttribute('data-paused-until') || '0', 10)) return;
    if (hero.offsetParent === null) return;  // tab not visible
    amsShowSlide(hero, parseInt(hero.getAttribute('data-current') || '0', 10) + 1);
  });
}, 8000);
