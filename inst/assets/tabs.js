(function () {
  var buttons = document.querySelectorAll('.tab-btn');
  var panels  = document.querySelectorAll('.tab-panel');

  // Force les widgets (DT, leaflet, plotly...) à recalculer leur taille
  function redimensionner() {
    window.dispatchEvent(new Event('resize'));
    if (window.jQuery && jQuery.fn.dataTable) {
      jQuery.fn.dataTable.tables({ visible: true, api: true })
        .columns.adjust().draw(false);
    }
  }

  function activate(id) {
    buttons.forEach(function (b) {
      b.classList.toggle('active', b.dataset.target === id);
    });
    panels.forEach(function (p) {
      p.classList.toggle('active', p.id === id);
    });
    history.replaceState(null, '', '#' + id);   // garde l'onglet au rechargement
    setTimeout(redimensionner, 50);
  }

  buttons.forEach(function (b) {
    b.addEventListener('click', function () { activate(b.dataset.target); });
  });

  // Navigation au clavier : flèches gauche / droite
  document.addEventListener('keydown', function (e) {
    if (e.key !== 'ArrowRight' && e.key !== 'ArrowLeft') return;
    var tag = (e.target.tagName || '').toLowerCase();
    if (tag === 'input' || tag === 'textarea' || tag === 'select') return;  // ne pas gêner la saisie (filtres DT)
    var list = Array.prototype.slice.call(buttons);
    var i = list.findIndex(function (b) { return b.classList.contains('active'); });
    var next = e.key === 'ArrowRight' ? (i + 1) % list.length
                                      : (i - 1 + list.length) % list.length;
    activate(list[next].dataset.target);
    list[next].focus();
  });

  // Ouvre l'onglet indiqué dans l'URL (ex. dashboard.html#tab-2)
  var initial = location.hash.replace('#', '');
  if (initial && document.getElementById(initial)) activate(initial);

  // Ajustement une fois la page et les widgets initialisés
  window.addEventListener('load', function () {
    setTimeout(redimensionner, 100);
  });
    document.addEventListener('click', function (e) {
  var lien = e.target.closest('a[href^="#tab-"]');
  if (!lien) return;

  var id = lien.getAttribute('href').substring(1);

  if (Array.from(panels).some(p => p.id === id)) {
    e.preventDefault();
    activate(id);
  }
});
})();

(function () {
  var bouton = document.getElementById("theme-toggle");
  if (!bouton) return;
  bouton.addEventListener("click", function () {
    var sombre = bouton.getAttribute("aria-checked") !== "true";
    document.documentElement.dataset.theme = sombre ? "dark" : "light";
    bouton.setAttribute("aria-checked", String(sombre));
  });
})();
