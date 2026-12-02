
(function () {
  // Mulai selalu dari bahasa asli (Inggris): hapus cookie terjemahan lama
  var lalu = "Thu, 01 Jan 1970 00:00:00 GMT";
  document.cookie = "googtrans=; expires=" + lalu + "; path=/";
  document.cookie = "googtrans=; expires=" + lalu + "; path=/; domain=" + location.hostname;

  var kode = { id: "id", en: "en", es: "es", fr: "fr", de: "de", pt: "pt", it: "it", ar: "ar",
               hi: "hi", ja: "ja", ko: "ko", zh_cn: "zh-CN", zh_tw: "zh-TW", ru: "ru", nl: "nl", tr: "tr" };
  var menunggu = null;

  function picu(el) {
    var e = document.createEvent("HTMLEvents");
    e.initEvent("change", true, true);
    el.dispatchEvent(e);
  }

  function terapkan(lang) {
    var sel = document.querySelector("select.goog-te-combo");
    if (!sel || !sel.options.length) { menunggu = lang; return; }
    sel.value = lang;
    picu(sel);
    setTimeout(function () { picu(sel); }, 400);
  }

  window.googleTranslateElementInit = function () {
    new google.translate.TranslateElement({
      pageLanguage: "en",
      includedLanguages: "en,id,es,fr,de,pt,it,ar,hi,ja,ko,zh-CN,zh-TW,ru,nl,tr",
      autoDisplay: false
    }, "google_translate_element");
    var t = setInterval(function () {
      var sel = document.querySelector("select.goog-te-combo");
      if (sel && sel.options.length) {
        clearInterval(t);
        if (menunggu) terapkan(menunggu);
      }
    }, 300);
  };

  var s = document.createElement("script");
  s.src = "https://translate.google.com/translate_a/element.js?cb=googleTranslateElementInit";
  s.async = true;
  document.head.appendChild(s);

  function daftar() {
    if (!window.Shiny || !Shiny.addCustomMessageHandler) { setTimeout(daftar, 200); return; }
    Shiny.addCustomMessageHandler("gtranslate", function (m) { terapkan(kode[m.lang] || "en"); });
  }
  daftar();

  // Grafik, tabel, dan pemilih bahasa tidak diterjemahkan mesin (sudah memakai kamus sendiri)
  function lindungi() {
    var pilih = ".html-widget, .js-plotly-plot, .dataTables_wrapper, .lang-selector-container, .selectize-dropdown";
    document.querySelectorAll(pilih).forEach(function (el) {
      if (!el.classList.contains("notranslate")) {
        el.classList.add("notranslate");
        el.setAttribute("translate", "no");
      }
    });
  }
  var tmr = null;
  function jadwal() { clearTimeout(tmr); tmr = setTimeout(lindungi, 150); }
  document.addEventListener("DOMContentLoaded", function () {
    lindungi();
    new MutationObserver(jadwal).observe(document.body, { childList: true, subtree: true });
  });
})();

