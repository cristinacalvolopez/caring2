// caring2 · utilidades del navegador

// Traducción de los textos de este archivo y de editor.js: t_("texto en español", a, b…). La página
// recibe las traducciones en window.caringI18n (ver traducciones_js() en R/i18n.R); cada %s se cambia
// por el argumento que le toca.
window.t_ = function (s) {
  var d = window.caringI18n, r = (d && d[s]) || s, a = arguments, i = 1;
  return a.length > 1 ? r.replace(/%s/g, function () { return i < a.length ? a[i++] : ""; }) : r;
};

// Botón «Copiar al portapapeles» de las ventanas «Código R» (bloque_codigo() en R/codigo_modal.R)
window.caringCopiar = function (boton) {
  var bloque = document.getElementById(boton.getAttribute("data-codigo"));
  var texto = bloque.textContent;
  function hecho() {
    boton.textContent = t_("Copiado");
    setTimeout(function () { boton.textContent = t_("Copiar al portapapeles"); }, 2000);
  }
  // sin https el navegador no da acceso al portapapeles: se copia a la manera antigua
  function antiguo() {
    var caja = document.createElement("textarea");
    caja.value = texto;
    boton.parentNode.appendChild(caja);
    caja.select();
    if (document.execCommand("copy")) hecho();
    caja.remove();
  }
  if (navigator.clipboard && window.isSecureContext) navigator.clipboard.writeText(texto).then(hecho, antiguo);
  else antiguo();
};

(function () {
  var COOKIE = "caring_session";

  // Algunos visores (paneles de editores, iframes) no dejan usar cookies:
  // en ese caso caring2 funciona igual, solo que sin "Recordarme".
  function getCookie(name) {
    try {
      var m = document.cookie.match(new RegExp("(?:^|; )" + name + "=([^;]*)"));
      return m ? decodeURIComponent(m[1]) : "";
    } catch (e) { return ""; }
  }
  function setCookie(value) {
    try { document.cookie = value; } catch (e) { /* sin cookies */ }
  }

  // Dónde está cada cual (ver R/volver.R): en la pestaña, para reconectar o recargar, y una copia en el navegador
  // para cuando se ha cerrado del todo, que solo vale unas horas.
  var LUGAR = "caring_lugar", VALE = 12 * 3600 * 1000;
  function guardarLugar(m) {
    try {
      if (m) {
        sessionStorage.setItem(LUGAR, JSON.stringify(m));
        localStorage.setItem(LUGAR, JSON.stringify({ cuando: Date.now(), lugar: m }));
      } else {
        sessionStorage.removeItem(LUGAR);
        localStorage.removeItem(LUGAR);
      }
    } catch (e) { /* sin almacenamiento */ }
  }
  function leerLugar() {
    try {
      var propio = JSON.parse(sessionStorage.getItem(LUGAR));
      if (propio) return propio;
      var copia = JSON.parse(localStorage.getItem(LUGAR));
      return copia && Date.now() - copia.cuando < VALE ? copia.lugar : null;
    } catch (e) { return null; }
  }
  Shiny.addCustomMessageHandler("caring-lugar", guardarLugar);
  // las horas cuentan desde que se cierra, no desde el último cambio de sitio
  window.addEventListener("pagehide", function () {
    try { var m = JSON.parse(sessionStorage.getItem(LUGAR)); if (m) guardarLugar(m); } catch (e) { /* sin almacenamiento */ }
  });

  // Idioma: el que eligió la persona (cookie caring_lang) o, si no, el de su navegador
  var IDIOMAS = ["es", "en"];
  function idiomaElegido() {
    var l = getCookie("caring_lang");
    if (IDIOMAS.indexOf(l) >= 0) return l;
    var nav = (navigator.languages || [navigator.language || "es"]).map(function (x) { return String(x).slice(0, 2).toLowerCase(); });
    for (var i = 0; i < nav.length; i++) if (IDIOMAS.indexOf(nav[i]) >= 0) return nav[i];
    return "es";
  }
  window.caringSetLang = function (l) {
    if (IDIOMAS.indexOf(l) < 0) return;
    setCookie("caring_lang=" + l + "; path=/; max-age=" + 365 * 24 * 3600 + "; SameSite=Lax");
    location.reload();
  };

  // Al conectar, el servidor recibe el token de sesión guardado (si existe).
  var sent = false;
  function sendAuth() {
    if (sent || !window.Shiny || !Shiny.setInputValue) return;
    sent = true;
    // antes que el token: con él, el servidor ya puede devolver a cada cual donde estaba
    Shiny.setInputValue("lugar_previo", leerLugar(), { priority: "event" });
    // y el idioma, para que la primera pantalla ya salga en el suyo (ver R/i18n.R)
    Shiny.setInputValue("caring_lang", idiomaElegido(), { priority: "event" });
    Shiny.setInputValue("auth_token", getCookie(COOKIE) || "", { priority: "event" });
  }
  $(document).on("shiny:connected", sendAuth);
  $(function () {
    if (window.Shiny && Shiny.shinyapp && Shiny.shinyapp.isConnected && Shiny.shinyapp.isConnected()) sendAuth();
  });

  // La cookie se limita a la ruta de la app (p. ej. /caring/) para no mezclarse con otras webs del dominio.
  function cookiePath() {
    var p = window.location.pathname || "/";
    return p.substring(0, p.lastIndexOf("/") + 1) || "/";
  }

  Shiny.addCustomMessageHandler("caring-set-cookie", function (m) {
    var c = COOKIE + "=" + encodeURIComponent(m.token) + "; path=" + cookiePath() + "; SameSite=Lax";
    if (m.days) c += "; max-age=" + Math.round(m.days * 86400);
    if (m.secure) c += "; Secure";
    setCookie(c);
  });

  Shiny.addCustomMessageHandler("caring-clear-cookie", function (m) {
    setCookie(COOKIE + "=; path=" + cookiePath() + "; max-age=0; SameSite=Lax");
    setCookie(COOKIE + "=; path=/; max-age=0; SameSite=Lax");
  });

  // El paso marcado en la barra azul es siempre el del panel que se ve (se haya pulsado el paso, una opción
  // de su menú o abierto el proyecto directamente en él).
  $(document).on("shown.bs.tab", "#project-panels [data-value]", function () {
    var paso = this.getAttribute("data-value");
    document.querySelectorAll(".c-step[data-step]").forEach(function (b) {
      var es = b.getAttribute("data-step") === paso;
      b.classList.toggle("active", es);
      if (es) b.setAttribute("aria-current", "step"); else b.removeAttribute("aria-current");
    });
  });

  // Al bajar por la página: cuando la franja del proyecto (nombre, Código R, Descargar datos…) queda tapada por
  // la barra azul, el nombre del proyecto aparece junto al logo; y, si se ha bajado más de una pantalla y media,
  // el botón «Volver arriba». El nombre abre un menú con las acciones de la franja (Código R, Descargar datos…).
  var tr = function (s) { return typeof window.t_ === "function" ? window.t_(s) : s; };   // t_(): textos traducidos
  var arriba = null, pendiente = false;
  function alPrincipio() {
    var suave = !(window.matchMedia && window.matchMedia("(prefers-reduced-motion: reduce)").matches);
    window.scrollTo({ top: 0, behavior: suave ? "smooth" : "auto" });
    var main = document.getElementById("main");
    if (main) main.focus({ preventScroll: true });
  }
  function revisarScroll() {
    pendiente = false;
    var bar = document.querySelector(".c-topbar-fixed");
    if (!bar) return;
    var alto = bar.getBoundingClientRect().height;
    var proj = document.querySelector(".c-bar-proj-wrap"), franja = document.querySelector(".c-projectbar");
    if (proj && franja) {
      var nombre = ((franja.querySelector(".pname") || {}).textContent || "").trim();
      var tapada = franja.getBoundingClientRect().bottom <= alto + 1;
      var span = proj.querySelector(".c-bar-proj-name");
      if (span.textContent !== nombre) span.textContent = nombre;
      if (!(tapada && nombre) && !proj.hidden) {           // vuelve a verse la franja: se cierra el menú
        var tg = proj.querySelector("[data-bs-toggle]");
        if (window.bootstrap && tg) bootstrap.Dropdown.getOrCreateInstance(tg).hide();
      }
      proj.hidden = !(tapada && nombre);
    }
    if (!arriba) {
      arriba = document.createElement("button");
      arriba.type = "button"; arriba.className = "c-arriba"; arriba.hidden = true;
      arriba.title = tr("Volver arriba"); arriba.setAttribute("aria-label", tr("Volver arriba"));
      arriba.innerHTML = "<span aria-hidden=\"true\">↑</span>";
      arriba.addEventListener("click", alPrincipio);
      document.body.appendChild(arriba);
    }
    // en Análisis, con menús y tablas largos, sale antes que en el resto
    var analizar = document.querySelector(".c-analizar");
    var pantallas = analizar && analizar.offsetParent ? 0.5 : 1.5;
    arriba.hidden = window.scrollY < window.innerHeight * pantallas || !!document.querySelector(".c-public");
  }
  function pedirRevision() { if (!pendiente) { pendiente = true; window.requestAnimationFrame(revisarScroll); } }
  window.addEventListener("scroll", pedirRevision, { passive: true });
  window.addEventListener("resize", pedirRevision);
  $(document).on("shiny:value shown.bs.tab", pedirRevision);
  // Menú del proyecto en la barra: copia las acciones de la franja del proyecto y, al elegir una, pulsa
  // la original (así sirven las descargas y los botones que solo aparecen en algunos proyectos).
  function textoDe(el) {
    var c = el.cloneNode(true);
    c.querySelectorAll(".c-badge").forEach(function (b) { b.textContent = " (" + b.textContent + ")"; });
    return c.textContent.replace(/\s+/g, " ").trim();
  }
  function rellenarMenusProyecto() {
    var acc = document.querySelector(".c-projectbar .c-projectactions");
    document.querySelectorAll(".c-menu-proj").forEach(function (ul) {
      ul.innerHTML = "";
      function li(hijo) { var l = document.createElement("li"); l.appendChild(hijo); ul.appendChild(l); }
      function item(txt, fn, title) {
        var b = document.createElement("button");
        b.type = "button"; b.className = "dropdown-item"; b.textContent = txt;
        if (title) b.title = title;
        b.addEventListener("click", fn); li(b);
      }
      function cabecera(txt) { var h = document.createElement("h6"); h.className = "dropdown-header"; h.textContent = txt; li(h); }
      if (ul.closest(".c-bar-proj-wrap")) {
        item(tr("Ir al principio del proyecto"), alPrincipio);
        var hr = document.createElement("hr"); hr.className = "dropdown-divider"; li(hr);
      } else cabecera(tr("Proyecto"));
      if (!acc) return;
      acc.querySelectorAll("button, a").forEach(function (el) {
        if (el.closest(".dropdown-menu") || el.offsetParent === null) return;
        if (el.classList.contains("dropdown-toggle")) {
          var menu = el.parentElement.querySelector(".dropdown-menu");
          if (!menu) return;
          cabecera(textoDe(el));
          menu.querySelectorAll(".dropdown-item").forEach(function (it) {
            item(textoDe(it), function () { it.click(); }, it.title);
          });
        } else item(textoDe(el), function () { el.click(); }, el.title);
      });
      if (!ul.closest(".c-bar-proj-wrap")) { var hr2 = document.createElement("hr"); hr2.className = "dropdown-divider"; li(hr2); }
    });
  }
  $(document).on("show.bs.dropdown", function (e) { if (e.target.closest && e.target.closest(".c-topbar")) rellenarMenusProyecto(); });

  // Quita ?verificar= / ?recuperar= de la barra de direcciones una vez usados.
  Shiny.addCustomMessageHandler("caring-clean-url", function (m) {
    if (window.history && window.history.replaceState) {
      window.history.replaceState({}, document.title, window.location.pathname);
    }
  });

  // Abre un HTML (red o presentación) en una pestaña nueva sin pasar por el servidor.
  // El HTML lleva código (y texto de los datos del proyecto), así que NO se abre como blob: (que
  // comparte origen con la aplicación y podría leer la sesión). La pestaña lleva solo un marco con
  // sandbox y sin allow-same-origin: el documento se ejecuta aislado, con origen propio.
  Shiny.addCustomMessageHandler("caring-open-html", function (m) {
    var w = window.open("", "_blank");
    if (!w) { alert(t_("El navegador ha bloqueado la ventana emergente. Permite las ventanas emergentes para caring2.")); return; }
    try { w.opener = null; } catch (e) {}
    var d = w.document;
    d.open();
    d.write("<!DOCTYPE html><html lang=\"" + (document.documentElement.lang || "es") + "\"><head><meta charset=\"utf-8\"><title>caring2</title>" +
            "<style>html,body{margin:0;height:100%;background:#000}iframe{display:block;border:0;width:100%;height:100%;background:#fff}</style>" +
            "</head><body></body></html>");
    d.close();
    if (m.title) d.title = m.title;
    var f = d.createElement("iframe");
    f.setAttribute("sandbox", "allow-scripts allow-downloads");
    f.setAttribute("title", m.title || "caring2");
    f.srcdoc = m.html;
    // las teclas (flechas de la presentación) llegan al marco solo si tiene el foco
    f.addEventListener("load", function () { try { f.focus(); f.contentWindow.focus(); } catch (e) {} });
    d.body.appendChild(f);
  });

  // Al pulsar «Analizar», si los resultados no están a la vista (en el móvil quedan debajo del menú), se va a ellos.
  Shiny.addCustomMessageHandler("caring-ver-resultado", function (m) {
    setTimeout(function () {
      var r = document.getElementById(m.id), barra = document.querySelector(".c-topbar-fixed");
      if (!r) return;
      var arriba = r.getBoundingClientRect().top;
      if (arriba < (barra ? barra.offsetHeight : 0) || arriba > window.innerHeight * 0.6)
        r.scrollIntoView({ behavior: "smooth", block: "start" });
    }, 300);
  });

  // Oculta o muestra columnas de una tabla reactable sin volver a dibujarla (conserva el orden elegido).
  Shiny.addCustomMessageHandler("caring-hide-columns", function (m) {
    try { Reactable.setHiddenColumns(m.id, m.hidden || []); } catch (e) {}
  });

  // Acciones con identificador (tarjetas de proyecto, historial, etc.)
  window.caringAction = function (input, id, action, ev) {
    if (ev) { ev.stopPropagation(); ev.preventDefault(); }
    Shiny.setInputValue(input, { id: id, action: action, t: Date.now() }, { priority: "event" });
  };

  // Comprueba el tamaño del archivo antes de subirlo (el límite lo fija Administración).
  document.addEventListener("change", function (e) {
    var t = e.target;
    if (!t || t.type !== "file" || !t.closest) return;
    var box = t.closest("[data-max-mb]");
    if (!box) return;
    var container = t.closest(".shiny-input-container") || box;
    var msg = container.querySelector(".c-size-error");
    if (msg) msg.remove();
    var max = parseFloat(box.getAttribute("data-max-mb")) * 1024 * 1024;
    var f = t.files && t.files[0];
    if (f && max > 0 && f.size > max) {
      e.stopImmediatePropagation();
      e.stopPropagation();
      t.value = "";
      var mb = function (b) { return (b / 1024 / 1024).toLocaleString(document.documentElement.lang === "en" ? "en-US" : "es-ES", { maximumFractionDigits: 1 }); };
      msg = document.createElement("div");
      msg.className = "c-msg-error c-size-error";
      msg.style.marginTop = "6px";
      msg.textContent = t_("«%s» pesa %s MB y el máximo permitido es %s MB. Pide al equipo de administración que amplíe el límite.",
        f.name, mb(f.size), mb(max));
      container.appendChild(msg);
    }
  }, true);

  // Pulsar Enter en un formulario de acceso equivale a pulsar su botón.
  $(document).on("keydown", "[data-enter-click] input", function (e) {
    if (e.key === "Enter") {
      var target = $(this).closest("[data-enter-click]").attr("data-enter-click");
      setTimeout(function () { $("#" + target).trigger("click"); }, 50);
    }
  });
})();

// Errores que llegan a una salida sin pasar por error_es() (fallos imprevistos): se
// muestran en español; el texto original queda como detalle técnico.
(function () {
  var conocidos = [
    [/subscript out of bounds|subíndice fuera de\s+los límites/i, t_("Se ha pedido un elemento que no existe (índice fuera de los límites).")],
    [/object '([^']+)' not found/i, t_("No existe «$1».")],
    [/undefined columns selected/i, t_("Alguna de las variables elegidas no existe.")],
    [/non-numeric argument/i, t_("Se ha intentado hacer una operación numérica con una variable que no es numérica.")],
    [/missing value where TRUE\/FALSE needed|valor ausente donde TRUE\/FALSE es necesario/i, t_("Hay valores perdidos (o categorías sin etiqueta) donde se necesitaba un sí/no.")],
    [/argument is of length zero/i, t_("Falta un valor necesario.")],
    [/An error has occurred/i, t_("Ha ocurrido un error inesperado. Si se repite, avisa a la administración de caring2.")]
  ];
  var ingles = /\b(the|of|is|are|not|must|be|argument|object|cannot|could|found|invalid|undefined|missing|length|unused|specify|please|error|should|need|failed|unable|with|to)\b/i;
  var espanol = /[áéíóúñ¿¡]|\b(el|la|los|las|de|del|que|una?|para|con|hay)\b/;
  function traducir(msg) {
    if (!msg) return msg;
    for (var i = 0; i < conocidos.length; i++) {
      if (conocidos[i][0].test(msg)) return msg.replace(/^[\s\S]*$/, function (m) { var r = m.match(conocidos[i][0]); return conocidos[i][1].replace("$1", r && r[1] ? r[1] : ""); });
    }
    // en inglés, el mensaje original ya se entiende
    if (document.documentElement.lang === "es" && ingles.test(msg) && !espanol.test(msg))
      return t_("No se ha podido mostrar este apartado (detalle técnico: %s).", msg);
    return msg;
  }
  window.caringTraducirError = traducir;
  $(document).on("shiny:error", function (ev) {
    if (ev.error && typeof ev.error.message === "string") ev.error.message = traducir(ev.error.message);
  });
})();

// Textos de la barra de subida de archivos de Shiny en español.
(function () {
  if (document.documentElement.lang !== "es") return;
  var es = { "Upload complete": "Archivo subido", "Finishing upload": "Terminando la subida…" };
  new MutationObserver(function (muts) {
    muts.forEach(function (m) {
      var el = m.target.nodeType === 3 ? m.target.parentNode : m.target;
      if (!el || !el.classList || !el.classList.contains("progress-bar")) return;
      var t = (el.textContent || "").trim();
      if (es[t]) el.textContent = es[t];
    });
  }).observe(document.documentElement, { subtree: true, childList: true, characterData: true });
})();

// Visita guiada: resalta un elemento y explica para qué sirve. Se muestra una vez (se recuerda en
// este navegador) y se puede volver a ver desde Ayuda. Los pasos sin elemento visible se saltan.
// Mientras dura, la página no se desplaza: la visita lleva cada elemento a la vista (sin animación).
(function () {
  var T = null;
  function visible(el) { if (!el) return false; var r = el.getBoundingClientRect(); return r.width > 0 && r.height > 0; }
  function done(key) { try { return localStorage.getItem("caring_tour_" + key) === "1"; } catch (e) { return false; } }
  function mark(key) { try { localStorage.setItem("caring_tour_" + key, "1"); } catch (e) {} }
  function lockScroll(on) {
    var de = document.documentElement, b = document.body;
    if (on) {
      T.saved = { de: de.style.overflow, b: b.style.overflow, sb: de.style.scrollBehavior };
      de.style.scrollBehavior = "auto";            // sin desplazamiento animado (Bootstrap lo activa)
      de.style.overflow = "hidden"; b.style.overflow = "hidden";
    } else if (T && T.saved) {
      // Si la visita empezó mientras se cerraba una ventana, lo guardado es el bloqueo de
      // la ventana («hidden»): no se restaura, o la página se quedaría sin desplazamiento.
      var modal = !!document.querySelector(".modal.show");
      de.style.overflow = T.saved.de === "hidden" && !modal ? "" : T.saved.de;
      b.style.overflow = T.saved.b === "hidden" && !modal ? "" : T.saved.b;
      de.style.scrollBehavior = T.saved.sb;
    }
  }
  function stop(e) { e.preventDefault(); }
  function close() {
    if (!T) return;
    mark(T.key);
    (T.marks || []).forEach(mark);        // visitas que esta ya incluye (p. ej. las novedades)
    lockScroll(false);
    [T.hl, T.pop].forEach(function (n) { if (n && n.parentNode) n.parentNode.removeChild(n); });
    document.removeEventListener("keydown", T.onkey, true);
    window.removeEventListener("resize", T.reflow);
    window.removeEventListener("scroll", T.reflow, true);
    document.removeEventListener("wheel", stop, { passive: false });
    document.removeEventListener("touchmove", stop, { passive: false });
    var f = T.prevFocus;
    T = null;
    if (f && f.focus) try { f.focus(); } catch (e) {}
  }
  // Lleva el elemento a la vista sin animación y devuelve su posición
  function bringIntoView(el) {
    var r = el.getBoundingClientRect(), vh = innerHeight;
    if (r.top < 70 || r.bottom > vh - 20) {
      var y = window.scrollY + r.top - Math.max(80, (vh - Math.min(r.height, vh * 0.6)) / 2);
      document.documentElement.style.overflow = "";             // permitir el salto un instante
      window.scrollTo({ top: Math.max(0, y), left: 0, behavior: "instant" });
      document.documentElement.style.overflow = "hidden";
    }
  }
  function place() {
    if (!T || !T.el) return;
    var r = T.el.getBoundingClientRect(), pad = 6, vw = innerWidth, vh = innerHeight;
    // solo la parte visible (los elementos muy altos, como la lista de variables)
    var top = Math.max(r.top, 4), bottom = Math.min(r.bottom, vh - 4);
    if (bottom < top) bottom = top + 20;
    T.hl.style.left = (r.left - pad) + "px"; T.hl.style.top = (top - pad) + "px";
    T.hl.style.width = (r.width + 2 * pad) + "px"; T.hl.style.height = (bottom - top + 2 * pad) + "px";
    var pw = T.pop.offsetWidth, ph = T.pop.offsetHeight;
    var y = bottom + 14 + ph <= vh - 10 ? bottom + 14 : (top - ph - 14 >= 10 ? top - ph - 14 : vh - ph - 16);
    var x = Math.min(Math.max(10, r.left), vw - pw - 10);
    T.pop.style.top = Math.min(Math.max(10, y), Math.max(10, vh - ph - 10)) + "px";   // siempre dentro de la pantalla
    T.pop.style.left = Math.max(10, x) + "px";
  }
  function show(i) {
    var steps = T.steps, dir = i >= T.i ? 1 : -1;
    while (i >= 0 && i < steps.length && !visible(document.querySelector(steps[i].sel))) i += dir;
    if (i < 0 || i >= steps.length) return close();
    T.i = i;
    T.el = document.querySelector(steps[i].sel);
    bringIntoView(T.el);
    var vis = steps.filter(function (s) { return visible(document.querySelector(s.sel)); });
    var n = vis.length, pos = vis.indexOf(steps[i]) + 1;
    T.pop.innerHTML = "";
    var h = document.createElement("h2"); h.id = "c-tour-title"; h.textContent = steps[i].title;
    var p = document.createElement("p"); p.textContent = steps[i].text;
    var foot = document.createElement("div"); foot.className = "c-tour-foot";
    var cnt = document.createElement("span"); cnt.className = "small-2"; cnt.textContent = t_("%s de %s", pos, n);
    var bx = document.createElement("div"); bx.className = "d-flex gap-2";
    function btn(txt, cls, fn) { var b = document.createElement("button"); b.type = "button"; b.className = "btn btn-sm " + cls; b.textContent = txt; b.onclick = fn; return b; }
    if (pos > 1) bx.appendChild(btn(t_("Anterior"), "btn-light-c", function () { show(T.i - 1); }));
    var last = pos === n;
    var next = btn(last ? t_("Terminar") : t_("Siguiente"), "btn-primary", function () { last ? close() : show(T.i + 1); });
    bx.appendChild(next);
    foot.appendChild(cnt); foot.appendChild(btn(t_("Saltar la visita"), "btn-link-c", close)); foot.appendChild(bx);
    T.pop.appendChild(h); T.pop.appendChild(p); T.pop.appendChild(foot);
    place();
    requestAnimationFrame(function () { place(); if (T) next.focus({ preventScroll: true }); });
  }
  window.caringTour = function (steps, key, force, marks) {
    if (!steps || !steps.length || (!force && done(key))) return;
    if (T) close();
    var hl = document.createElement("div"); hl.className = "c-tour-hl"; hl.setAttribute("aria-hidden", "true");
    var pop = document.createElement("div"); pop.className = "c-tour-pop"; pop.setAttribute("role", "dialog");
    pop.setAttribute("aria-modal", "true"); pop.setAttribute("aria-labelledby", "c-tour-title");
    document.body.appendChild(hl); document.body.appendChild(pop);
    T = { steps: steps, key: key, i: 0, hl: hl, pop: pop, prevFocus: document.activeElement, marks: marks || [] };
    lockScroll(true);
    T.reflow = function () { place(); };
    T.onkey = function (e) {
      if (["Escape", "ArrowRight", "ArrowLeft"].indexOf(e.key) >= 0) e.stopPropagation();   // no llegan a la página de debajo
      if (e.key === "Escape") { e.preventDefault(); close(); }
      else if (e.key === "Tab") {                       // el foco no sale del recuadro de la visita
        var bs = T.pop.querySelectorAll("button");
        if (!bs.length) return;
        var i = Array.prototype.indexOf.call(bs, document.activeElement);
        e.preventDefault();
        bs[(i + (e.shiftKey ? -1 : 1) + bs.length) % bs.length].focus({ preventScroll: true });
      }
      else if (e.key === "ArrowRight") { e.preventDefault(); show(T.i + 1); }
      else if (e.key === "ArrowLeft") { e.preventDefault(); show(T.i - 1); }
      else if (["PageDown", "PageUp", "Home", "End", "ArrowDown", "ArrowUp", " "].indexOf(e.key) >= 0 && !e.target.closest(".c-tour-pop")) e.preventDefault();
    };
    document.addEventListener("keydown", T.onkey, true);
    window.addEventListener("resize", T.reflow);
    window.addEventListener("scroll", T.reflow, true);
    document.addEventListener("wheel", stop, { passive: false });          // la página no se mueve durante la visita
    document.addEventListener("touchmove", stop, { passive: false });
    show(0);
  };
  if (window.Shiny) Shiny.addCustomMessageHandler("caring-tour", function (m) {
    setTimeout(function () {
      // m.alt: otra visita para quien ya hizo esta (p. ej. las novedades); también se ve una sola vez
      if (!m.force && m.alt && done(m.key)) window.caringTour(m.alt.steps, m.alt.key, false);
      else window.caringTour(m.steps, m.key, m.force, m.marks);
    }, m.delay || 0);
  });
})();

// Accesibilidad ------------------------------------------------------------------------------
// Ajustes que Shiny y sus componentes no traen de serie: nombre de las ventanas, etiquetas de los
// desplegables, avisos que se leen en voz alta y filas de tabla que se pueden usar con el teclado.
(function () {
  var uid = 0;
  function fix(root) {
    if (!root || !root.querySelectorAll) return;
    // Ventanas (modales): se anuncian con su título, que pasa a ser un encabezado de nivel 2
    var modals = Array.prototype.slice.call(root.querySelectorAll(".modal"));
    if (root.classList && root.classList.contains("modal")) modals.push(root);
    modals.forEach(function (m) {
      var t = m.querySelector(".modal-title");
      if (!t) return;
      if (!t.id) t.id = "c-modal-title-" + (++uid);
      m.setAttribute("aria-labelledby", t.id);
      if (/^H[3-6]$/.test(t.tagName)) { t.setAttribute("role", "heading"); t.setAttribute("aria-level", "2"); }
    });
    // Desplegables con buscador (selectize): toman el texto de su etiqueta, aunque esté oculta
    root.querySelectorAll("input[id$='-selectized']").forEach(function (inp) {
      if (inp.getAttribute("aria-label")) return;
      var base = inp.id.replace(/-selectized$/, "");
      var lab = document.querySelector("label[for='" + base + "'], label[for='" + inp.id + "'], #" + CSS.escape(base) + "-label");
      var sel = document.getElementById(base);
      var txt = (lab && lab.textContent.trim()) || (sel && sel.getAttribute("aria-label")) || inp.getAttribute("placeholder") || "";
      if (txt) inp.setAttribute("aria-label", txt);
    });
    // Pestañas ocultas sin texto (p. ej. «recuperar contraseña»): fuera del recorrido con Tab
    root.querySelectorAll(".nav-link").forEach(function (a) {
      if (!a.textContent.trim() && !a.getAttribute("aria-label")) { a.setAttribute("tabindex", "-1"); a.setAttribute("aria-hidden", "true"); }
    });
    // Filas de tabla que se abren al pulsarlas: también con Tab + Intro
    root.querySelectorAll(".c-rows-kbd .rt-tbody .rt-tr").forEach(function (tr) {
      if (tr.hasAttribute("tabindex") || tr.classList.contains("-padRow")) return;
      tr.setAttribute("tabindex", "0");
      var first = tr.querySelector(".rt-td:not(.rt-td-select)");
      if (first) tr.setAttribute("aria-label", t_("Abrir %s", first.textContent.trim()));
    });
    // Mensajes de los formularios (contraseña incorrecta, enlace enviado…): se leen al aparecer
    root.querySelectorAll(".c-msg-error:not([aria-live]), .c-msg-ok:not([aria-live])").forEach(function (m) {
      m.setAttribute("aria-live", m.classList.contains("c-msg-error") ? "assertive" : "polite");
    });
    // Ventanas de red y de informes: un título para el lector de pantalla
    root.querySelectorAll("iframe:not([title])").forEach(function (f) { f.setAttribute("title", t_("Contenido incrustado")); });
  }
  $(document).on("keydown", ".c-rows-kbd .rt-tbody .rt-tr", function (e) {
    if ((e.key === "Enter" || e.key === " ") && e.target === this) {
      e.preventDefault();
      var td = this.querySelector(".rt-td:not(.rt-td-select)");   // la primera celda que no es la casilla
      if (td) td.click();
    }
  });
  // Los avisos (notificaciones) se leen en voz alta; los de error, con prioridad
  function liveRegion() {
    var p = document.getElementById("shiny-notification-panel");
    if (p && !p.getAttribute("aria-live")) { p.setAttribute("aria-live", "polite"); p.setAttribute("role", "status"); }
    if (p) p.querySelectorAll(".shiny-notification-error:not([role])").forEach(function (n) { n.setAttribute("role", "alert"); });
  }
  var pending = false;
  new MutationObserver(function () {
    if (pending) return;
    pending = true;
    requestAnimationFrame(function () { pending = false; fix(document); liveRegion(); });
  }).observe(document.documentElement, { subtree: true, childList: true });
  $(function () { fix(document); });
  // Al abrir una ventana, el foco va dentro; al cerrarla, vuelve a donde estaba
  var lastFocus = null;
  $(document).on("show.bs.modal", function (e) { lastFocus = document.activeElement; fix(e.target); });
  $(document).on("shown.bs.modal", function (e) { fix(e.target); });
  $(document).on("hidden.bs.modal", function () {
    if (lastFocus && document.body.contains(lastFocus) && lastFocus.focus) try { lastFocus.focus(); } catch (e) {}
    lastFocus = null;
    unlock();
  });
  // Cuando una ventana sustituye a otra (p. ej. «Nuevo proyecto» → «Estudio del CIS»),
  // Bootstrap toma como estado normal el de la página ya bloqueada y, al cerrarlas,
  // la deja sin desplazamiento. Si no queda ninguna ventana abierta ni la visita
  // guiada en marcha, se devuelve el desplazamiento.
  // Solo actúa si la página se ha quedado bloqueada (clase modal-open, fondo oscuro o
  // overflow:hidden que Bootstrap restaura como «normal»); si no, no hace nada.
  var unlockTimer = null;
  function unlock() {
    clearTimeout(unlockTimer);
    unlockTimer = setTimeout(function () {
      var b = document.body, de = document.documentElement;
      var bloqueada = b.classList.contains("modal-open") || document.querySelector(".modal-backdrop") ||
                      b.style.overflow === "hidden" || de.style.overflow === "hidden";
      if (!bloqueada) return;
      if (document.querySelector(".modal.show, .modal.fade:not(.d-none)[style*='display: block']")) return;
      if (document.getElementById("c-tour-title")) return;          // la visita bloquea el desplazamiento a propósito
      b.classList.remove("modal-open");
      b.style.overflow = ""; b.style.paddingRight = "";
      de.style.overflow = ""; de.style.paddingRight = "";
      document.querySelectorAll(".modal-backdrop").forEach(function (el) { el.remove(); });
    }, 400);
  }
  $(document).on("shiny:idle", unlock);
})();

// Pasar a la variable anterior o siguiente de la lista -----------------------------------
// Los botones del editor (.c-vnav) llevan data-table (la tabla de variables), data-pick (el input que abre una
// variable) y data-var (la abierta). Se recorren las filas en el orden en que se ven, con la búsqueda y el orden
// de columnas incluidos; si hay dos o más variables marcadas con la casilla, solo las marcadas. Los conjuntos
// de respuesta múltiple (claves «mr:…») no cuentan: no se abren en este editor.
(function () {
  var hooked = {};
  function vars(k) { return k && k.indexOf("mr:") !== 0; }
  function vecinas(nav) {
    var id = nav.getAttribute("data-table"), cur = nav.getAttribute("data-var"), st = null;
    try { st = Reactable.getState(id); } catch (e) { return null; }
    if (!st || !st.sortedData) return null;
    var filas = st.sortedData.map(function (r) { return r.clave; }).filter(vars);
    var marcadas = (st.selected || []).map(function (i) { return st.data[i] && st.data[i].clave; }).filter(vars);
    var lugar = {}; filas.forEach(function (k, i) { lugar[k] = i; });
    var soloMarcadas = marcadas.length >= 2;
    var lista = soloMarcadas ? filas.filter(function (k) { return marcadas.indexOf(k) >= 0; }) : filas;
    var p = cur in lugar ? lugar[cur] : null, prev = null, next = null;
    if (p === null) { prev = lista[lista.length - 1] || null; next = lista[0] || null; }   // la abierta no está en la lista
    else lista.forEach(function (k) {
      if (lugar[k] < p) prev = k;                     // la última de las anteriores
      else if (lugar[k] > p && next === null) next = k;   // la primera de las posteriores
    });
    return { id: id, st: st, filas: filas, lista: lista, soloMarcadas: soloMarcadas, prev: prev, next: next,
             pos: lista.indexOf(cur) };
  }
  function actualizar(nav) {
    var v = vecinas(nav);
    var ant = nav.querySelector("[data-dir='-1']"), sig = nav.querySelector("[data-dir='1']"), txt = nav.querySelector(".c-vnav-pos");
    if (!v) { ant.disabled = sig.disabled = true; if (txt) txt.textContent = ""; return; }
    ant.disabled = !v.prev; sig.disabled = !v.next;
    var ambito = v.soloMarcadas ? t_("las variables marcadas") : t_("las variables de la lista");
    ant.title = t_("Variable anterior entre %s", ambito); ant.setAttribute("aria-label", ant.title);
    sig.title = t_("Variable siguiente entre %s", ambito); sig.setAttribute("aria-label", sig.title);
    if (txt) txt.textContent = t_(v.soloMarcadas ? "%s de %s marcadas" : "%s de %s", v.pos >= 0 ? v.pos + 1 : "–", v.lista.length);
    // la tabla avisa de sus cambios (orden, búsqueda, casillas); se engancha una vez por tabla dibujada
    var el = document.getElementById(v.id);
    if (el && hooked[v.id] !== el) {
      hooked[v.id] = el;
      Reactable.onStateChange(v.id, programar);
    }
  }
  var pendiente = false;
  function programar() {
    if (pendiente) return;
    pendiente = true;
    requestAnimationFrame(function () { pendiente = false; document.querySelectorAll(".c-vnav").forEach(actualizar); });
  }
  function irA(nav, v, clave) {
    var i = v.filas.indexOf(clave), tam = v.st.pageSize || 0;
    if (tam > 0 && v.st.pages > 1) {
      var pag = Math.floor(i / tam);
      if (pag !== v.st.page) Reactable.getInstance(v.id).gotoPage(pag);   // la fila está en otra página
    }
    if (window.Shiny) Shiny.setInputValue(nav.getAttribute("data-pick"), clave, { priority: "event" });
    setTimeout(function () {                           // que la fila se vea, sin mover la página si ya se ve
      var el = document.getElementById(v.id);
      if (!el) return;
      el.querySelectorAll("[data-var]").forEach(function (s) {
        var r = s.getAttribute("data-var") === clave ? s.closest(".rt-tr") : null;
        if (r && r.scrollIntoView) r.scrollIntoView({ block: "nearest" });
      });
    }, 200);
  }
  document.addEventListener("click", function (e) {
    var b = e.target.closest && e.target.closest(".c-vnav [data-dir]");
    if (!b || b.disabled) return;
    var nav = b.closest(".c-vnav"), v = vecinas(nav);
    var clave = v && (b.getAttribute("data-dir") === "-1" ? v.prev : v.next);
    if (clave) irA(nav, v, clave);
  });
  $(document).on("shiny:idle", programar);             // el editor se dibuja de nuevo al cambiar de variable
  $(document).on("shiny:value", function (e) {          // y también en cuanto se actualiza el editor
    if (e.name && /-editor$/.test(e.name)) setTimeout(programar, 60);
  });
})();

// Fila de la variable abierta en el editor ----------------------------------------------
// Se marca aparte de las elegidas con la casilla. La celda del nombre lleva data-var; la
// marca se vuelve a poner cuando reactable redibuja las filas (página, orden, búsqueda).
(function () {
  var current = {}, watched = {};
  function mark(id) {
    var el = document.getElementById(id);
    if (!el) return;
    var n = current[id] || "";
    el.querySelectorAll(".rt-tr.c-row-current").forEach(function (r) {
      r.classList.remove("c-row-current"); r.removeAttribute("aria-current");
    });
    if (!n) return;
    el.querySelectorAll("[data-var]").forEach(function (s) {
      if (s.getAttribute("data-var") !== n) return;
      var r = s.closest(".rt-tr");
      if (r) { r.classList.add("c-row-current"); r.setAttribute("aria-current", "true"); }
    });
  }
  function watch(id) {
    var el = document.getElementById(id);
    if (!el || watched[id] === el) return;
    watched[id] = el;
    var pending = false;
    new MutationObserver(function () {
      if (pending) return;
      pending = true;
      requestAnimationFrame(function () { pending = false; mark(id); });
    }).observe(el, { childList: true, subtree: true });
  }
  if (window.Shiny) Shiny.addCustomMessageHandler("caring-current-row", function (m) {
    current[m.id] = m.name;
    watch(m.id);
    mark(m.id);
  });
})();

// Cajas de varias variables (selectize múltiple): un aspa arriba a la derecha para quitarlas todas. Solo se ve cuando
// la caja tiene alguna (selectize marca entonces el cuadro con «has-items»; ver caring.css).
window.caringAspa = function (sel) {
  var aspa = $('<button type="button" class="c-vaciar" title="' + t_("Quitar todas") + '" aria-label="' + t_("Quitar todas las variables") + '">&times;</button>');
  aspa.on("mousedown", function (e) { e.preventDefault(); e.stopPropagation(); });     // sin abrir el desplegable
  aspa.on("click", function (e) { e.preventDefault(); e.stopPropagation(); sel.clear(); sel.close(); });
  sel.$wrapper.append(aspa);
};

// Conexión perdida ----------------------------------------------------------------------
// En lugar de la pantalla gris sin explicación, un aviso con un botón para volver a conectar; también se intenta
// solo al volver a la pestaña. La página se recarga únicamente si el servidor responde, para no cambiar el aviso
// por un error del navegador; el sitio donde se estaba lo repone el servidor (R/volver.R). Las páginas públicas
// de solo lectura se dejan como están.
(function () {
  var cortada = false, intentando = false, saliendo = false;
  window.addEventListener("pagehide", function () { saliendo = true; });
  window.addEventListener("pageshow", function () { saliendo = false; });
  function reconectar() {
    var a = document.getElementById("c-offline");
    if (intentando || !a) return;
    var boton = a.querySelector("button"), estado = a.querySelector(".c-offline-estado");
    intentando = true; boton.disabled = true; estado.textContent = t_("Conectando…");
    fetch(location.href, { cache: "no-store" })
      .then(function (r) { if (!r.ok) throw new Error(r.status); location.reload(); })
      .catch(function () {
        intentando = false; boton.disabled = false;
        estado.textContent = t_("El servidor no responde. Comprueba la red (o que la aplicación siga en marcha) y vuelve a intentarlo.");
      });
  }
  $(document).on("shiny:disconnected", function () {
    if (cortada || saliendo || document.querySelector(".c-public")) return;
    cortada = true;
    var a = document.createElement("div");
    a.id = "c-offline"; a.className = "c-offline";
    a.setAttribute("role", "alertdialog"); a.setAttribute("aria-modal", "true");
    a.setAttribute("aria-labelledby", "c-offline-titulo"); a.setAttribute("aria-describedby", "c-offline-texto");
    a.innerHTML = '<div class="c-offline-caja"><h2 id="c-offline-titulo">' + t_("Se ha perdido la conexión") + '</h2>' +
      '<p id="c-offline-texto">' + t_("Tus cambios están guardados. Al reconectar volverás al mismo proyecto y paso; las variables elegidas en pantalla tendrás que elegirlas de nuevo.") + '</p>' +
      '<p class="c-offline-estado" role="status"></p>' +
      '<button type="button" class="btn btn-primary">' + t_("Reconectar") + '</button></div>';
    document.body.appendChild(a);
    var boton = a.querySelector("button");
    boton.addEventListener("click", reconectar);
    boton.focus();
  });
  document.addEventListener("visibilitychange", function () { if (cortada && !document.hidden) reconectar(); });
})();
