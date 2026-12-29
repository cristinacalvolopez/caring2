// caring2 · editor de informes y diapositivas
// Lienzo libre (arrastrar y redimensionar) o por bloques (cuadrícula de 12 columnas).
// El documento vive aquí y se envía a R (guardado) con cada cambio.
(function () {
  "use strict";

  var SWATCHES = ["#000000", "#FFFFFF", "#236CDB", "#1257C2", "#CBDEFB", "#6B6B6B", "#F5F5F5", "#B3261E", "#1E6B34", "#FF7F0E"];
  var TEMPLATES_SLIDES = [["portada", t_("Portada")], ["contenido", t_("Título y contenido")], ["dos_columnas", t_("Dos columnas")], ["seccion", t_("Sección")], ["blanca", t_("En blanco")]];
  var TEMPLATES_REPORT = [["portada", t_("Portada")], ["apartado", t_("Apartado")], ["blanca", t_("En blanco")]];

  var E = null; // estado del editor activo

  function uid() { return Math.random().toString(16).slice(2, 12); }
  function clone(o) { return JSON.parse(JSON.stringify(o)); }
  function h(tag, attrs, children) {
    var n = document.createElement(tag);
    if (attrs) Object.keys(attrs).forEach(function (k) {
      if (k === "style") n.style.cssText = attrs[k];
      else if (k.slice(0, 2) === "on") n.addEventListener(k.slice(2), attrs[k]);
      else if (k === "html") n.innerHTML = attrs[k];
      else if (k === "text") n.textContent = attrs[k];
      else n.setAttribute(k, attrs[k]);
    });
    (children || []).forEach(function (c) { if (c) n.appendChild(typeof c === "string" ? document.createTextNode(c) : c); });
    return n;
  }

  function size() { return E.doc.type === "report" ? { w: 595, h: 842 } : { w: 960, h: 540 }; }
  function page() { return E.doc.pages[E.page]; }
  function selected() {
    if (!E.sel) return null;
    var els = page().elements;
    for (var i = 0; i < els.length; i++) if (els[i].id === E.sel) return els[i];
    return null;
  }

  // Guardado e historial --------------------------------------------------------------
  function commit(skipHistory) {
    if (!skipHistory) {
      E.undo.push(E.last);
      if (E.undo.length > 60) E.undo.shift();
      E.redo = [];
    }
    E.last = JSON.stringify(E.doc);
    clearTimeout(E.saveTimer);
    setStatus(t_("Guardando…"));
    E.saveTimer = setTimeout(function () {
      Shiny.setInputValue(E.inputId, E.last, { priority: "event" });
      setStatus(t_("Guardado"));
    }, 500);
  }
  function undo() {
    if (!E.undo.length) return;
    E.redo.push(JSON.stringify(E.doc));
    E.doc = JSON.parse(E.undo.pop());
    E.page = Math.min(E.page, E.doc.pages.length - 1);
    E.sel = null;
    commit(true); render();
  }
  function redo() {
    if (!E.redo.length) return;
    E.undo.push(JSON.stringify(E.doc));
    E.doc = JSON.parse(E.redo.pop());
    E.sel = null;
    commit(true); render();
  }
  function setStatus(t) { var s = E.root.querySelector(".ed-status"); if (s) s.textContent = t; }

  // Modo por bloques --------------------------------------------------------------------
  function grid() {
    var s = size(), margin = E.doc.type === "report" ? 50 : 40, gutter = 16;
    var col = (s.w - 2 * margin - 11 * gutter) / 12;
    return { margin: margin, gutter: gutter, col: col, row: 10 };
  }
  function contentTop(p) {
    var top = grid().margin, s = size();
    p.elements.forEach(function (e) {
      if (e.kind !== "shape") return;
      var decor = (e.role === "band" || e.role === "rule") && e.y < s.h * 0.3;
      var legacy = e.y <= 0 && e.w >= s.w - 1 && e.h < s.h * 0.5;
      if (decor || legacy) top = Math.max(top, e.y + e.h + 20);
    });
    return top;
  }
  // Las formas y lo que está encima de una forma (p. ej. el título sobre la franja) no se recolocan.
  function insideShape(e) {
    return page().elements.some(function (s) {
      return s.kind === "shape" && s !== e && e.x >= s.x - 1 && e.y >= s.y - 1 &&
        e.x + e.w <= s.x + s.w + 1 && e.y + e.h <= s.y + s.h + 1;
    });
  }
  function isLayoutEl(e) { return e.kind !== "shape" && !e.pinned && !insideShape(e); }
  function snapEl(e) {
    var g = grid();
    var span = Math.max(1, Math.min(12, Math.round((e.w + g.gutter) / (g.col + g.gutter))));
    var c0 = Math.max(0, Math.min(12 - span, Math.round((e.x - g.margin) / (g.col + g.gutter))));
    e.x = Math.round(g.margin + c0 * (g.col + g.gutter));
    e.w = Math.round(span * g.col + (span - 1) * g.gutter);
    e.h = Math.max(g.row * 3, Math.round(e.h / g.row) * g.row);
    e.y = Math.round(e.y / g.row) * g.row;
  }
  function overlap(a, b) { return a.x < b.x + b.w - 1 && b.x < a.x + a.w - 1 && a.y < b.y + b.h - 1 && b.y < a.y + a.h - 1; }
  // Coloca los bloques sin solaparse y los sube todo lo posible (gravedad hacia arriba).
  function pack(p, moved) {
    var top = contentTop(p), g = grid();
    var els = p.elements.filter(isLayoutEl);
    els.forEach(snapEl);
    els.sort(function (a, b) {
      if (moved && a.id === moved) return a.y - b.y || -1;
      if (moved && b.id === moved) return a.y - b.y || 1;
      return a.y - b.y || a.x - b.x;
    });
    var place = function () {
      var placed = [];
      els.forEach(function (e) {
        e.y = top;
        var guard = 0;
        while (placed.some(function (o) { return overlap(e, o); }) && guard++ < 500) e.y += g.row;
        placed.push(e);
      });
      return placed.reduce(function (m, e) { return Math.max(m, e.y + e.h); }, top);
    };
    // Si no cabe en la página, se reducen las alturas para que todo quede dentro.
    var limit = size().h - g.margin, bottom = place(), tries = 0;
    while (bottom > limit && tries++ < 8) {
      var f = Math.max(0.3, (limit - top) / (bottom - top));
      els.forEach(function (e) { e.h = Math.max(g.row * 3, Math.floor(e.h * f / g.row) * g.row); });
      bottom = place();
    }
  }
  function packAll() {
    var cur = E.page;
    E.doc.pages.forEach(function (p, i) { E.page = i; pack(p); });
    E.page = cur;
  }
  function freeSlot(w, h) {
    var p = page();
    if (E.doc.mode === "blocks") {
      var bottom = contentTop(p);
      p.elements.filter(isLayoutEl).forEach(function (e) { bottom = Math.max(bottom, e.y + e.h + grid().gutter); });
      var room = size().h - grid().margin - bottom;
      return { x: grid().margin, y: bottom, w: size().w - 2 * grid().margin, h: Math.max(grid().row * 4, Math.min(h, room)) };
    }
    // Busca un hueco libre debajo del contenido; si no cabe, reduce el tamaño y prueba otra vez.
    var s = size(), m = 30, top = contentTop(p);
    var busy = p.elements.filter(isLayoutEl);
    for (var scale = 1; scale >= 0.4; scale -= 0.15) {
      var ww = Math.round(w * scale), hh = Math.round(h * scale);
      for (var y = top; y + hh <= s.h - m; y += 10) {
        for (var x = m; x + ww <= s.w - m; x += 10) {
          var c = { x: x, y: y, w: ww, h: hh };
          if (!busy.some(function (o) { return overlap(c, o); })) return c;
        }
      }
    }
    var off = (p.elements.length % 6) * 14;
    return { x: Math.round((s.w - w) / 2) + off, y: Math.round((s.h - h) / 2) + off, w: w, h: h };
  }

  // Añadir elementos -----------------------------------------------------------------------
  function addElement(e) {
    page().elements.push(e);
    if (E.doc.mode === "blocks") pack(page(), e.id);
    E.sel = e.id;
    commit(); render();
  }
  function addText(kind) {
    var title = kind === "title", t = E.theme;
    var slot = freeSlot(title ? 700 : 420, title ? 60 : 120);
    addElement({ id: uid(), kind: "text", role: title ? "heading" : "body", x: slot.x, y: slot.y, w: slot.w, h: slot.h,
      text: title ? t_("Título") : t_("Escribe aquí tu texto"),
      style: { size: title ? (E.doc.type === "report" ? 20 : 32) : (E.doc.type === "report" ? 12 : 18), bold: title,
               color: title ? t.heading : t.text, align: "left" } });
  }
  // Formas: [clave, nombre]; las poligonales usan clip-path (los mismos vértices que en R)
  var SHAPES = [["rect", t_("Rectángulo")], ["elipse", t_("Círculo o elipse")], ["triangulo", t_("Triángulo")], ["rombo", t_("Rombo")],
                ["hexagono", t_("Hexágono")], ["estrella", t_("Estrella")], ["flecha", t_("Flecha")]];
  var SHAPE_POINTS = {
    triangulo: [0.5, 0, 1, 1, 0, 1], rombo: [0.5, 0, 1, 0.5, 0.5, 1, 0, 0.5],
    hexagono: [0.25, 0, 0.75, 0, 1, 0.5, 0.75, 1, 0.25, 1, 0, 0.5],
    estrella: [0.5, 0, 0.61, 0.35, 0.98, 0.35, 0.68, 0.57, 0.79, 0.91, 0.5, 0.7, 0.21, 0.91, 0.32, 0.57, 0.02, 0.35, 0.39, 0.35],
    flecha: [0, 0.3, 0.65, 0.3, 0.65, 0, 1, 0.5, 0.65, 1, 0.65, 0.7, 0, 0.7]
  };
  function shapeCss(shape, radius) {
    shape = shape || "rect";
    if (shape === "elipse") return "border-radius:50%";
    var p = SHAPE_POINTS[shape];
    if (!p) return "border-radius:" + (radius || 0) + "px";
    var pts = [];
    for (var i = 0; i < p.length; i += 2) pts.push((p[i] * 100) + "% " + (p[i + 1] * 100) + "%");
    return "clip-path:polygon(" + pts.join(",") + ")";
  }
  function addShape(shape) {
    var cuadrada = shape && shape !== "rect" && shape !== "flecha";
    var slot = freeSlot(cuadrada ? 160 : 240, cuadrada ? 160 : 140);
    var st = { bg: E.theme.accent || "#236CDB", radius: Math.min(E.theme.radius || 0, 20) };
    if (shape && shape !== "rect") st.shape = shape;
    addElement({ id: uid(), kind: "shape", x: slot.x, y: slot.y, w: slot.w, h: slot.h, style: st });
  }
  function addResult(id, juntas) {
    var r = E.assets.results[id];
    if (!r) return;
    // la tabla conjunta y los cruces se reparten entre páginas; «todas juntas» la añade en una sola caja (un cruce,
    // a todo lo ancho y con su título)
    if (r.bloques && (!juntas || r.columnas)) { repartir(id, { vars: claves(r.bloques), cols: visibles(r) }, null, juntas); return; }
    var s = size(), w = r.kind === "tabla" ? s.w * 0.55 : s.w * 0.62, h = r.kind === "tabla" ? s.h * 0.4 : s.h * 0.58;
    var slot = freeSlot(Math.round(w), Math.round(h));
    var st = E.theme.resultBg ? { bg: E.theme.resultBg, radius: E.theme.radius || 0 } : undefined;
    var el = { id: uid(), kind: "result", role: "result", ref: id, x: slot.x, y: slot.y, w: slot.w, h: slot.h, style: st };
    if (r.columnas) elegir(el, r.columnas, "cols", visibles(r));
    addElement(el);
  }
  function addImage(src) {
    var slot = freeSlot(320, 220);
    addElement({ id: uid(), kind: "image", src: src, x: slot.x, y: slot.y, w: slot.w, h: slot.h });
  }

  // Tablas con variables que elegir: la tabla conjunta (r.bloques) y los cruces (además, r.columnas). Cada elemento
  // enseña unas variables de fila (e.vars) y de columna (e.cols), por nombre; sin el campo, todas ---------------
  function claves(lista) { return (lista || []).map(function (x) { return x.v; }); }
  function elegidas(e, lista, campo) {
    var todas = claves(lista);
    return e[campo] ? todas.filter(function (v) { return e[campo].indexOf(v) >= 0; }) : todas;
  }
  function elegir(e, lista, campo, vars) { if (vars.length === lista.length) delete e[campo]; else e[campo] = vars; }
  function nombreDe(lista, v) { return lista.filter(function (x) { return x.v === v; })[0].t; }
  // Las columnas que un cruce enseña al añadirlo: las que se veían en Tablas
  function visibles(r) {
    var todas = claves(r.columnas), v = todas.filter(function (c) { return r.visibles && r.visibles.indexOf(c) >= 0; });
    return v.length ? v : todas;
  }
  // Las casillas de una tabla con la columna (desde 0) en que empiezan y acaban, contando las combinadas
  function casillas(tabla) {
    var out = [];
    [tabla.tHead, tabla.tBodies[0]].forEach(function (parte) {
      if (!parte) return;
      var ocupado = [];
      Array.prototype.forEach.call(parte.rows, function (tr, i) {
        var c = 0;
        Array.prototype.forEach.call(tr.cells, function (td) {
          while (ocupado[i] && ocupado[i][c]) c += 1;
          var cs = td.colSpan, rs = td.rowSpan;
          for (var f = i; f < i + rs; f++) { ocupado[f] = ocupado[f] || []; for (var k = c; k < c + cs; k++) ocupado[f][k] = true; }
          out.push({ td: td, de: c, a: c + cs - 1 });
          c += cs;
        });
      });
    });
    return out;
  }
  // Deja en la tabla solo las columnas de las variables elegidas (las de etiquetas y totales, siempre)
  function filtrarColumnas(node, columnas, cols) {
    var fuera = {}, quedan = 0;
    columnas.forEach(function (c) {
      if (cols.indexOf(c.v) >= 0) quedan += 1; else c.i.forEach(function (j) { fuera[j] = true; });
    });
    var tabla = node.querySelector("table");
    if (quedan && quedan < columnas.length && tabla) casillas(tabla).forEach(function (x) {
      var n = 0;
      for (var j = x.de; j <= x.a; j++) if (!fuera[j]) n += 1;
      if (!n) x.td.parentNode.removeChild(x.td); else if (x.a > x.de) x.td.colSpan = n;
    });
    return quedan;
  }
  // Deja en la tabla solo las filas de las variables elegidas (cada una empieza en su fila «grp»; las anteriores a la
  // primera, como la de casos, se quedan).
  function filtrarFilas(node, bloques, vars) {
    var k = -1, quedan = 0;
    Array.prototype.forEach.call(node.querySelectorAll("tbody tr"), function (tr) {
      if (tr.classList.contains("grp")) k += 1;
      if (k < 0) return;
      if (bloques[k] && vars.indexOf(bloques[k].v) >= 0) quedan += 1;
      else tr.parentNode.removeChild(tr);
    });
    return quedan;
  }
  // Con una sola variable en la tabla, deja la parte que dice `trozo` ([cuál, de cuántas]); como en R/paginar.R
  function filtrarTrozo(node, trozo) {
    var cab = node.querySelector("tbody tr.grp");
    if (!cab || node.querySelectorAll("tbody tr.grp").length !== 1) return true;
    var cuerpo = [];
    for (var tr = cab.nextElementSibling; tr; tr = tr.nextElementSibling) cuerpo.push(tr);
    var n = Math.ceil(cuerpo.length / trozo[1]), de = (trozo[0] - 1) * n, a = trozo[0] * n;
    cuerpo.forEach(function (tr, i) { if (i < de || i >= a) tr.parentNode.removeChild(tr); });
    if (trozo[0] > 1) cab.cells[0].textContent += " (cont.)";
    return de < cuerpo.length;
  }
  function filtrarTabla(node, r, e) {
    if (r.columnas && e.cols && !filtrarColumnas(node, r.columnas, e.cols)) return false;
    if (r.bloques && e.vars && !filtrarFilas(node, r.bloques, e.vars)) return false;
    return !(r.bloques && e.trozo && !filtrarTrozo(node, e.trozo));
  }
  // Una tabla algo más ancha que su caja reduce la letra, como al exportar. `min`: la menor letra admitida (px).
  function encajarLetra(caja, min) {
    var t = caja.querySelector("table");
    if (!t) return false;
    caja.classList.remove("ed-fit"); caja.style.fontSize = "";
    for (var letra = 11; t.offsetWidth > caja.clientWidth + 1 && letra >= min; letra--) {
      caja.classList.add("ed-fit"); caja.style.fontSize = letra + "px";
    }
    return t.offsetWidth <= caja.clientWidth + 1;
  }
  // Lo que ocupa la tabla con unas variables de columna, dibujándola fuera de la vista con el ancho que tendrá: el alto
  // de la cabecera (y la fila de casos) y el de cada variable de filas, y el ancho que necesita. Ninguna fila se cuenta
  // más baja que al exportar (R/paginar.R), para que lo repartido aquí quepa allí.
  function medirTabla(r, w, cols) {
    var caja = h("div", { "class": "ed-table", style: "position:absolute;left:-9999px;top:0;width:" + w + "px;height:auto", html: r.html });
    if (r.columnas && cols) filtrarColumnas(caja, r.columnas, cols);
    document.body.appendChild(caja);
    var cabe = encajarLetra(caja, 10);                     // al repartir no se baja de 10 px: que se lea
    var alto = function (n) { return n ? Math.max(23.4, n.offsetHeight) : 0; };
    var tabla = caja.querySelector("table"), m = { cabecera: r.leyenda ? 20 : 0, bloques: {}, filas: {}, cab: {}, cabe: cabe }, k = -1;
    Array.prototype.forEach.call(tabla.tHead ? tabla.tHead.rows : [], function (tr) { m.cabecera += alto(tr); });
    Array.prototype.forEach.call(tabla.tBodies[0].rows, function (tr) {
      if (tr.classList.contains("grp")) k += 1;
      if (k < 0) m.cabecera += alto(tr);
      else if (r.bloques[k]) {
        var v = r.bloques[k].v;
        m.bloques[v] = (m.bloques[v] || 0) + alto(tr);
        if (tr.classList.contains("grp")) m.cab[v] = alto(tr); else m.filas[v] = (m.filas[v] || 0) + 1;
      }
    });
    document.body.removeChild(caja);
    return m;
  }
  // Las variables de columna, en grupos que caben a lo ancho (una sola va en su grupo aunque no quepa)
  function gruposColumnas(r, cols, w) {
    if (!r.columnas) return [null];
    var grupos = [], g = [];
    cols.forEach(function (c) {
      if (g.length && !medirTabla(r, w, g.concat(c)).cabe) { grupos.push(g); g = []; }
      g.push(c);
    });
    grupos.push(g);
    return grupos;
  }
  // Textos de las plantillas: una página que solo tiene esos (y su decorado) está libre.
  function textosDePlantilla() {
    var t = {};
    Object.keys(E.templates).forEach(function (k) {
      if (k === "portada" || k === "seccion") return;
      E.templates[k].elements.forEach(function (e) { if (e.kind === "text") t[e.text] = true; });
    });
    return t;
  }
  function paginaLibre(p) {
    if (p.kind === "portada" || p.kind === "seccion") return false;
    var huecos = textosDePlantilla();
    return p.elements.every(function (e) {
      if (e.kind === "shape") return !!e.role;
      return e.kind === "text" && (!e.text || huecos[e.text] === true);
    });
  }
  function ponerTitulo(el, texto) {
    el.text = shortTitle(texto, 180); delete el.runs;
    if (texto.length > 52) { el.style.size = texto.length > 130 ? 18 : 22; el.h = Math.max(el.h, 62); }
  }
  // Una página nueva de la plantilla: sin sus textos de ejemplo y, en diapositivas, con el título dado.
  function paginaNueva(plantilla, titulo) {
    var p = clone(E.templates[plantilla] || { elements: [] });
    p.id = uid();
    p.elements = p.elements.filter(function (e) { return e.kind !== "text" || (titulo !== null && (e.role === "title" || e.role === "heading")); });
    p.elements.forEach(function (e) { e.id = uid(); if (e.kind === "text") ponerTitulo(e, titulo); });
    return p;
  }
  // El título de una diapositiva: las variables de filas que enseña
  function tituloDe(r, vars) {
    var n = vars.map(function (v) { return nombreDe(r.bloques, v); });
    var t = n.length > 1 ? n.slice(0, -1).join(", ") + t_(" y ") + n[n.length - 1] : n[0];
    return t.length <= 90 ? t : t_(r.columnas ? "Cruce de %s variables" : "Resumen de %s variables", vars.length);
  }
  // Reparte una tabla conjunta o un cruce. En diapositivas, una variable de filas en cada una (un cruce que cabe entero
  // va en una sola); en un informe, en cada página las que quepan. Las variables de columna que no caben a lo ancho van
  // en diapositivas o cajas aparte. `sel` son las elegidas y `base`, el elemento que se reparte (null al añadirlo).
  function repartir(id, sel, base, juntas) {
    var r = E.assets.results[id], s = size(), informe = E.doc.type === "report";
    var estilo = base ? base.style : (E.theme.resultBg ? { bg: E.theme.resultBg, radius: E.theme.radius || 0 } : undefined);
    var marco = estilo && estilo.bg ? 16 : 0;
    var x = base ? base.x : (informe ? 50 : 48), w = base ? base.w : s.w - 2 * (informe ? 50 : 48);
    var limite = s.h - (E.doc.mode === "blocks" ? grid().margin : 34);
    var grupos = juntas ? [sel.cols] : gruposColumnas(r, sel.cols, w - marco);
    var medidas = grupos.map(function (g) { return medirTabla(r, w - marco, g); });
    var alto = function (vars, k) {
      var m = medidas[k];
      return Math.ceil(vars.reduce(function (a, v) { return a + (m.bloques[v] || 0); }, m.cabecera + 2) + marco);
    };
    var indice = E.page, primero = null, actual = page();
    // En cuántas partes hay que dar una variable para que quepa en `disponible` puntos (1 si cabe entera)
    var partes = function (v, k, disponible) {
      var m = medidas[k], filas = m.filas[v] || 0;
      if (alto([v], k) <= disponible || filas < 2) return 1;
      var fila = (m.bloques[v] - m.cab[v]) / filas, sitio = Math.floor((disponible - m.cabecera - 2 - m.cab[v] - marco) / fila);
      return Math.min(filas, Math.ceil(filas / Math.max(1, sitio)));
    };
    var altoTrozo = function (v, k, n) {
      var m = medidas[k], filas = m.filas[v], fila = (m.bloques[v] - m.cab[v]) / filas;
      return Math.ceil(m.cabecera + 2 + m.cab[v] + Math.ceil(filas / n) * fila + marco);
    };
    var poner = function (p, vars, k, y, el, trozo) {
      if (!el) {
        el = { id: uid(), kind: "result", role: "result", ref: id, x: x, y: y, w: w, h: 0, style: estilo ? clone(estilo) : undefined };
        p.elements.push(el);
      }
      el.y = y;
      var mide = trozo ? altoTrozo(vars[0], k, trozo[1]) : alto(vars, k);
      el.h = informe ? mide : Math.max(40, Math.min(s.h - y - 30, mide));   // con la caja muy abajo, que se siga viendo
      elegir(el, r.bloques, "vars", vars);
      if (trozo) el.trozo = trozo; else delete el.trozo;
      if (r.columnas) elegir(el, r.columnas, "cols", grupos[k]);
      if (E.doc.mode === "blocks") { E.page = indice; pack(p, el.id); }
      if (!primero) primero = { page: indice, sel: el.id };
      return el;
    };
    var nueva = function (titulo) {
      var p = paginaNueva(informe ? "apartado" : "contenido", titulo);
      indice += 1; E.doc.pages.splice(indice, 0, p);
      return p;
    };

    if (!informe) {
      var trozos = [];
      if (juntas || (r.columnas && !base && grupos.length === 1 && alto(sel.vars, 0) <= limite - 120)) trozos.push({ vars: sel.vars, k: 0 });
      else sel.vars.forEach(function (v) {
        grupos.forEach(function (g, k) {
          var n = partes(v, k, limite - 120);
          for (var i = 1; i <= n; i++) trozos.push({ vars: [v], k: k, trozo: n > 1 ? [i, n] : null });
        });
      });
      trozos.forEach(function (t, i) {
        var titulo = tituloDe(r, t.vars) + (t.trozo && t.trozo[0] > 1 ? t_(" (cont.)") : "");
        if (i === 0 && base) {                             // el primero se queda en su diapositiva
          var huecos = textosDePlantilla(), y = base.y;
          if (paginaLibre({ kind: actual.kind, elements: actual.elements.filter(function (o) { return o !== base; }) })) {
            var marcoNuevo = paginaNueva("contenido", titulo);   // con solo la tabla, se le pone título como a las demás
            actual.elements = marcoNuevo.elements.concat([base]); actual.kind = marcoNuevo.kind; y = 120;
          } else actual.elements.forEach(function (e) {
            if (e.kind === "text" && (e.role === "title" || e.role === "heading") && huecos[e.text]) ponerTitulo(e, titulo);
          });
          poner(actual, t.vars, t.k, y, base, t.trozo);
        } else if (i === 0 && paginaLibre(actual)) {       // en la diapositiva libre, con su título
          var hecha = paginaNueva("contenido", titulo);
          actual.elements = hecha.elements; actual.kind = hecha.kind;
          poner(actual, t.vars, t.k, 120, null, t.trozo);
        } else poner(nueva(titulo), t.vars, t.k, 120, null, t.trozo);
      });
    } else {
      var cola = grupos.map(function (g, k) { return { k: k, vars: sel.vars.slice() }; });
      var p = null, y = 0, vacia = true, caja = base;      // `vacia`: en esta página aún no se ha puesto nada
      // con algo debajo de la caja que se reparte, lo demás va a páginas nuevas
      var debajo = base && actual.elements.some(function (o) { return o !== base && o.kind !== "shape" && o.y >= base.y; });
      if (base) { p = actual; y = base.y; }
      else if (actual.kind !== "portada") {                // primero, lo que quede libre en la página
        y = actual.elements.filter(function (e) { return e.kind !== "shape"; })
          .reduce(function (a, e) { return Math.max(a, e.y + e.h + 12); }, contentTop(actual));
        p = actual; vacia = y <= contentTop(actual);
      }
      while (cola.length) {
        var t = cola[0], trozo = [];
        if (!p) { p = nueva(null); y = contentTop(p); vacia = true; }
        while (t.vars.length && y + alto(trozo.concat(t.vars[0]), t.k) <= limite) trozo.push(t.vars.shift());
        var el;
        if (!trozo.length) {
          if (!vacia && !caja) { p = null; continue; }
          var v = t.vars.shift(), n = partes(v, t.k, limite - y);   // ni sola cabe en una página: en varias partes
          for (var i = 1; i <= n; i++) {
            if (i > 1) { p = nueva(null); y = contentTop(p); }
            el = poner(p, [v], t.k, y, caja, n > 1 ? [i, n] : null);
            caja = null;
          }
        } else el = poner(p, trozo, t.k, y, caja);
        y = el.y + el.h + 12; vacia = false;
        if (!t.vars.length) cola.shift(); else p = null;
        if (caja && debajo) p = null;
        caja = null;
      }
    }
    E.page = primero.page; E.sel = primero.sel;
    commit(); render();
  }

  // Páginas ---------------------------------------------------------------------------------
  function addPage(tpl) {
    var t = E.templates[tpl] || { elements: [] };
    var p = clone(t);
    p.id = uid();
    p.elements.forEach(function (e) { e.id = uid(); });
    E.doc.pages.splice(E.page + 1, 0, p);
    E.page += 1; E.sel = null;
    if (E.doc.mode === "blocks") pack(p);
    commit(); render();
  }
  function deletePage(i) {
    if (E.doc.pages.length <= 1) return;
    E.doc.pages.splice(i, 1);
    E.page = Math.min(E.page, E.doc.pages.length - 1); E.sel = null;
    commit(); render();
  }
  function movePage(i, d) {
    var j = i + d;
    if (j < 0 || j >= E.doc.pages.length) return;
    var p = E.doc.pages.splice(i, 1)[0];
    E.doc.pages.splice(j, 0, p);
    E.page = j; commit(); render();
  }
  function duplicatePage(i) {
    var p = clone(E.doc.pages[i]);
    p.id = uid(); p.elements.forEach(function (e) { e.id = uid(); });
    E.doc.pages.splice(i + 1, 0, p);
    E.page = i + 1; commit(); render();
  }

  function irA(i) {
    if (i < 0 || i >= E.doc.pages.length) return;
    E.page = i; E.sel = null; render();
  }
  function alturaBarra() { var b = document.querySelector(".c-topbar-fixed"); return b ? b.offsetHeight : 64; }
  // La miniatura de la página actual, a la vista en su columna (sin mover la página)
  function seguirMiniatura(col) {
    var t = col.querySelector(".ed-thumb.on");
    if (!t || !col.clientHeight) return;
    var c = col.getBoundingClientRect(), r = t.getBoundingClientRect();
    if (col.scrollWidth > col.clientWidth + 1) {                   // pantalla estrecha: la tira es horizontal
      if (r.left < c.left || r.right > c.right) col.scrollLeft += r.left - c.left - 8;
      return;
    }
    var arriba = Math.max(c.top, alturaBarra()), abajo = Math.min(c.bottom, window.innerHeight);
    if (abajo - arriba < r.height) { arriba = c.top; abajo = c.bottom; }     // la columna apenas asoma
    if (r.top < arriba || r.bottom > abajo) col.scrollTop += r.top - arriba - Math.max(0, (abajo - arriba - r.height) / 3);
  }

  // Dibujo ------------------------------------------------------------------------------------
  function elementNode(e, interactive) {
    var n = h("div", { "class": "ed-el ed-" + e.kind + (interactive && e.id === E.sel ? " sel" : ""),
      style: "left:" + e.x + "px;top:" + e.y + "px;width:" + e.w + "px;height:" + e.h + "px;" });
    n.dataset.id = e.id;
    if (interactive) {
      // Manejo con teclado: Tab para ir de un elemento a otro, flechas para moverlo (Mayús: 10 px),
      // Intro para escribir en un texto, Supr para borrarlo y Esc para soltarlo.
      n.tabIndex = 0;
      n.setAttribute("role", "group");
      n.setAttribute("aria-roledescription", "elemento");
      n.setAttribute("aria-label", elementLabel(e));
      n.addEventListener("focus", function () { if (!E.editing && E.sel !== e.id) { E.sel = e.id; render(); } });
    }
    if (e.kind === "text") {
      var s = e.style || {};
      var t = h("div", { "class": "ed-text", text: e.runs ? "" : (e.text || ""),
        style: "font-size:" + (s.size || 18) + "px;font-weight:" + (s.bold ? 700 : 400) + ";font-style:" + (s.italic ? "italic" : "normal") +
          ";color:" + (s.color || "#000") + ";text-align:" + (s.align || "left") + ";" + (s.bg ? "background:" + s.bg + ";" : "") });
      fillRuns(t, e);
      n.appendChild(t);
    } else if (e.kind === "shape") {
      n.style.background = (e.style && e.style.bg) || "#236CDB";
      n.style.cssText += ";" + shapeCss(e.style && e.style.shape, e.style && e.style.radius);
    } else if (e.kind === "image") {
      var src = E.assets.images[e.src];
      n.appendChild(src ? h("img", { src: src, alt: "", draggable: "false" }) : h("div", { "class": "ed-missing", text: t_("Imagen no disponible") }));
    } else if (e.kind === "result") {
      if (e.style && e.style.bg) {
        n.style.background = e.style.bg; n.style.borderRadius = (e.style.radius || 0) + "px"; n.style.padding = "8px";
      }
      var r = E.assets.results[e.ref];
      if (!r) n.appendChild(h("div", { "class": "ed-missing", text: t_("Resultado borrado") }));
      else if (r.kind === "tabla" && r.html) {
        var tp = E.palettes && E.palettes[(e.style && e.style.palette) || "netcoin"];
        var caja = h("div", { "class": "ed-table", html: r.html,
          style: tp ? "--th:" + tp.head + ";--thc:" + tp.head_text : "" });
        if (!filtrarTabla(caja, r, e))
          caja = h("div", { "class": "ed-missing", text: t_("Las variables elegidas ya no están en este resultado") });
        n.appendChild(caja);
      }
      else if (interactive && r.fig && window.Plotly) {
        // Gráfico interactivo (en las descargas se usa la imagen)
        var pd = h("div", { "class": "ed-plotly", role: "img", "aria-label": r.title });
        n.appendChild(pd);
        var pal = e.style && e.style.palette;
        E.plots.push({ node: pd, fig: (pal && r.figs && r.figs[pal]) || r.fig, w: e.w - (e.style && e.style.bg ? 16 : 0), h: e.h - (e.style && e.style.bg ? 16 : 0) - (r.nota ? 16 : 0) });
      }
      else if (r.png) {
        var pv = e.style && e.style.palette;
        n.appendChild(h("img", { src: (pv && r.pngs && r.pngs[pv]) || r.png, alt: r.title, draggable: "false" }));
      }
      else n.appendChild(h("div", { "class": "ed-missing", text: t_("%s (sin imagen: no se pudo crear al añadirlo)", r.title) }));
      if (interactive && r && r.interactive) n.appendChild(h("span", { "class": "ed-badge", text: t_("Red interactiva") }));
      if (r && r.nota) {   // hecho con una submuestra: se dice debajo
        n.classList.add("ed-con-nota");
        n.insertBefore(h("div", { "class": "ed-nota", text: r.nota }), n.children[1] || null);
      }
    }
    if (interactive && e.id === E.sel) n.appendChild(h("span", { "class": "ed-handle", "aria-hidden": "true" }));
    return n;
  }

  function elementLabel(e) {
    if (e.kind === "text") return t_("Texto: %s", shortTitle(e.text || t_("(vacío)"), 80));
    if (e.kind === "shape") return t_("Forma");
    if (e.kind === "image") return t_("Imagen");
    var r = E.assets.results[e.ref];
    return t_(r && r.kind === "tabla" ? "Tabla: %s" : r && r.kind === "red" ? "Red: %s" : "Gráfico: %s", r ? r.title : t_("resultado borrado"));
  }

  // Subrayador: el texto se guarda como trozos { t: texto, m: color de fondo o null } en e.runs
  // (y también como texto plano en e.text, para todo lo demás).
  var MARKS = [["#FFF176", "Amarillo", "Subrayar en amarillo"], ["#A5D6A7", "Verde", "Subrayar en verde"], ["#90CAF9", "Azul", "Subrayar en azul"],
               ["#F48FB1", "Rosa", "Subrayar en rosa"], ["#FFCC80", "Naranja", "Subrayar en naranja"]];
  function fillRuns(t, e) {
    if (!e.runs || !e.runs.length) return;
    e.runs.forEach(function (r) {
      var sp = document.createElement("span");
      sp.textContent = r.t;
      if (r.m) { sp.style.backgroundColor = r.m; sp.className = "ed-mark"; }
      t.appendChild(sp);
    });
  }
  function toHex(c) {
    var m = /rgba?\((\d+),\s*(\d+),\s*(\d+)(?:,\s*([\d.]+))?\)/.exec(c || "");
    if (!m) return /^#[0-9a-f]{6}$/i.test(c || "") ? c.toUpperCase() : null;
    if (m[4] !== undefined && +m[4] === 0) return null;
    return "#" + [m[1], m[2], m[3]].map(function (x) { return ("0" + (+x).toString(16)).slice(-2); }).join("").toUpperCase();
  }
  function readRuns(t) {
    var out = [];
    function push(txt, m) {
      if (!txt) return;
      var last = out[out.length - 1];
      if (last && last.m === m) last.t += txt; else out.push({ t: txt, m: m });
    }
    function walk(node, mark) {
      node.childNodes.forEach(function (c) {
        if (c.nodeType === 3) { push(c.nodeValue, mark); return; }
        if (c.nodeType !== 1) return;
        if (c.tagName === "BR") { push("\n", mark); return; }
        var m = mark, bg = c.style && c.style.backgroundColor;
        if (bg) m = toHex(bg);
        var block = /^(DIV|P)$/.test(c.tagName);
        if (block && out.length && !/\n$/.test(out[out.length - 1].t)) push("\n", mark);
        walk(c, m);
      });
    }
    walk(t, null);
    if (out.length) out[out.length - 1].t = out[out.length - 1].t.replace(/\n$/, "");
    return out;
  }
  function markBar(t) {
    var bar = h("div", { "class": "ed-markbar", role: "toolbar", "aria-label": t_("Subrayador") }, [h("span", { text: t_("Subrayar:") })]);
    MARKS.forEach(function (mk) {
      bar.appendChild(h("button", { type: "button", "class": "ed-mk", title: t_(mk[1]), "aria-label": t_(mk[2]), style: "background:" + mk[0],
        onmousedown: function (ev) { ev.preventDefault(); }, onclick: function () { highlight(mk[0]); } }));
    });
    bar.appendChild(h("button", { type: "button", "class": "ed-mk none", title: t_("Quitar subrayado"), "aria-label": t_("Quitar subrayado"), text: "✕",
      onmousedown: function (ev) { ev.preventDefault(); }, onclick: function () { highlight("transparent"); } }));
    bar.appendChild(h("span", { "class": "ed-mk-hint", text: t_("Selecciona palabras y elige un color") }));
    return bar;
  }
  function highlight(color) {
    try { document.execCommand("styleWithCSS", false, true); document.execCommand("hiliteColor", false, color); } catch (err) {}
  }

  function isLightColor(c) {
    var m = /^#?([0-9a-f]{2})([0-9a-f]{2})([0-9a-f]{2})/i.exec(c || "#FFFFFF");
    if (!m) return true;
    return (0.299 * parseInt(m[1], 16) + 0.587 * parseInt(m[2], 16) + 0.114 * parseInt(m[3], 16)) / 255 > 0.6;
  }
  function pageNode(p, interactive) {
    var s = size();
    var n = h("div", { "class": "ed-page", style: "width:" + s.w + "px;height:" + s.h + "px;background:" + (p.bg || "#FFFFFF") });
    if (interactive && E.doc.mode === "blocks") n.appendChild(gridOverlay());
    p.elements.forEach(function (e) { n.appendChild(elementNode(e, interactive)); });
    // Número de página (opción del documento; no en la portada ni en la primera página)
    var idx = E.doc.pages.indexOf(p);
    if (E.doc.page_numbers && idx > 0) {
      n.appendChild(h("div", { "class": "ed-pnum " + (E.doc.type === "report" ? "center" : "right"),
        style: "color:" + (isLightColor(p.bg) ? "#555555" : "#FFFFFF"), text: String(idx + 1) }));
    }
    // «Elaborado con caring2» en la primera página o diapositiva: no es un elemento, no se puede borrar
    if (p === E.doc.pages[0]) {
      var claro = isLightColor(p.bg);
      n.appendChild(h("div", { "class": "ed-brand", style: "color:" + (claro ? "#555555" : "#FFFFFF"), title: t_("Marca de caring2 (fija)") }, [
        h("span", { text: t_("Elaborado con") }),
        h("img", { src: "caring/img/" + (claro ? "caring-logo-azul.png" : "caring-logo-blanco.png"), alt: "caring2", draggable: "false" })]));
    }
    return n;
  }

  function gridOverlay() {
    var g = grid(), s = size();
    var o = h("div", { "class": "ed-grid", style: "left:" + g.margin + "px;right:" + g.margin + "px;column-gap:" + g.gutter + "px" });
    for (var i = 0; i < 12; i++) o.appendChild(h("span"));
    return o;
  }

  function render() {
    if (!E) return;
    var s = size();
    // Si el foco estaba en un elemento de la página (manejo con teclado), se recupera tras redibujar
    var ae = document.activeElement, aeEl = ae && ae.closest ? ae.closest(".ed-active .ed-el") : null, refocus = E.refocus || (aeEl ? aeEl.dataset.id : null);
    E.refocus = null;
    var thumbFocus = ae && ae.classList && ae.classList.contains("ed-thumb");
    // Miniaturas
    var pages = E.root.querySelector(".ed-pages-list"), col = E.root.querySelector(".ed-pages-col");
    var colArriba = col.scrollTop, colIzq = col.scrollLeft;          // al redibujar, la columna no salta al principio
    pages.innerHTML = "";
    E.doc.pages.forEach(function (p, i) {
      var sc = 150 / s.w;
      var goPage = function () { irA(i); };
      var wrap = h("div", { "class": "ed-thumb" + (i === E.page ? " on" : ""), style: "height:" + Math.round(s.h * sc + 4) + "px",
        tabindex: "0", role: "button", "aria-current": i === E.page ? "true" : "false",
        "aria-label": t_(E.doc.type === "report" ? "Ir a la página %s" : "Ir a la diapositiva %s", i + 1),
        onclick: goPage,
        onkeydown: function (ev) { if ((ev.key === "Enter" || ev.key === " ") && ev.target === wrap) { ev.preventDefault(); goPage(); } } });
      var pn = pageNode(p, false);
      pn.style.transform = "scale(" + sc + ")";
      wrap.appendChild(h("span", { "class": "ed-num", text: String(i + 1) }));
      wrap.appendChild(pn);
      var tools = h("div", { "class": "ed-thumb-tools" }, [
        h("button", { type: "button", title: t_("Subir"), "aria-label": t_("Subir página"), text: "↑", onclick: function (ev) { ev.stopPropagation(); movePage(i, -1); } }),
        h("button", { type: "button", title: t_("Bajar"), "aria-label": t_("Bajar página"), text: "↓", onclick: function (ev) { ev.stopPropagation(); movePage(i, 1); } }),
        h("button", { type: "button", title: t_("Duplicar"), "aria-label": t_("Duplicar página"), text: "⧉", onclick: function (ev) { ev.stopPropagation(); duplicatePage(i); } }),
        h("button", { type: "button", title: t_("Borrar"), "aria-label": t_("Borrar página"), text: "✕", onclick: function (ev) { ev.stopPropagation(); deletePage(i); } })
      ]);
      wrap.appendChild(tools);
      pages.appendChild(wrap);
      Array.prototype.forEach.call(pn.querySelectorAll(".ed-table"), function (c) { encajarLetra(c, 8); });
    });
    // Página activa
    var stage = E.root.querySelector(".ed-stage");
    stage.innerHTML = "";
    var avail = Math.max(200, stage.clientWidth - 48 - (window.innerWidth > 700 ? 88 : 0));   // las flechas, a los lados
    // con tres columnas la página se ve entera en la ventana (una A4, si no, no cabría de alto)
    var tope = window.innerWidth > 1100 ? Math.max(0.5, (window.innerHeight - alturaBarra() - 70) / s.h) : 1.2;
    E.scale = Math.min(1.2, avail / s.w, tope);
    var holder = h("div", { "class": "ed-holder", style: "width:" + Math.round(s.w * E.scale) + "px;height:" + Math.round(s.h * E.scale) + "px" });
    E.plots = [];
    var pn = pageNode(page(), true);
    pn.style.transform = "scale(" + E.scale + ")";
    pn.classList.add("ed-active");
    holder.appendChild(pn);
    var informe = E.doc.type === "report";
    var flecha = function (d, signo, cual) {
      var b = h("button", { type: "button", "class": "ed-flecha", text: signo, title: cual, "aria-label": cual,
        onclick: function () { E.flecha = d; irA(E.page + d); } });
      b.dataset.d = d;
      b.disabled = E.page + d < 0 || E.page + d >= E.doc.pages.length;
      return b;
    };
    stage.appendChild(h("div", { "class": "ed-fila" }, [flecha(-1, "‹", t_(informe ? "Página anterior" : "Diapositiva anterior")), holder,
                                                    flecha(1, "›", t_(informe ? "Página siguiente" : "Diapositiva siguiente"))]));
    marcarCortadas(pn);
    stage.appendChild(h("div", { "class": "ed-pageinfo", text: t_(E.doc.type === "report" ? "Página %s de %s" : "Diapositiva %s de %s", E.page + 1, E.doc.pages.length) }));
    bindPage(pn);
    drawPlots();
    if (refocus) { var rf = pn.querySelector('[data-id="' + refocus + '"]'); if (rf) rf.focus({ preventScroll: true }); }
    else if (thumbFocus) { var tf = pages.querySelector(".ed-thumb.on"); if (tf) tf.focus({ preventScroll: true }); }
    // Modo
    E.root.querySelectorAll(".ed-mode button").forEach(function (b) { b.classList.toggle("on", b.dataset.mode === E.doc.mode); });
    var pb = E.root.querySelector(".ed-pnum-btn");
    if (pb) { pb.classList.toggle("on", !!E.doc.page_numbers); pb.setAttribute("aria-pressed", E.doc.page_numbers ? "true" : "false"); }
    renderSide();
    col.scrollTop = colArriba; col.scrollLeft = colIzq;
    // solo al cambiar de página (o de número de páginas): si se está mirando otra parte de la columna, se respeta
    var vista = E.page + "/" + E.doc.pages.length;
    if (E.vista !== vista) { E.vista = vista; seguirMiniatura(col); }
    if (E.flecha) {                                                  // con el teclado, seguir pulsando la misma flecha
      var f = stage.querySelector('.ed-flecha[data-d="' + E.flecha + '"]:not(:disabled)') || stage.querySelector(".ed-flecha:not(:disabled)");
      if (f) f.focus({ preventScroll: true });
      E.flecha = null;
    }
  }

  // Casillas para elegir las variables de fila o de columna que enseña un elemento.
  function selectorVars(side, e, lista, campo, titulo, scroll) {
    var vars = elegidas(e, lista, campo);
    side.appendChild(h("div", { "class": "ed-label", text: t_("%s (%s de %s)", t_(titulo), vars.length, lista.length) }));
    var caja = h("div", { "class": "ed-vars", role: "group", "aria-label": t_(titulo) });
    caja.dataset.el = e.id; caja.dataset.campo = campo;
    var foco = null;
    lista.forEach(function (b) {
      var c = h("input", { type: "checkbox" });
      c.checked = vars.indexOf(b.v) >= 0;
      c.disabled = c.checked && vars.length === 1;             // al menos una
      c.addEventListener("change", function () {
        elegir(e, lista, campo, claves(lista).filter(function (v) { return v === b.v ? c.checked : vars.indexOf(v) >= 0; }));
        if (campo === "vars") delete e.trozo;
        E.varsFoco = campo + "|" + b.v; commit(); render();
      });
      if (E.varsFoco === campo + "|" + b.v) foco = c;
      caja.appendChild(h("label", { title: b.t }, [c, h("span", { text: shortTitle(b.t, 70) })]));
    });
    side.appendChild(caja);
    caja.scrollTop = scroll[campo] || 0;
    if (foco) { E.varsFoco = null; if (!foco.disabled) foco.focus({ preventScroll: true }); }
    if (vars.length < lista.length) side.appendChild(h("div", { "class": "ed-actions mb-2" }, [
      h("button", { type: "button", "class": "btn btn-light-c btn-sm", text: t_("Todas"), "aria-label": t_("Todas: %s", t_(titulo).toLowerCase()),
        onclick: function () { delete e[campo]; if (campo === "vars") delete e.trozo; commit(); render(); } })]));
  }
  // Las variables de una tabla conjunta o de un cruce y el botón para repartirlas entre páginas.
  function selectorTabla(side, e, r, scroll, cortada) {
    var cruce = !!r.columnas, informe = E.doc.type === "report";
    if (r.bloques.length > 1) selectorVars(side, e, r.bloques, "vars", cruce ? t_("Variables en filas") : t_("Variables que muestra"), scroll);
    if (cruce && r.columnas.length > 1) selectorVars(side, e, r.columnas, "cols", t_("Variables en columnas"), scroll);
    var sel = { vars: elegidas(e, r.bloques, "vars"), cols: elegidas(e, r.columnas, "cols") };
    if (e.trozo && sel.vars.length === 1) {
      side.appendChild(h("p", { "class": "ed-hint",
        text: t_("Parte %s de %s de «%s».", e.trozo[0], e.trozo[1], shortTitle(nombreDe(r.bloques, sel.vars[0]), 60)) }));
      side.appendChild(h("div", { "class": "ed-actions mb-2" }, [h("button", { type: "button", "class": "btn btn-light-c btn-sm",
        text: t_("Ver la variable entera"), onclick: function () { delete e.trozo; commit(); render(); } })]));
    } else if (sel.vars.length > 1 || (cortada && sel.cols.length > 1)) side.appendChild(h("div", { "class": "ed-actions mb-2" }, [
      h("button", { type: "button", "class": "btn btn-light-c btn-sm",
        text: informe ? t_("Repartir en páginas") : (cruce ? t_("Repartir en diapositivas") : t_("Una diapositiva por variable")),
        title: informe ? t_("Las que no quepan pasan a páginas nuevas")
          : (cruce ? t_("Una variable de filas en cada diapositiva y, a lo ancho, las de columnas que quepan. La primera se queda aquí")
            : t_("La primera se queda aquí; las demás, en diapositivas nuevas")),
        onclick: function () { repartir(e.ref, sel, e); } })]));
  }
  // Las tablas de la página que no se ven enteras en su caja se señalan: al presentar o exportar se reparten.
  function marcarCortadas(pn) {
    Array.prototype.forEach.call(pn.querySelectorAll(".ed-el"), function (n) {
      var caja = n.querySelector(".ed-table"), t = caja && caja.querySelector("table");
      if (!t) return;
      if (encajarLetra(caja, 8) && t.offsetHeight <= caja.clientHeight + 2) return;
      n.classList.add("cortada");
      n.appendChild(h("span", { "class": "ed-corte", text: t_("No se ve entera") }));
    });
  }

  function renderSide() {
    var side = E.root.querySelector(".ed-props");
    var scroll = {};
    Array.prototype.forEach.call(side.querySelectorAll(".ed-vars"), function (l) { if (l.dataset.el === E.sel) scroll[l.dataset.campo] = l.scrollTop; });
    side.innerHTML = "";
    var e = selected();
    if (!e) {
      side.appendChild(h("p", { "class": "ed-hint", text: t_("Selecciona un elemento para cambiar su aspecto. Doble clic en un texto para escribir.") }));
      side.appendChild(h("p", { "class": "ed-hint ed-mode-help", text: E.doc.mode === "blocks"
        ? t_("Modo «Por bloques»: los elementos se colocan solos en una cuadrícula, uno debajo de otro y alineados. Al arrastrar uno, los demás se recolocan; al cambiar su ancho, se ajusta a las columnas. Cómodo para informes ordenados sin preocuparse de alinear.")
        : t_("Modo «Lienzo libre»: colocas y cambias de tamaño cada elemento donde quieras, como en PowerPoint o Canva. Las guías te ayudan a centrarlo (mantén Alt para moverlo sin guías).") }));
      var p = page();
      side.appendChild(h("div", { "class": "ed-label", text: t_("Fondo de la página") }));
      side.appendChild(swatches(p.bg || "#FFFFFF", function (c) { p.bg = c; commit(); render(); }));
      return;
    }
    if (e.kind === "text") {
      var s = e.style = e.style || {};
      side.appendChild(h("div", { "class": "ed-label", text: t_("Texto") }));
      var sizeIn = h("input", { type: "number", min: "6", max: "160", value: s.size || 18, "aria-label": t_("Tamaño de letra"), "class": "form-control form-control-sm", style: "width:80px" });
      sizeIn.addEventListener("change", function () { s.size = Math.max(6, Math.min(160, +sizeIn.value || 18)); commit(); render(); });
      side.appendChild(h("div", { "class": "ed-row" }, [h("span", { text: t_("Tamaño") }), sizeIn,
        toggle(t_("N"), t_("Negrita"), s.bold, function () { s.bold = !s.bold; }),
        toggle(t_("K"), t_("Cursiva"), s.italic, function () { s.italic = !s.italic; })]));
      var al = h("div", { "class": "ed-row" });
      [["left", "Izq."], ["center", "Centro"], ["right", "Der."], ["justify", "Just."]].forEach(function (a) {
        al.appendChild(toggle(t_(a[1]), t_("Alinear %s", t_(a[1])), (s.align || "left") === a[0], function () { s.align = a[0]; }));
      });
      side.appendChild(al);
      side.appendChild(h("div", { "class": "ed-label", text: t_("Color del texto") }));
      side.appendChild(swatches(s.color || "#000000", function (c) { s.color = c; commit(); render(); }));
      side.appendChild(h("div", { "class": "ed-label", text: t_("Fondo") }));
      side.appendChild(swatches(s.bg || null, function (c) { s.bg = c; commit(); render(); }, true));
    } else if (e.kind === "shape") {
      e.style = e.style || {};
      side.appendChild(h("div", { "class": "ed-label", text: t_("Forma") }));
      var fs = h("div", { "class": "ed-shapes" });
      SHAPES.forEach(function (sh) {
        fs.appendChild(h("button", { type: "button", "class": "ed-shape-btn" + ((e.style.shape || "rect") === sh[0] ? " on" : ""), title: sh[1], "aria-label": sh[1],
          onclick: function () { e.style.shape = sh[0] === "rect" ? undefined : sh[0]; commit(); render(); } },
          [h("span", { "class": "ed-shape-ico", style: shapeCss(sh[0], 0) })]));
      });
      side.appendChild(fs);
      side.appendChild(h("div", { "class": "ed-label", text: t_("Color") }));
      side.appendChild(swatches(e.style.bg || "#236CDB", function (c) { e.style.bg = c || "#236CDB"; commit(); render(); }));
      if ((e.style.shape || "rect") === "rect") {
      var rad = h("input", { type: "range", min: "0", max: "60", value: e.style.radius || 0, "aria-label": t_("Redondeo") });
      rad.addEventListener("change", function () { e.style.radius = +rad.value; commit(); render(); });
      side.appendChild(h("div", { "class": "ed-row" }, [h("span", { text: t_("Redondeo") }), rad]));
      }
    } else if (e.kind === "result") {
      var r = E.assets.results[e.ref];
      side.appendChild(h("div", { "class": "ed-label", title: r ? r.title : "", text: r ? shortTitle(r.title, 80) : t_("Resultado") }));
      var nodo = E.root.querySelector('.ed-active [data-id="' + e.id + '"]'), cortada = !!nodo && nodo.classList.contains("cortada");
      if (cortada) side.appendChild(h("p", { "class": "ed-hint ed-aviso",
        text: t_("Aquí no se ve entera. Al presentar o exportar se reduce la letra o sigue en páginas «(cont.)».") }));
      if (r && r.bloques) selectorTabla(side, e, r, scroll, cortada);
      if (r && (r.kind === "grafico" || r.kind === "tabla") && E.palettes) {
        // Colores del gráfico o de la tabla
        e.style = e.style || {};
        var cur = e.style.palette || "netcoin", esTabla = r.kind === "tabla";
        side.appendChild(h("div", { "class": "ed-label", text: esTabla ? t_("Colores de la tabla") : t_("Colores del gráfico") }));
        var pl = h("div", { "class": "ed-palettes", role: "radiogroup", "aria-label": t_("Colores del gráfico") });
        Object.keys(E.palettes).forEach(function (k) {
          var P = E.palettes[k];
          pl.appendChild(h("button", { type: "button", "class": "ed-pal" + (cur === k ? " on" : ""), role: "radio", "aria-checked": cur === k ? "true" : "false",
            title: P.nombre, onclick: function () { e.style.palette = k === "netcoin" ? undefined : k; commit(); render(); } },
            [h("span", { "class": "ed-pal-sw" }, P.colors.slice(0, 5).map(function (c) { return h("i", { style: "background:" + c }); })),
             h("span", { text: P.nombre })]));
        });
        side.appendChild(pl);
        side.appendChild(h("button", { type: "button", "class": "btn btn-light-c btn-sm mb-2",
          text: esTabla ? t_("Usar estos colores en todas las tablas") : t_("Usar estos colores en todos los gráficos"),
          onclick: function () {
            E.doc.pages.forEach(function (pg) { pg.elements.forEach(function (x) {
              var rr = x.kind === "result" && E.assets.results[x.ref];
              if (rr && rr.kind === r.kind) { x.style = x.style || {}; x.style.palette = e.style.palette; }
            }); });
            commit(); render();
          } }));
      }
      if (r && r.interactive) side.appendChild(h("p", { "class": "ed-hint", text: t_("En HTML la red se exporta interactiva; en PowerPoint, Word y PDF, como imagen.") }));
      if (r && r.fig) side.appendChild(h("p", { "class": "ed-hint", text: t_("Aquí el gráfico es interactivo (pasa el ratón por encima). Al descargar el informe se incluye como imagen.") }));
    }
    side.appendChild(h("div", { "class": "ed-label", text: t_("Posición y tamaño") }));
    var pos = h("div", { "class": "ed-pos" });
    ["x", "y", "w", "h"].forEach(function (k) {
      var inp = h("input", { type: "number", value: Math.round(e[k]), "aria-label": k, "class": "form-control form-control-sm" });
      inp.addEventListener("change", function () {
        e[k] = Math.max(k === "w" || k === "h" ? 10 : -2000, +inp.value || 0);
        if (E.doc.mode === "blocks") pack(page(), e.id);
        commit(); render();
      });
      pos.appendChild(h("label", null, [h("span", { text: { x: "X", y: "Y", w: t_("Ancho"), h: t_("Alto") }[k] }), inp]));
    });
    side.appendChild(pos);
    side.appendChild(h("div", { "class": "ed-actions" }, [
      h("button", { type: "button", "class": "btn btn-light-c btn-sm", text: t_("Al frente"), onclick: function () { reorder(e, 1); } }),
      h("button", { type: "button", "class": "btn btn-light-c btn-sm", text: t_("Al fondo"), onclick: function () { reorder(e, -1); } }),
      h("button", { type: "button", "class": "btn btn-light-c btn-sm", text: t_("Duplicar"), onclick: function () {
        var c = clone(e); c.id = uid(); c.x += 16; c.y += 16; addElement(c); } }),
      h("button", { type: "button", "class": "btn btn-danger-c btn-sm", text: t_("Eliminar"), onclick: removeSelected })
    ]));
  }

  function toggle(label, title, on, fn) {
    return h("button", { type: "button", "class": "ed-tg" + (on ? " on" : ""), title: title, "aria-pressed": on ? "true" : "false", text: label,
      onclick: function () { fn(); commit(); render(); } });
  }
  function swatches(current, fn, allowNone) {
    var w = h("div", { "class": "ed-swatches" });
    if (allowNone) w.appendChild(h("button", { type: "button", "class": "ed-sw none" + (!current ? " on" : ""), title: t_("Sin color"), "aria-label": t_("Sin color"), onclick: function () { fn(null); } }));
    SWATCHES.forEach(function (c) {
      w.appendChild(h("button", { type: "button", "class": "ed-sw" + (current && current.toUpperCase() === c ? " on" : ""), title: c, "aria-label": t_("Color %s", c),
        style: "background:" + c, onclick: function () { fn(c); } }));
    });
    var custom = h("input", { type: "color", value: current || "#000000", title: t_("Otro color"), "aria-label": t_("Otro color") });
    custom.addEventListener("change", function () { fn(custom.value.toUpperCase()); });
    w.appendChild(custom);
    return w;
  }
  function reorder(e, dir) {
    var els = page().elements, i = els.indexOf(e);
    els.splice(i, 1);
    if (dir > 0) els.push(e); else els.unshift(e);
    commit(); render();
  }
  function removeSelected() {
    var p = page();
    p.elements = p.elements.filter(function (x) { return x.id !== E.sel; });
    E.sel = null;
    if (E.doc.mode === "blocks") pack(p);
    commit(); render();
  }

  // Gráficos interactivos de la página activa (plotly ya está cargado por Explorar)
  function drawPlots() {
    (E.plots || []).forEach(function (p) {
      var fig;
      try { fig = typeof p.fig === "string" ? JSON.parse(p.fig) : p.fig; } catch (err) { return; }
      var lay = Object.assign({}, fig.layout || {}, { width: Math.max(80, p.w), height: Math.max(60, p.h), autosize: false, dragmode: false });
      try {
        window.Plotly.newPlot(p.node, fig.data || [], lay,
          { displayModeBar: false, responsive: false, scrollZoom: false, doubleClick: false, locale: "es", showTips: false });
      } catch (err) { /* si falla, el elemento queda vacío pero el informe sigue funcionando */ }
    });
  }

  // Interacción con el ratón ----------------------------------------------------------------
  function bindPage(pn) {
    pn.addEventListener("pointerdown", function (ev) {
      if (E.editing) return;
      var node = ev.target.closest(".ed-el");
      if (!node) { if (E.sel) { E.sel = null; render(); } return; }
      var e = page().elements.filter(function (x) { return x.id === node.dataset.id; })[0];
      if (!e) return;
      ev.preventDefault();
      var resizing = ev.target.classList.contains("ed-handle");
      if (E.sel !== e.id) { E.sel = e.id; render(); node = E.root.querySelector('.ed-active [data-id="' + e.id + '"]'); }
      var start = { x: ev.clientX, y: ev.clientY, ex: e.x, ey: e.y, ew: e.w, eh: e.h }, moved = false;
      function onMove(m) {
        var dx = (m.clientX - start.x) / E.scale, dy = (m.clientY - start.y) / E.scale;
        if (!moved && Math.abs(dx) + Math.abs(dy) < 2) return;
        moved = true;
        if (resizing) {
          e.w = Math.max(20, Math.round(start.ew + dx));
          e.h = Math.max(16, Math.round(start.eh + dy));
          if (m.shiftKey && e.kind !== "text") e.h = Math.round(e.w * start.eh / start.ew);
        } else {
          e.x = Math.round(start.ex + dx);
          e.y = Math.round(start.ey + dy);
          if (E.doc.mode === "free" && !m.altKey) snapCenter(e);
        }
        node.style.left = e.x + "px"; node.style.top = e.y + "px";
        node.style.width = e.w + "px"; node.style.height = e.h + "px";
      }
      function onUp() {
        document.removeEventListener("pointermove", onMove);
        document.removeEventListener("pointerup", onUp);
        if (moved) {
          if (E.doc.mode === "blocks" && isLayoutEl(e)) pack(page(), e.id);
          commit(); render();
        }
      }
      document.addEventListener("pointermove", onMove);
      document.addEventListener("pointerup", onUp);
    });
    pn.addEventListener("dblclick", function (ev) {
      var node = ev.target.closest(".ed-el.ed-text");
      if (!node) return;
      var e = selected();
      if (!e || e.kind !== "text") return;
      var t = node.querySelector(".ed-text");
      E.editing = true;
      t.contentEditable = "true";
      t.focus();
      document.execCommand && document.execCommand("selectAll", false, null);
      var bar = markBar(t);
      E.root.querySelector(".ed-stage").appendChild(bar);
      t.addEventListener("keydown", function (k) { if (k.key === "Escape") { k.preventDefault(); E.refocus = e.id; t.blur(); } });
      t.addEventListener("blur", function () {
        t.contentEditable = "false";
        E.editing = false;
        if (bar.parentNode) bar.parentNode.removeChild(bar);
        var runs = readRuns(t);
        var txt = runs.map(function (r) { return r.t; }).join("");
        var marcado = runs.some(function (r) { return r.m; });
        var cambio = txt !== e.text || JSON.stringify(marcado ? runs : null) !== JSON.stringify(e.runs || null);
        e.text = txt;
        if (marcado) e.runs = runs; else delete e.runs;
        if (cambio) commit();
        render();
      }, { once: true });
    });
  }
  // Imán a los centros de la página (mantén Alt para moverlo sin imán).
  function snapCenter(e) {
    var s = size(), th = 6;
    if (Math.abs(e.x + e.w / 2 - s.w / 2) < th) e.x = Math.round(s.w / 2 - e.w / 2);
    if (Math.abs(e.y + e.h / 2 - s.h / 2) < th) e.y = Math.round(s.h / 2 - e.h / 2);
    if (Math.abs(e.x) < th) e.x = 0;
    if (Math.abs(e.y) < th) e.y = 0;
  }

  document.addEventListener("keydown", function (ev) {
    if (!E || !document.body.contains(E.root) || E.editing) return;
    var tag = (ev.target.tagName || "").toLowerCase();
    if (tag === "input" || tag === "textarea" || ev.target.isContentEditable) return;
    if ((ev.ctrlKey || ev.metaKey) && ev.key.toLowerCase() === "z") { ev.preventDefault(); if (ev.shiftKey) redo(); else undo(); return; }
    var e = selected();
    if (!e) return;
    var onEl = ev.target.closest && ev.target.closest(".ed-active .ed-el");
    if (ev.key === "Escape") { E.sel = null; render(); return; }
    if (ev.key === "Enter" && onEl && e.kind === "text") {
      ev.preventDefault();
      onEl.dispatchEvent(new MouseEvent("dblclick", { bubbles: true }));
      return;
    }
    if ((ev.key === "Delete" || ev.key === "Backspace") && (onEl || ev.target === document.body)) { ev.preventDefault(); removeSelected(); }
    var step = ev.shiftKey ? 10 : 1, mv = { ArrowLeft: [-step, 0], ArrowRight: [step, 0], ArrowUp: [0, -step], ArrowDown: [0, step] }[ev.key];
    if (mv && E.doc.mode === "free") { ev.preventDefault(); e.x += mv[0]; e.y += mv[1]; commit(); render(); }
  });

  // Panel de resultados -----------------------------------------------------------------------
  function renderResults() {
    var list = E.root.querySelector(".ed-results");
    list.innerHTML = "";
    var ids = Object.keys(E.assets.results || {});
    if (!ids.length) {
      list.appendChild(h("p", { "class": "ed-hint", text: t_("Aún no hay resultados. Usa «+ Añadir al informe» en Tablas o en Análisis.") }));
      return;
    }
    ids.forEach(function (id) {
      var r = E.assets.results[id];
      var kind = t_({ red: "RED", grafico: "GRÁF", tabla: "TABLA" }[r.kind] || r.kind);
      var doble = !!r.bloques && E.doc.type !== "report";      // en diapositivas, repartida o en una sola caja
      var anadir = h("button", { type: "button", "class": "btn btn-primary btn-sm", text: t_("Añadir"), "aria-label": t_("Añadir %s", r.title), onclick: function () { addResult(id); },
        title: !r.bloques ? "" : E.doc.type === "report" ? t_("En cada página, las variables que quepan")
          : r.columnas ? t_("Si no cabe entera, una diapositiva por variable de filas") : t_("Una diapositiva por variable") });
      list.appendChild(h("div", { "class": "ed-res-item" + (doble ? " doble" : "") }, [
        r.png ? h("img", { src: r.png, alt: "" }) : h("span", { "class": "ed-kind", text: kind }),
        h("div", { "class": "ed-rtext", title: r.title }, [h("strong", { text: shortTitle(r.title, 60) }), h("span", { text: kind + " · " + (r.source || "") })]),
        doble ? h("div", { "class": "ed-par", role: "group", "aria-label": t_("Cómo añadir %s", r.title) }, [anadir,
          h("button", { type: "button", "class": "btn btn-sm ed-juntas", text: t_("Todas juntas"),
            title: t_("Añadir la tabla entera en una sola caja"), "aria-label": t_("Añadir %s con todas las variables juntas", r.title),
            onclick: function () { addResult(id, true); } })]) : anadir,
        h("button", { type: "button", "class": "btn-link-c ed-del", text: "✕", title: t_("Borrar resultado"), "aria-label": t_("Borrar %s", r.title),
          onclick: function () { Shiny.setInputValue(E.deleteResultId, { id: id, t: Date.now() }, { priority: "event" }); } })
      ]));
    });
  }

  // Títulos largos: se cortan (el título completo sale al pasar el ratón)
  function shortTitle(t, max) {
    t = String(t || "");
    return t.length > max ? t.slice(0, max - 1).replace(/\s+\S*$/, "") + "…" : t;
  }

  // Montaje -------------------------------------------------------------------------------
  function mount(m) {
    var root = document.getElementById(m.el);
    if (!root) { if (E && E.root) E.root.innerHTML = ""; E = null; return; }
    E = { root: root, doc: m.doc, assets: m.assets || { results: {}, images: {} }, templates: m.templates || {},
          theme: m.theme || { text: "#000000", heading: "#1257C2", accent: "#236CDB", resultBg: null, radius: 0 },
          palettes: m.palettes || null,
          inputId: m.inputId, deleteResultId: m.deleteResultId, imageInput: m.imageInput,
          page: 0, sel: null, undo: [], redo: [], last: JSON.stringify(m.doc), scale: 1 };
    var tpls = E.doc.type === "report" ? TEMPLATES_REPORT : TEMPLATES_SLIDES;
    root.innerHTML = "";
    var addMenu = h("ul", { "class": "dropdown-menu" }, tpls.map(function (t) {
      return h("li", null, [h("a", { "class": "dropdown-item", href: "#", text: t[1], onclick: function (ev) { ev.preventDefault(); addPage(t[0]); } })]);
    }));
    var toolbar = h("div", { "class": "ed-toolbar" }, [
      h("div", { "class": "ed-mode", role: "radiogroup", "aria-label": t_("Modo de edición") }, [
        h("button", { type: "button", "data-mode": "free", title: t_("Colocas cada elemento donde quieras, como en PowerPoint o Canva"), text: t_("Lienzo libre"),
          onclick: function () { E.doc.mode = "free"; commit(); render(); } }),
        h("button", { type: "button", "data-mode": "blocks", title: t_("Los elementos se colocan y alinean solos en una cuadrícula, uno debajo de otro"), text: t_("Por bloques"),
          onclick: function () { E.doc.mode = "blocks"; packAll(); commit(); render(); } })
      ]),
      h("span", { "class": "ed-sep" }),
      h("button", { type: "button", "class": "btn btn-light-c btn-sm", text: "T  " + t_("Texto"), onclick: function () { addText("text"); } }),
      h("button", { type: "button", "class": "btn btn-light-c btn-sm", text: t_("Título"), onclick: function () { addText("title"); } }),
      h("div", { "class": "dropdown d-inline-block" }, [
        h("button", { type: "button", "class": "btn btn-light-c btn-sm dropdown-toggle", "data-bs-toggle": "dropdown", text: t_("Forma") }),
        h("ul", { "class": "dropdown-menu ed-shape-menu" }, SHAPES.map(function (sh) {
          return h("li", null, [h("a", { "class": "dropdown-item", href: "#", onclick: function (ev) { ev.preventDefault(); addShape(sh[0]); } },
            [h("span", { "class": "ed-shape-ico", style: shapeCss(sh[0], 0) }), h("span", { text: sh[1] })])]);
        }))]),
      h("button", { type: "button", "class": "btn btn-light-c btn-sm", text: t_("Imagen"), onclick: function () {
        var f = document.getElementById(E.imageInput); if (f) f.click(); } }),
      h("button", { type: "button", "class": "btn btn-light-c btn-sm ed-pnum-btn", text: t_("Nº de página"), title: t_("Numerar las páginas automáticamente (no en la portada)"),
        "aria-pressed": "false", onclick: function () { E.doc.page_numbers = !E.doc.page_numbers; commit(); render(); } }),
      h("span", { "class": "ed-sep" }),
      h("button", { type: "button", "class": "btn btn-light-c btn-sm", text: "↶", title: t_("Deshacer (Ctrl+Z)"), "aria-label": t_("Deshacer"), onclick: undo }),
      h("button", { type: "button", "class": "btn btn-light-c btn-sm", text: "↷", title: t_("Rehacer (Ctrl+Mayús+Z)"), "aria-label": t_("Rehacer"), onclick: redo }),
      h("span", { "class": "ed-status small-2", text: t_("Guardado") })
    ]);
    var body = h("div", { "class": "ed-body" }, [
      h("aside", { "class": "ed-pages", "aria-label": t_("Páginas") }, [
        h("div", { "class": "ed-pages-col" }, [
          h("div", { "class": "ed-pages-list" }),
          h("div", { "class": "dropdown" }, [
            h("button", { type: "button", "class": "btn btn-outline-primary btn-sm w-100", "data-bs-toggle": "dropdown",
              text: E.doc.type === "report" ? t_("+ Página") : t_("+ Diapositiva") }),
            addMenu])
        ])
      ]),
      h("div", { "class": "ed-stage", role: "region", "aria-label": t_("Página que estás editando") }),
      h("aside", { "class": "ed-side" }, [
        h("section", { "class": "c-card c-card-pad mb-3" }, [h("h2", { text: t_("Propiedades") }), h("div", { "class": "ed-props" })]),
        h("section", { "class": "c-card c-card-pad" }, [h("h2", { text: t_("Resultados del proyecto") }), h("div", { "class": "ed-results" })])
      ])
    ]);
    root.appendChild(toolbar);
    root.appendChild(body);
    renderResults();
    render();
  }

  if (window.Shiny) {
    Shiny.addCustomMessageHandler("caring-editor-load", function (m) { mount(m); });
    Shiny.addCustomMessageHandler("caring-editor-assets", function (m) {
      if (!E) return;
      E.assets = m.assets; renderResults(); render();
    });
    Shiny.addCustomMessageHandler("caring-editor-add-image", function (m) {
      if (!E) return;
      E.assets.images[m.src] = m.uri; addImage(m.src);
    });
    Shiny.addCustomMessageHandler("caring-editor-flush", function (m) {
      if (!E) return;
      clearTimeout(E.saveTimer);
      Shiny.setInputValue(E.inputId, JSON.stringify(E.doc), { priority: "event" });
    });
  }
  // Al mostrar el paso Informes, recalcula la escala (antes estaba oculto).
  document.addEventListener("shown.bs.tab", function () { if (E && document.body.contains(E.root)) setTimeout(render, 30); });
  var rt;
  window.addEventListener("resize", function () { clearTimeout(rt); rt = setTimeout(function () { if (E && document.body.contains(E.root)) render(); }, 150); });
})();
