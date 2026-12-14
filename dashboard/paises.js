/* ------------------------------------------------------------------
   Selector de país de la página "Casos".
   Lee window.DATOS_PAISES (lo escribe el .Rmd) y dibuja dos gráficos:
   desde quién importa y a quién exporta cada país (promedio 2021-2023).
   ------------------------------------------------------------------ */
(function () {
  var AZUL = "#1F4E79", ORO = "#9A6200", LINEA = "#CFC8BA", MUT = "#454C57";

  function pct(x, d) {
    if (d === undefined) d = 1;
    return (100 * x).toFixed(d).replace(".", ",") + " %";
  }

  function base(titulo) {
    return {
      font: { family: '"Segoe UI", Arial, sans-serif', size: 13, color: MUT },
      margin: { l: 132, r: 54, t: 10, b: 42 },
      paper_bgcolor: "rgba(0,0,0,0)",
      plot_bgcolor: "rgba(0,0,0,0)",
      dragmode: false,
      hovermode: "closest",
      hoverlabel: { font: { family: '"Segoe UI", Arial, sans-serif', size: 13 } },
      showlegend: false,
      bargap: 0.28,
      xaxis: {
        title: { text: titulo, font: { size: 12.5 } },
        tickformat: ".0%", gridcolor: "#E6E0D3", zerolinecolor: LINEA,
        fixedrange: true, rangemode: "tozero"
      },
      yaxis: {
        automargin: true, fixedrange: true, ticksuffix: "  ",
        tickfont: { size: 12.5 }, gridcolor: "rgba(0,0,0,0)"
      }
    };
  }

  var CFG = { displayModeBar: false, responsive: true, doubleClick: false, scrollZoom: false };

  function traza(socios, color, verbo) {
    var n = [], w = [], etq = [], hov = [];
    for (var i = socios.length - 1; i >= 0; i--) {       // invertido: el mayor arriba
      n.push(socios[i].n);
      w.push(socios[i].w);
      etq.push(pct(socios[i].w));
      hov.push("<b>" + socios[i].n + "</b><br>" + pct(socios[i].w, 1) + " de lo que " + verbo);
    }
    return [{
      type: "bar", orientation: "h", x: w, y: n,
      text: etq, textposition: "outside", cliponaxis: false,
      textfont: { family: '"Cascadia Code", Consolas, monospace', size: 12, color: MUT },
      hovertext: hov, hoverinfo: "text",
      marker: { color: color, line: { color: "#FFFFFF", width: 0.8 } }
    }];
  }

  function ancho(e) {
    return e.clientWidth || (e.parentElement ? e.parentElement.clientWidth : 0) || 0;
  }

  function ajustar(id) {
    var e = document.getElementById(id);
    if (!e || !e._fullLayout || !window.Plotly) return;
    var w = ancho(e), h = e.clientHeight || 384;
    if (w > 60 && (Math.abs(e._fullLayout.width - w) > 2 || Math.abs(e._fullLayout.height - h) > 2)) {
      Plotly.relayout(e, { width: w, height: h });
    }
  }

  function dibujar(iso) {
    var D = window.DATOS_PAISES || {};
    var d = D[iso];
    if (!d || !window.Plotly) return;

    var ei = document.getElementById("g_importa");
    var ee = document.getElementById("g_exporta");
    if (ei) {
      var li = base("Participación en lo que importa");
      li.xaxis.range = [0, Math.max.apply(null, d.imp.map(function (s) { return s.w; })) * 1.24];
      if (ancho(ei) > 60) { li.width = ancho(ei); li.height = ei.clientHeight || 384; }
      Plotly.react(ei, traza(d.imp, AZUL, "importa"), li, CFG);
    }
    if (ee) {
      var le = base("Participación en lo que exporta");
      le.xaxis.range = [0, Math.max.apply(null, d.exp.map(function (s) { return s.w; })) * 1.24];
      if (ancho(ee) > 60) { le.width = ancho(ee); le.height = ee.clientHeight || 384; }
      Plotly.react(ee, traza(d.exp, ORO, "exporta"), le, CFG);
    }
    ajustar("g_importa"); ajustar("g_exporta");

    var p = function (id, txt) { var e = document.getElementById(id); if (e) e.innerHTML = txt; };
    p("hhiImp", "<b>" + d.hhi_imp.toFixed(3).replace(".", ",") + "</b>Concentración de proveedores (HHI)");
    p("hhiExp", "<b>" + d.hhi_exp.toFixed(3).replace(".", ",") + "</b>Concentración de compradores (HHI)");
    p("provPrin", "<b>" + pct(d.imp[0].w, 0) + "</b>Le compra a " + d.imp[0].n + ", su proveedor principal");
    p("compPrin", "<b>" + pct(d.exp[0].w, 0) + "</b>Le vende a " + d.exp[0].n + ", su comprador principal");
    var g = document.getElementById("grupoPais");
    if (g) {
      g.textContent = d.grupo;
      g.style.borderColor = d.color;
      g.style.color = d.color;
    }
    var t = document.getElementById("tituloPais");
    if (t) t.textContent = d.nombre;
  }

  function arrancar() {
    var sel = document.getElementById("selPais");
    if (!sel || !window.Plotly || !window.DATOS_PAISES) return false;
    if (!sel.dataset.listo) {
      sel.addEventListener("change", function () { dibujar(sel.value); });
      sel.dataset.listo = "1";
    }
    dibujar(sel.value);
    return true;
  }

  function esperar() {
    if (arrancar()) {
      var vigilar = function () { ajustar("g_importa"); ajustar("g_exporta"); };
      window.addEventListener("resize", vigilar);
      if (window.ResizeObserver) {
        var ro = new ResizeObserver(vigilar);
        ["g_importa", "g_exporta"].forEach(function (id) {
          var e = document.getElementById(id);
          if (e && e.parentElement) { ro.observe(e); ro.observe(e.parentElement); }
        });
      }
      // la página "Casos" puede estar oculta al cargar: reintentar un rato
      var n = 0, t = setInterval(function () { vigilar(); if (++n > 40) clearInterval(t); }, 300);
      document.addEventListener("click", function () { setTimeout(vigilar, 220); });
      return;
    }
    setTimeout(esperar, 180);
  }

  if (document.readyState === "complete" || document.readyState === "interactive") {
    setTimeout(esperar, 60);
  } else {
    document.addEventListener("DOMContentLoaded", function () { setTimeout(esperar, 60); });
  }
})();

/* Los filtros por columna de DT dicen "All" en inglés: se traducen aquí. */
(function () {
  function castellanizar() {
    document.querySelectorAll('.dataTables_wrapper input[placeholder="All"]').forEach(function (e) {
      e.setAttribute("placeholder", "Todos");
    });
    document.querySelectorAll('.dataTables_wrapper .selectize-input > input').forEach(function (e) {
      if (!e.getAttribute("placeholder") || e.getAttribute("placeholder") === "All") {
        e.setAttribute("placeholder", "Todos");
      }
    });
  }
  var n = 0, t = setInterval(function () { castellanizar(); if (++n > 60) clearInterval(t); }, 500);
  document.addEventListener("click", function () { setTimeout(castellanizar, 250); });
})();
