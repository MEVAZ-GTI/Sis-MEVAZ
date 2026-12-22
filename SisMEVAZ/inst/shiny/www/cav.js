(() => {
  let serial = 0;
  function edit(field, value) {
    Shiny.setInputValue("cav_edit", {field, value, serial: ++serial}, {priority: "event"});
  }
  document.addEventListener("input", e => {
    if (e.target.dataset.cavField) edit(e.target.dataset.cavField, e.target.value);
  });
  Shiny.addCustomMessageHandler("cavValues", msg => {
    if (msg.serial != null && msg.serial !== serial) return;
    document.querySelectorAll("[data-cav-field]").forEach(input => {
      const field = input.dataset.cavField;
      if (msg.source === field) return;
      input.value = msg[field] == null ? "" :
        msg[field].toLocaleString("pt-BR", {maximumSignificantDigits: 12, useGrouping: false});
    });
  });
  Shiny.addCustomMessageHandler("cavTable", open => {
    document.getElementById("cav_table_panel").open = open;
  });
  document.addEventListener("click", e => {
    if (e.target.closest("#consult-cav")) {
      Shiny.setInputValue("consult_cav", true, {priority: "event"});
    }
  });

  // Projeta o clique no segmento visível mais próximo, inclusive entre amostras.
  let start;
  document.addEventListener("pointerdown", e => {
    start = e.target.closest("#cav_graph, #cav_area_graph") ? [e.clientX, e.clientY] : null;
  }, true);
  document.addEventListener("pointerup", e => {
    if (!start || Math.hypot(e.clientX-start[0], e.clientY-start[1]) > 4) return;
    start = null;
    const plot = e.target.closest("#cav_graph, #cav_area_graph");
    if (!plot || !plot._fullLayout || !plot.data.length) return;
    const {xaxis: x, yaxis: y} = plot._fullLayout;
    const box = plot.getBoundingClientRect();
    const px = e.clientX - box.left - x._offset;
    const py = e.clientY - box.top - y._offset;
    if (px < 0 || py < 0 || px > x._length || py > y._length) return;
    const curve = plot.data[0];
    let best = 14, level;
    for (let i = 1; i < curve.y.length; i++) {
      const a = x.d2p(curve.x[i-1]), b = y.d2p(curve.y[i-1]);
      const dx = x.d2p(curve.x[i]) - a, dy = y.d2p(curve.y[i]) - b;
      const t = Math.min(1, Math.max(0, ((px-a)*dx + (py-b)*dy) / (dx*dx + dy*dy)));
      const distance = Math.hypot(px-a-t*dx, py-b-t*dy);
      if (distance < best) {
        best = distance;
        level = curve.y[i-1] + t * (curve.y[i] - curve.y[i-1]);
      }
    }
    if (level != null) edit("graph", level);
  }, true);
})();
