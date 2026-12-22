(() => {
  function zoom(panel, action) {
    const frame = panel.querySelector(".network-frame");
    const canvas = frame.querySelector(".network-canvas");
    const current = Number(canvas.dataset.scale || 1);
    const fit = Math.min(1, (panel.clientWidth - 12) / canvas.offsetWidth,
                          (panel.clientHeight - 12) / canvas.offsetHeight);
    let x = (panel.scrollLeft + panel.clientWidth / 2 - frame.offsetLeft) / current;
    let y = (panel.scrollTop + panel.clientHeight / 2 - frame.offsetTop) / current;
    let scale = Math.max(fit, Math.min(2, current * (action === "in" ? 1.4 : 1/1.4)));
    if (action === "fit") scale = fit;
    if (action === "center") {
      const node = canvas.querySelector(".network-node");
      x = node.offsetLeft + node.offsetWidth / 2;
      y = node.offsetTop + node.offsetHeight / 2;
      scale = 1;
    }
    canvas.dataset.scale = scale;
    canvas.style.transform = "scale(" + scale + ")";
    frame.style.width = canvas.offsetWidth * scale + "px";
    frame.style.height = canvas.offsetHeight * scale + "px";
    panel.scrollLeft = x * scale + frame.offsetLeft - panel.clientWidth / 2;
    panel.scrollTop = y * scale + frame.offsetTop - panel.clientHeight / 2;
  }
  document.addEventListener("click", event => {
    const node = event.target.closest("[data-reservoir]");
    if (node) Shiny.setInputValue("network_focus", node.dataset.reservoir, {priority: "event"});
    if (event.target.closest("[data-network-open]")) document.getElementById("show_network").click();
    const control = event.target.closest("[data-network-zoom]");
    if (control) zoom(control.closest(".modal-body").querySelector(".network-scroll"), control.dataset.networkZoom);
  });
  $(document).on("shown.bs.modal", event => {
    const panel = event.target.querySelector(".network-scroll");
    if (panel) zoom(panel, "center");
  });
})();
