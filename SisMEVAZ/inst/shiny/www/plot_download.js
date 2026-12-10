(function () {
  'use strict';
  document.addEventListener('click', async function (event) {
    var button = event.target.closest('.mevaz-download-plot');
    if (!button || button.disabled) return;
    var toolbar = button.closest('.mevaz-plot-download-toolbar');
    var status = toolbar.querySelector('.mevaz-plot-download-status');
    var id = button.getAttribute('data-plot-id');
    var output = document.getElementById(id);
    var graph = output && (output.matches('.js-plotly-plot') ? output : output.querySelector('.js-plotly-plot'));
    var format = toolbar.querySelector('.mevaz-image-format').value;
    if (!graph || !window.Plotly || !graph._fullLayout) {
      status.textContent = 'Aguarde o carregamento do gráfico.';
      return;
    }
    button.disabled = true;
    status.textContent = 'Preparando figura...';
    try {
      await window.Plotly.downloadImage(graph, {
        format: format,
        filename: 'SisMEVAZ_' + id,
        width: Math.round(graph._fullLayout.width),
        height: Math.round(graph._fullLayout.height),
        scale: format === 'svg' ? 1 : 2
      });
      status.textContent = '';
    } catch (error) {
      status.textContent = 'Não foi possível baixar a figura. Tente novamente.';
    } finally {
      button.disabled = false;
    }
  });
}());
