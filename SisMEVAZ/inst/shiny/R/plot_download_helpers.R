# A exportacao no navegador preserva as curvas visiveis e o zoom do usuario.
downloadable_plot <- function(outputId, height = "400px") {
  shiny::tags$div(class = "mevaz-downloadable-plot",
    shiny::tags$div(class = "mevaz-plot-download-toolbar",
      shiny::tags$label(`for` = paste0(outputId, "_image_format"), "Formato:", class = "mevaz-image-format-label"),
      shiny::tags$select(id = paste0(outputId, "_image_format"),
        class = "form-select form-select-sm mevaz-image-format", `aria-label` = "Formato da figura",
        shiny::tags$option(value = "png", "PNG"),
        shiny::tags$option(value = "jpeg", "JPG"),
        shiny::tags$option(value = "svg", "SVG")),
      shiny::tags$button(type = "button", class = "btn btn-outline-primary btn-sm mevaz-download-plot",
        `data-plot-id` = outputId, `aria-label` = "Baixar este gráfico como figura", "Baixar figura"),
      shiny::tags$span(class = "mevaz-plot-download-status", role = "status", `aria-live` = "polite")
    ),
    plotly::plotlyOutput(outputId, height = height)
  )
}
