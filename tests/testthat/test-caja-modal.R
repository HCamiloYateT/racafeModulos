test_that("CajaModal conserva la caja, el botón y los tipos de valor", {
  caja <- function(...) as.character(.cm_caja(..., formato = "numero", texto = "<b>Café</b>", icono = "users"))
  con_boton <- caja(1234.5, id_boton = "kpi-btn_abrir")
  expect_match(con_boton, "small-box bg-white", fixed = TRUE)
  expect_match(con_boton, "1,234.50", fixed = TRUE)
  expect_match(con_boton, "<b>Café</b>", fixed = TRUE)
  expect_match(con_boton, 'id="kpi-btn_abrir"', fixed = TRUE)
  expect_false(grepl("Ver detalle", caja("Activo"), fixed = TRUE))
  expect_match(caja(html_valor(0.5, "porcentaje", "#27AE60")), "50.00%", fixed = TRUE)
  expect_error(caja(NA_real_), "valor")
  expect_error(caja(1, colores = "white"), "fondo")
})

test_that("CajaModal muestra el valor reactivo y habilita el detalle solo con contenido", {
  valor <- shiny::reactiveVal(10)
  args <- list(valor = valor, texto = "Clientes", contenido_modal = function() shiny::p("Detalle"))
  shiny::testServer(CajaModal, args = args, {
    expect_match(output$caja$html, "10.00", fixed = TRUE)
    expect_match(output$caja$html, session$ns("btn_abrir"), fixed = TRUE)
    valor(20)
    session$flushReact()
    expect_match(output$caja$html, "20.00", fixed = TRUE)
  })
  shiny::testServer(CajaModal, args = args[c("valor", "texto")], {
    expect_false(grepl("btn_abrir", output$caja$html, fixed = TRUE))
  })
})
