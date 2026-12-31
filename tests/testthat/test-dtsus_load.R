# testando o dtsus_load
test_that("dtsus_load integração completa", {
  skip_if_offline()
  skip_on_cran()

  # 1. Baixar e salvar arquivo
  pasta_teste <- tempdir()

  res_download <- dtsus_download(
    fonte = "CNES",
    tipo = "LT",
    uf = "MG",
    Data_inicio = 201801,
    open = FALSE,
    save.dbc = TRUE,
    pasta.dbc = pasta_teste,
    return_files = TRUE
  )

  # Verifica se baixou
  expect_true(
    file.exists(file.path(pasta_teste, res_download$files$arquivos[1]))
  )

  # 2. Ler com dtsus_load
  res_load <- dtsus_load(
    fonte = "CNES",
    tipo = "LT",
    uf = "MG",
    Data_inicio = 201801,
    pasta.dbc = pasta_teste,
    verbose = FALSE
  )

  expect_type(res_load, "list")
  expect_true(all(c("files", "data") %in% names(res_load)))
  expect_s3_class(res_load$data, "data.frame")
  expect_true(nrow(res_load$data) > 0)
  expect_equal(res_load$files$status_load[1], "Carregado")

  # 3. Tentar ler arquivo inexistente
  res_vazio <- suppressWarnings(
    dtsus_load(
      fonte = "CNES",
      tipo = "LT",
      uf = "AC",
      Data_inicio = 201912,
      pasta.dbc = pasta_teste,
      verbose = FALSE
    )
  )

  expect_null(res_vazio$data)
  expect_true(all(is.na(res_vazio$files$status_load)))

  expect_null(res_vazio$data)
  expect_true(all(is.na(res_vazio$files$status_load)))

  # Limpeza
  unlink(file.path(pasta_teste, res_download$files$arquivos[1]))
})




test_that("dtsus_load carrega multiplos arquivos da mesma competencia", {

  # Criar pasta temporaria
  pasta_teste <- tempfile()
  dir.create(pasta_teste)

  tryCatch({

    # Arquivo DBC de exemplo
    dbc_exemplo <- system.file(
      "files/sids.dbc",
      package = "read.dbc"
    )

    expect_true(file.exists(dbc_exemplo))

    # Simular tres arquivos da mesma competencia
    arquivos <- c(
      "PASP2511a.DBC",
      "PASP2511b.dbc",
      "PASP2511c.dbc"
    )

    expect_true(all(file.copy(
      rep(dbc_exemplo, length(arquivos)),
      file.path(pasta_teste, arquivos)
    )))

    # Quantidade de registros por arquivo
    n_registros <- nrow(
      read.dbc::read.dbc(dbc_exemplo, as.is = TRUE)
    )

    # Carregar arquivos
    res <- dtsus_load(
      fonte = "SIA",
      tipo = "PA",
      uf = "SP",
      Data_inicio = 202511,
      Data_fim = 202512,
      pasta.dbc = pasta_teste
    )

    # Verificar os arquivos encontrados
    expect_equal(sum(res$files$existe_dbc), 3)

    expect_setequal(
      basename(res$files$caminho_dbc[res$files$existe_dbc]),
      arquivos
    )

    # Verificar quantidade total de registros
    expect_equal(nrow(res$data), n_registros * 3)

    # Verificar status dos arquivos carregados
    expect_true(all(
      res$files$status_load[res$files$existe_dbc] == "Carregado"
    ))

    # Verificar competencia sem arquivo
    expect_equal(sum(!res$files$existe_dbc), 1)

  }, finally = {
    unlink(pasta_teste, recursive = TRUE)
  })

})

