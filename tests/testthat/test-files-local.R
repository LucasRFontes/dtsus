# Funcao auxiliar para criar diretorios temporarios
com_pastas_teste <- function(teste) {
  
  pasta <- tempfile()
  dir.create(pasta)
  
  on.exit(unlink(pasta, recursive = TRUE), add = TRUE)
  
  pasta.dbc <- file.path(pasta, "dbc")
  pasta.parquet <- file.path(pasta, "parquet")
  
  dir.create(pasta.dbc)
  dir.create(pasta.parquet)
  
  teste(pasta.dbc, pasta.parquet)
}


test_that("dts_files identifica somente arquivos DBC", {
  
  com_pastas_teste(function(pasta.dbc, pasta.parquet) {
    
    file.create(file.path(pasta.dbc, "RDAC2501.dbc"))
    
    files <- data.frame(nome_arquivo = "RDAC2501")
    
    res <- dts_files(files, pasta.dbc = pasta.dbc)
    
    expect_true(res$existe_dbc)
    expect_false(res$existe_parquet)
    expect_equal(res$arquivo_dbc, "RDAC2501.dbc")
    expect_true(is.na(res$caminho_parquet))
  })
})


test_that("dts_files identifica somente arquivos Parquet", {
  
  com_pastas_teste(function(pasta.dbc, pasta.parquet) {
    
    file.create(file.path(pasta.parquet, "RDAC2501.parquet"))
    
    files <- data.frame(nome_arquivo = "RDAC2501")
    
    res <- dts_files(files, pasta.parquet = pasta.parquet)
    
    expect_false(res$existe_dbc)
    expect_true(res$existe_parquet)
    expect_equal(res$arquivo_parquet, "RDAC2501.parquet")
    expect_true(is.na(res$caminho_dbc))
  })
})


test_that("dts_files associa DBC e Parquet correspondentes", {
  
  com_pastas_teste(function(pasta.dbc, pasta.parquet) {
    
    file.create(file.path(pasta.dbc, "RDAC2501.dbc"))
    file.create(file.path(pasta.parquet, "RDAC2501.parquet"))
    
    files <- data.frame(nome_arquivo = "RDAC2501")
    
    res <- dts_files(files, pasta.dbc, pasta.parquet)
    
    expect_equal(nrow(res), 1)
    expect_true(res$existe_dbc)
    expect_true(res$existe_parquet)
  })
})


test_that("dts_files preserva competencias sem arquivos", {
  
  com_pastas_teste(function(pasta.dbc, pasta.parquet) {
    
    files <- data.frame(
      nome_arquivo = c("RDAC2501", "RDAC2502")
    )
    
    res <- dts_files(files, pasta.dbc, pasta.parquet)
    
    expect_equal(nrow(res), 2)
    expect_true(all(!res$existe_dbc))
    expect_true(all(!res$existe_parquet))
    expect_true(all(is.na(res$caminho_dbc)))
    expect_true(all(is.na(res$caminho_parquet)))
  })
})


test_that("dts_files identifica multiplos arquivos por competencia", {
  
  com_pastas_teste(function(pasta.dbc, pasta.parquet) {
    
    file.create(file.path(pasta.dbc, "RDAC2501A.dbc"))
    file.create(file.path(pasta.dbc, "RDAC2501B.dbc"))
    file.create(file.path(pasta.parquet, "RDAC2501A.parquet"))
    
    files <- data.frame(nome_arquivo = "RDAC2501")
    
    res <- dts_files(files, pasta.dbc, pasta.parquet)
    
    expect_equal(nrow(res), 2)
    expect_equal(sum(res$existe_dbc), 2)
    expect_equal(sum(res$existe_parquet), 1)
    
    expect_true(
      res$existe_parquet[res$arquivo_dbc == "RDAC2501A.dbc"]
    )
    
    expect_false(
      res$existe_parquet[res$arquivo_dbc == "RDAC2501B.dbc"]
    )
  })
})


test_that("dts_files ignora arquivos nao solicitados", {
  
  com_pastas_teste(function(pasta.dbc, pasta.parquet) {
    
    file.create(file.path(pasta.dbc, "RDAC2501.dbc"))
    file.create(file.path(pasta.dbc, "RDMG2501.dbc"))
    
    files <- data.frame(nome_arquivo = "RDAC2501")
    
    res <- dts_files(files, pasta.dbc)
    
    expect_equal(nrow(res), 1)
    expect_equal(res$arquivo_dbc, "RDAC2501.dbc")
  })
})


test_that("dts_files preserva a ordem original", {
  
  com_pastas_teste(function(pasta.dbc, pasta.parquet) {
    
    file.create(file.path(pasta.dbc, "RDAC2501.dbc"))
    file.create(file.path(pasta.dbc, "RDAC2502.dbc"))
    
    files <- data.frame(
      nome_arquivo = c("RDAC2502", "RDAC2501")
    )
    
    res <- dts_files(files, pasta.dbc)
    
    expect_equal(res$nome_arquivo, files$nome_arquivo)
  })
})


test_that("dts_files ignora diferencas entre maiusculas e minusculas", {
  
  com_pastas_teste(function(pasta.dbc, pasta.parquet) {
    
    file.create(file.path(pasta.dbc, "rdac2501.DBC"))
    
    files <- data.frame(nome_arquivo = "RDAC2501")
    
    res <- dts_files(files, pasta.dbc)
    
    expect_true(res$existe_dbc)
    expect_equal(res$arquivo_dbc, "rdac2501.DBC")
  })
})
