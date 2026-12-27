
# Funcoes de validacao
# Fonte
dts_validate_fonte_tipo <- function(fonte = NA, tipo = NA){

  if (length(fonte) != 1 || is.na(fonte)) {
    stop("[ERRO] Informe uma fonte valida do DATASUS (ex: CNES, SIH, SIA, SIM).", call. = FALSE)
  }

  fonte <- toupper(trimws(fonte))

  # Fontes de dados disponiveis para download
  base_mappimg <- list(
    CIH = 'CR',
    CIHA = 'CIHA',
    CNES = c("DC","EE","EF","EP","EQ","GM","HB","IN","LT","PF","RC","SR","ST"),
    ESUS = 'DCCR',
    PCE = 'PCE',
    PNI = c("CPNI","DPNI"),
    PO = 'PO',
    RESP = 'RESP',
    SIA = c("AB","ABO","ACF","AD","AM","AN","AQ","AR","ATD","PA","PS","SAD"),
    SIH = c("ER","RD","RJ","SP"),
    SIM = c("DO","DOEXT","DOFET","DOINF","DOMAT","DOR","DOREXT"),
    SINAN = c("ACBI","ACGR","AIDA","AIDC","ANIM","ANTR","BOTU","CANC","CHAG",
              "CHIK","COLE","COQU","DCRJ","DENG","DERM","DIFT","ESPO","ESQU",
              "EXAN","FMAC","FTIF","HANS","HANT","HEPA","HIVA","HIVC","HIVE",
              "HIVG","IEXO","INFL","LEIV","LEPT","LER", "LERD","LTAN","MALA",
              "MENI","MENT","NTRA","PAIR","PEST","PFAN","PNEU","RAIV","ROTA",
              "SDTA","SIFA","SIFC","SIFG","SRC", "TETA","TETN","TOXC","TOXG",
              "TRAC","TUBE","VARC","VIOL","ZIKA"),
    SINASC = c("DN","DNEX",'DNR'),
    SISCOLO = c("CC","HC"),
    SISMAMA = c("CM","HM","MM"),
    SISPRENATAL = 'PN'
  )

  if (!fonte %in% names(base_mappimg)) {
    stop(sprintf(
      "[ERRO] Fonte invalida: '%s'. Fontes disponiveis: %s",
      fonte, paste(names(base_mappimg), collapse = ", ")
    ), call. = FALSE)
  }

  tp <- base_mappimg[[fonte]]

  # Validando o argumento tipo
  if (length(tipo) == 0) {
    tipo <- NA_character_
  }

  if (length(tipo) != 1) {
    stop("[ERRO] Informe apenas um tipo.", call. = FALSE)
  }

  # Se so existir um tipo possivel
  if (length(tp) == 1) {
    if (!is.na(tipo) && toupper(trimws(tipo)) != tp) {
      warning(sprintf(
        "[AVISO] Fonte '%s' so possui tipo '%s'. Ignorando tipo informado: '%s'",
        fonte, tp, tipo
      ), call. = FALSE)
    }
    tipo <- tp

  } else {
    tipo <- toupper(trimws(tipo))

    if(all(is.na(tipo)) || length(tipo) != 1) {
      stop(sprintf(
        "[ERRO] Para a fonte '%s', informe um tipo valido. Tipos disponiveis: %s",
        fonte,
        paste(tp, collapse = ", ")
      ), call. = FALSE)
    }


    if (!tipo %in% tp) {
      stop(sprintf(
        "[ERRO] Tipo invalido para '%s': '%s'. Tipos disponiveis: %s",
        fonte, tipo, paste(tp, collapse = ", ")
      ), call. = FALSE)
    }
  }

  # verificando se a fonte e anual ou mensal
  font_anual <- c('ESUS','PCE','PNI','PO','RESP','SIM','SINAN','SINASC')

  if(fonte %in% font_anual){
    periodicidade <- 'anual'
  }else{
    periodicidade <- 'mensal'
  }

  return(list(fonte = fonte,
              tipo = tipo,
              periodicidade = periodicidade))
}

# uf
dts_validate_uf <- function(uf = NA){

  # Lista de UFs
  ufs <- c("BR","AC","AL","AP","AM","BA","CE","DF","ES","GO","MA",
           "MT","MS","MG","PA","PB","PR","PE","PI","RJ","RN",
           "RS","RO","RR","SC","SP","SE","TO","IG")

  # Verificar argumento
  if(length(uf) == 0 || all(is.na(uf))){
    stop("[ERRO] UF nao informada. Use siglas validas (ex: MG, SP, RJ).",
         call. = FALSE)
  }

  # Padronizar
  uf <- unique(toupper(trimws(uf)))

  # Identificar valores invalidos
  erro <- uf[is.na(uf) | !uf %in% ufs]

  if(length(erro) > 0){
    stop(sprintf("[ERRO] UF invalida(s): %s. Use siglas validas (ex: MG, SP, RJ).",
                 paste(erro,collapse = ", ")),call. = FALSE)
  }

  return(uf)
}

# Data
dts_validate_data <- function(x,periodicidade) {

  if(length(x) != 1 || is.na(x)){
    stop("[ERRO] Informe uma data valida.", call. = FALSE)
  }

  # Remover espacos antes/depois
  x <- as.character(x)
  x <- trimws(x)
  # Verificar se tem exatamente 6 digitos
  if(periodicidade =='mensal'){
    if (!grepl("^[0-9]{6}$", x)) {
      stop("[ERRO] Data invalida. Para bases mensais use AAAAMM (ex: 202412).", call. = FALSE)
    }

    # Separar ano e mes
    ano <- substr(x, 1, 4)
    mes <- substr(x, 5, 6)

    # Validar ano
    if (as.integer(ano) <= 1965 |
        as.integer(ano) > as.integer(format(Sys.Date(), "%Y"))) {
      stop("[ERRO] O ano nao pode ser menor que 1965 e nao pode ser maior que a data atual.",call. = FALSE)
    }


    # Validar mes
    if (!(mes %in% sprintf("%02d", 1:12))) {
      stop("[ERRO] Data invalida. Para bases mensais use AAAAMM (ex: 202412).", call. = FALSE)
    }

    # Retornar como lista ou tibble
    return(list(
      ano = as.integer(ano),
      mes = as.integer(mes)
    ))
  }

  if(periodicidade =='anual'){
    if (!grepl("^[0-9]{4}$", x)) {
      stop("[ERRO] Data invalida. Para bases anuais use AAAA (ex: 2024).", call. = FALSE)
    }

    # Separar ano e mes
    ano <- x

    # Validar ano
    if (as.integer(ano) <= 1965 |
        as.integer(ano) > as.integer(format(Sys.Date(), "%Y"))) {
      stop("[ERRO] O ano nao pode ser menor que 1965 e nao pode ser maior que a data atual.",call. = FALSE)
    }

    # Retornar como lista ou tibble
    return(list(
      ano = as.integer(ano)
    ))
  }

}

# Valida a pasta que armazena o dbc e o parquet
dts_validate_dir <- function(
    save = TRUE,
    path = NULL,
    tipo = "arquivo"
){

  if (!isTRUE(save)) {
    return(NULL)
  }

  # Caso nao seja informada uma pasta
  if (is.null(path)) {

    warning(
      sprintf(
        "[AVISO] Pasta para %s nao informada. Utilizando: %s",
        tipo,
        normalizePath(getwd(), winslash = "/", mustWork = FALSE)
      ),
      call. = FALSE
    )

    return(getwd())
  }

  # Validando o caminho informado
  if (!is.character(path) || length(path) != 1 ||
      is.na(path) || trimws(path) == "") {

    stop("[ERRO] Informe um caminho valido.", call. = FALSE)
  }

  # Criando a pasta caso nao exista
  if (!dir.exists(path)) {

    dir.create(path, recursive = TRUE, showWarnings = FALSE)

    if (!dir.exists(path)) {
      stop(sprintf(
        "[ERRO] Nao foi possivel criar a pasta: %s", path
      ), call. = FALSE)
    }

    message("[INFO] Pasta criada: ", path)
  }

  return(path)
}
# Valida a pasta que armazena o dbc e o parquet
dts_validate_path <- function(path) {

  # Validando o caminho informado
  if (!is.character(path) || length(path) != 1 ||
      is.na(path) || trimws(path) == "") {

    stop("[ERRO] Informe um caminho valido.", call. = FALSE)
  }

  # Verificando se a pasta existe
  if (!dir.exists(path)) {

    stop(sprintf(
      "[ERRO] Pasta selecionada nao encontrada: %s", path
    ), call. = FALSE)
  }

  return(path)

}

# Valida se a conexao com a internet esta ok
dts_validate_internet <- function(verbose = TRUE) {

  if (!curl::has_internet()) {
    stop("[ERRO] Sem conexao com a internet. Verifique sua rede e tente novamente.",call. = FALSE)
  }

  if (isTRUE(verbose)) {message("[INFO] Conexao com a internet: OK")}

  invisible(TRUE)
}

## VAlida e prepara o request das bases
dts_preparar_request <- function(fonte,
                                 tipo,
                                 uf,
                                 Data_inicio,
                                 Data_fim = NULL){

  font_valid <- dts_validate_fonte_tipo(fonte,tipo) # Valida fonte e tipo
  fonte <- font_valid$fonte
  tipo <- font_valid$tipo
  prdcd <- font_valid$periodicidade
  uf <- dts_validate_uf(uf) # valida a UF

  Data_inicio <- dts_validate_data(Data_inicio,periodicidade = prdcd) # Validando se a data foi preenchida corretamente

  if(!is.null(Data_fim)){
    Data_fim <- dts_validate_data(Data_fim,periodicidade = prdcd)
  } # Validando se a data FINAL foi preenchida corretamente

  #criando a sequencia das datas para realizar o downlad
  sequencia_datas <- dts_seq_data(Data_inicio = Data_inicio,Data_fim = Data_fim)

  files <- dts_files_wb(fonte,tipo,uf,sequencia_datas)

  return(list(
    fonte = fonte,
    tipo  = tipo,
    uf    = uf,
    periodicidade = prdcd,
    files = files
  ))
}

# Valida argumentos logicos
dts_validate_logical <- function(x, argumento){

  if(!is.logical(x) || length(x) != 1 || is.na(x)){
    stop(sprintf(
      "[ERRO] O argumento '%s' deve ser TRUE ou FALSE.",
      argumento
    ), call. = FALSE)
  }

  invisible(x)
}
