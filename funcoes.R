#' Pirâmides populacionais com os arquivos de população
#' disponibilizados pelo DATASUS 
#' 
#' 
plot_pir <- function(pop, tabela = FALSE, ano = NULL, local="popula\U00e7\U00e3o", title = NULL, npop = NULL, fontsize = 1.1, axes=FALSE, fonte=NULL, x.lim=NULL, colmasc="mediumblue", colfem="red2", colfxetar="white", border=par("fg"), inside=T, drop.unused.levels = FALSE, ...) 
{
  if(tabela == FALSE) {
# Reduzir nomes de variáveis em maiúsculas
pop <- Hmisc::upData(pop, lowernames=T)
# -.-.-.-.-.-.-.-.- PREPARAR A VARIÁVEL FAIXA ETÁRIA -.-.-.-.-.-.-.-.-
if(exists("fxetaria", where = pop)) {
  pop$fxetaria[pop$fxetaria == "I000"] <- NA
  pop <- na.omit(pop)
  pop$fxetaria <- as.factor(pop$fxetaria)
  nfaixas = length(levels(pop$fxetaria))
  
  if(is.null(pop$fxetar5)) {
    pop$fxetar5 <- cut(as.numeric(pop$fxetaria), breaks = c(0, 5, 10, 15, 20, 21, 22, 23, 24, 25, 26, 27, 28, 29, 30, 31, 32, 33))
    levels(pop$fxetar5) <- c("0-4", "5-9", "10-14", "15-19", "20-24", "25-29", "30-34", "35-39", "40-44", "45-49", "50-54", "55-59", "60-64", "65-69", "70-74", "75-79", "80 +")
  }
}

# -.-.-.-.-.-.-.-.- TABULAR A BASE, ESCREVER ARQUIVO E CRIAR OBJETO "pir"
  xx <- xtabs(populacao ~ fxetar5 + sexo, data = pop, 
              drop.unused.levels = drop.unused.levels)
  colnames(xx) <- c('masculino', 'feminino')
  write.table(xx, "apagar.dat")
  pir <- read.table("apagar.dat")
  file.remove("apagar.dat")
  ano <- pop$ano[1]
  }  
  if(tabela == TRUE) {
    pir <- pop
    if(is.null(ano)) ano <- "ano"
    names(pir) <- colnames(pir)
  }
  masc   <- names(pir)[1]
  fem    <- names(pir)[2]
  limite <- round(max(prop.table(pir)),digits=2)
  if(is.null(x.lim)) limite <- limite
    else limite <- x.lim
  metade <- limite/2
  eixo <- seq(-limite, limite, by = metade)
  if(!isFALSE(npop)) {
    if(is.null(npop)){
      npop <- sum(pir)
    } else if(!is.null(npop)) {
      npop <- npop
    } 
    npop <- formatC(npop, format="fg", big.mark=".", decimal.mark = ",")
  }
  if(is.null(fonte))
    fonte <- "Fonte: DATASUS (www.datasus.gov.br)" #, ano"
  else fonte <- fonte
  # }
# .-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-
#                    Pirâmide populacional
# .-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-
  par(xpd=NA)
  barplot(height    = -prop.table(pir)[,1], 
          horiz     = T, 
          xlim      = c(-limite, limite), 
          space     = 0, 
          col       = colmasc, 
          border    = border, 
          font      = 2, 
          axes      = axes, 
          axisnames = FALSE)
  barplot(height    = prop.table(pir)[,2], 
          horiz     = T, 
          xlim      = c(-limite, limite), 
          space     = 0, 
          col       = colfem, 
          border    = border, 
          axes      = axes, 
          axisnames = FALSE, 
          add       = T)
  axis(side     = 1, 
       at       = seq(-limite, limite, by=metade), 
       labels   = paste(c(limite, metade, 0, metade, limite)*100, "%", sep=""), 
       font     = 2, 
       cex.axis = fontsize-.2)
  text(x = 0, y = seq(1:17), 
       labels=row.names(pir), 
       adj=c(0.5,1), 
       font=2, 
       col=colfxetar, 
       cex = fontsize-.35)
  if(!isFALSE(title)){
    if(is.null(title)) 
      title(main = paste("Pir\U00e2mide populacional.  ", 
                         local, ",  ", ano, ".", sep=""), 
            cex.main = fontsize, ...) 
    else title(main = title, cex.main = fontsize, ...)
  }

  if(!isFALSE(npop))
    mtext(paste("(n =", npop, "hab.)"), cex=fontsize-.3, font=2)
  
  text(-metade, -4, masc, font=2, col=colmasc, cex = fontsize-.2)
  text(metade, -4, fem, font=2, col=colfem, cex = fontsize-.2)
  if(!isFALSE(fonte))
    text(-(metade*1), -5, fonte, cex=fontsize-.35, font=4)
  segments(-prop.table(pir)[,1][17], 17, prop.table(pir)[,2][17], 17, col="white")
  
return(pir)
}



ufbr <- function(nomes = FALSE){
  CO_UF <- as.character(c(11:17,     # N
                          21:29,     # NE
                          31:33, 35, # SE
                          41:43,     # S
                          50:53))    # CO
  tabela <- data.frame(
    CO_UF,
    "UF_SIGLA" = factor(c("RO", "AC", "AM", "RR", "PA", "AP", "TO",
                          "MA", "PI", "CE", "RN", "PB", "PE", "AL", "SE", "BA",
                          "MG", "ES", "RJ", "SP",
                          "PR", "SC", "RS", "MS",
                          "MT", "GO", "DF")),
    "REGIAO"   = factor(substr(CO_UF, 1, 1), labels = c("N", "NE", "SE", "S", "CO"))
  )
  if(nomes == TRUE) {
    tabela$UF_NOME <- c("Rond\U00f4nia", "Acre", "Amazonas", "Roraima", "Par\U00e1",
                        "Amap\U00e1", "Tocantins",
                        "Maranh\U00e3o", "Piau\U00ed", "Cear\U00e1", "Rio Grande do Norte",
                        "Para\u00edba", "Pernambuco", "Alagoas", "Sergipe", "Bahia",
                        "Minas Gerais", "Esp\U00edrito Santo", "Rio de Janeiro", "S\U00e3o Paulo",
                        "Paran\U00e1", "Santa Catarina", "Rio Grande do Sul",
                        "Mato Grosso do Sul", "Mato Grosso", "Goi\U00e1s", "Distrito Federal")
    tabela <- tabela[c(1:2, 4, 3)]
    levels(tabela$REGIAO) <- c("Norte", "Nordeste", "Sudeste", "Sul", "Centro-Oeste")
  }
  tabela
}



ufbr2 <- function(x) {
  banco <- left_join(csapAIH::ufbr(nomes = TRUE)[-4],
                     x %>% 
                       mutate(CO_UF = substr(munic_res, 1, 2)),
  )
  names(banco) <- tolower(names(banco))
  banco
}
