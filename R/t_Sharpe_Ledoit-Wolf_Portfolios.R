#' t_Sharpe_Test_Ledoit_Wolf_Portfolios
#'@description
#' Analyse the difference of Sharpe Ratio portfolios. Return p-value.

#'@param Model 1 or 2 with or without significance
#'@examples
#' t_Sharpe_Ledoit_Wolf_Portfolios(Model=1)

#'@export
t_Sharpe_Ledoit_Wolf_Portfolios<-function(Model=1){

  ################################################################################
  # Graphic Annualized Returns
  library(writexl)
  library(stringr)
  library(dplyr)
  library(PeerPerformance)
  Dados_teste=NULL
    load('~/Comparativo_Rm_Horizon_Anual.rda')
    Dados_teste=Comparativo_Rm_Horizon_Anual

      #Dados_teste2=matrix(nrow=nrow(Dados_teste),ncol=ncol(Dados_teste) )
      Linhas_Colunas=as.numeric(ncol(Dados_teste))
      Dados_teste2 = matrix(nrow=Linhas_Colunas, ncol=Linhas_Colunas)
      Dados_teste2[]=0

  if (Model==1){
    Linhas_Colunas=as.numeric(ncol(Dados_teste))
    Comparativo_t_test = matrix(nrow=Linhas_Colunas, ncol=Linhas_Colunas)
    col_names=colnames(Dados_teste)
    colnames(Comparativo_t_test)=col_names
    rownames(Comparativo_t_test)=colnames(Dados_teste)

      for (i in (1:(ncol(Dados_teste)))){
        for (j in (1:ncol(Dados_teste))){
          if(i<=j){
            x <- as.numeric(Dados_teste[,i])
            y <- as.numeric(Dados_teste[,j])
            # Garanta limpeza e formato numérico
            idx <- is.finite(x) & is.finite(y)
            x_clean <- as.numeric(x[idx])
            y_clean <- as.numeric(y[idx])

            # Regra prática para o tamanho do bloco: b = round(T^(1/3))
            bloco_sugerido <- max(1, round(length(x_clean)^(1/3)))
            meu_control <- list(
              type = 2,
              ttype = 1,
              hac = FALSE,
              nBoot = 4999,
              bBoot = 5,
              pBoot = 1
            )
            set.seed(05)

            Comparativo_t_test[j,i]=PeerPerformance::sharpeTesting(x=x, y=y,
                                                  meu_control)$pval
          } else {
            x <- as.numeric(Dados_teste2[,i])
            y <- as.numeric(Dados_teste2[,j])
            # Garanta limpeza e formato numérico
            idx <- is.finite(x) & is.finite(y)
            x_clean <- as.numeric(x[idx])
            y_clean <- as.numeric(y[idx])

            # Regra prática para o tamanho do bloco: b = round(T^(1/3))
            bloco_sugerido <- max(1, round(length(x_clean)^(1/3)))
            meu_control <- list(
              type = 2,
              ttype = 1,
              hac = FALSE,
              nBoot = 4999,
              bBoot = 5,
              pBoot = 1
            )
            set.seed(05)
            Comparativo_t_test[j,i]=PeerPerformance::sharpeTesting(x=x, y=y,
                                                  meu_control)$pval
          }

        }
      }


    Comparativo_t_test[is.nan(Comparativo_t_test)]=NA
    Comparativo_t_test[Comparativo_t_test=="NaN"]=NA
    options(scipen=999)
    Comparativo_t_test=format(round(Comparativo_t_test,3), nsmall=4)
    Comparativo_t_test=as.data.frame(Comparativo_t_test)
    Comparativo_t_test[is.na(Comparativo_t_test)]=as.character('')
    View(Comparativo_t_test)

    Comparativo_t_Sharpe_Ledoit_Wolf = Comparativo_t_test
    save(Comparativo_t_Sharpe_Ledoit_Wolf, file='~/Comparativo_t_Sharpe_Ledoit_Wolf.rda')
    t_test= colnames(as.data.frame(Dados_teste))
    Comparativo_t_test_Tabela=as.data.frame(cbind(t_test,Comparativo_t_test))
    write_xlsx(Comparativo_t_test_Tabela, '~/Comparativo_t_Sharpe_Ledoit_Wolf.xlsx')
  }

  ######
if (Model==2){
  Linhas=as.numeric(ncol(Dados_teste))
  Comparativo_t_test = matrix(nrow=Linhas, ncol=2*Linhas)
  col_names=colnames(Dados_teste)
  Insert=rep('',2*ncol(Dados_teste))
  for(i in 1:length(col_names)){
    Insert[i*2-1]=col_names[i]
  }
  colnames(Comparativo_t_test)=Insert
  rownames(Comparativo_t_test)=colnames(Dados_teste)


    for (i in (1:(ncol(Dados_teste)))){
      for (j in (1:ncol(Dados_teste))){
        if(i<=j){
          x <- as.numeric(Dados_teste[,i])
          y <- as.numeric(Dados_teste[,j])
          # Garanta limpeza e formato numérico
          idx <- is.finite(x) & is.finite(y)
          x_clean <- as.numeric(x[idx])
          y_clean <- as.numeric(y[idx])

          # Regra prática para o tamanho do bloco: b = round(T^(1/3))
          bloco_sugerido <- max(1, round(length(x_clean)^(1/3)))
          meu_control <- list(
            type = 2,
            ttype = 1,
            hac = FALSE,
            nBoot = 4999,
            bBoot = 5,
            pBoot = 1
          )
          set.seed(05)
          Comparativo_t_test[j,i*2-1]=PeerPerformance::sharpeTesting(x=x, y=y,
                                                    meu_control)$pval
          if (Comparativo_t_test[j,i*2-1]<0.1){
            Comparativo_t_test[j,i*2]=0.1
          }
          if (Comparativo_t_test[j,i*2-1]<0.05){
            Comparativo_t_test[j,i*2]=0.05
          }
          if (Comparativo_t_test[j,i*2-1]<0.01){
            Comparativo_t_test[j,i*2]=0.01
          }

        } else {
          x <- as.numeric(Dados_teste[,i])
          y <- as.numeric(Dados_teste[,j])
          # Garanta limpeza e formato numérico
          idx <- is.finite(x) & is.finite(y)
          x_clean <- as.numeric(x[idx])
          y_clean <- as.numeric(y[idx])

          # Regra prática para o tamanho do bloco: b = round(T^(1/3))
          bloco_sugerido <- max(1, round(length(x_clean)^(1/3)))
          meu_control <- list(
            type = 2,
            ttype = 1,
            hac = FALSE,
            nBoot = 4999,
            bBoot = 5,
            pBoot = 1
          )
          set.seed(05)
          Comparativo_t_test[j,i*2-1]=PeerPerformance::sharpeTesting(x=x, y=y,
                                                    meu_control)$pval
          if (Comparativo_t_test[j,i*2-1]<0.1){
            Comparativo_t_test[j,i*2]=0.1
          }
          if (Comparativo_t_test[j,i*2-1]<0.05){
            Comparativo_t_test[j,i*2]=0.05
          }
          if (Comparativo_t_test[j,i*2-1]<0.01){
            Comparativo_t_test[j,i*2]=0.01
          }

        }

      }

  }



  Comparativo_t_test[is.nan(Comparativo_t_test)]=NA
  Comparativo_t_test[Comparativo_t_test=="NaN"]=NA
  options(scipen=999)
  Comparativo_t_test=format(round(Comparativo_t_test,3), nsmall=3)
  for (i in (1:(ncol(Dados_teste)))){
    for (j in (1:ncol(Dados_teste))){
      if (Comparativo_t_test[j,i*2-1]<0.1){
        Comparativo_t_test[j,i*2]="*"
      }
      if (Comparativo_t_test[j,i*2-1]<0.05){
        Comparativo_t_test[j,i*2]="**"
      }
      if (Comparativo_t_test[j,i*2-1]<0.01){
        Comparativo_t_test[j,i*2]="***"
      }
      #if (Comparativo_t_test[j,i*2-1]<0.00001){
      #Comparativo_t_test[j,i*2-1]=round(0.0000,4)
      #}
    }}
  Comparativo_t_test=as.data.frame(Comparativo_t_test)
  Comparativo_t_test[is.na(Comparativo_t_test)]=as.character('')
  View(Comparativo_t_test)

  Comparativo_t_Sharpe_Ledoit_Wolf = Comparativo_t_test
  save(Comparativo_t_Sharpe_Ledoit_Wolf, file='~/Comparativo_t_Sharpe_Ledoit_Wolf.rda')
  t_test= colnames(as.data.frame(Dados_teste))
  Comparativo_t_test_Tabela=as.data.frame(cbind(t_test,Comparativo_t_test))
  write_xlsx(Comparativo_t_test_Tabela, '~/Comparativo_t_Sharpe_Ledoit_Wolf.xlsx')
}
  ################################################################################
}
