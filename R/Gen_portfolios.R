#' Gen_portfolios
#' @export
#' @param N_Assets limit of asset numbers in the portfolio
#' @param Initial_Date_Testing Initial Date of Test Series
#' @param Final_Date_Testing Final Date Test Series, if '' is the system date
#' @param Rf Risk free rate
#' @param type_ANNt Select type ANNt:
#' "T1"= NNet_Signal_Traning;
#' "T2"= NNet_t_Training;
#' "T3"= MC_Signal_Training;
#' "T4"= MC_t_Training;
#' "T5"= NNet_Signal_Test;
#' "T6"= NNet_t_Test;
#' "T7"= MC_Signal_Test;
#' "T8"= Type_ANNt: MC_t_Test
#' @param ANNt_Prob generate the portfolios with ANNt probability only. Default is "No".
#' Alternative inform: "Yes, Num_Assets, nd nPoints,
#' Type_ANNt_Prob Technique utilized to solve the Probability:
#' "Cov" Covariance is standard.
#' "Cov2" Covariance 2 use two lambdas.
#' "BETA" (Binary Excedance & Tail Assessment Matrix) use parameters of skewness and kurtosis;
#' "CATS" (Convexity & Asymmetric Tail Scoring) use parameters of skewness and kurtosis with higher moments;
#' "DSR" (Downside Semi-Variance Risk): Directly identifies the strict focus on downside semi-variance (downside risk) relative to the reference point \[\\mu _{p}\].
#' "Omega": Use the Omega ratio;
#' "VaR" use the Value at Risk; "Semi-Var" use semi-variance, and
#' Lambda (only one Lambda or two Lambdas).
#' @author Alexandre Silva de Oliveira
#' @examples
#' N_Assets <- 3
#' Initial_Date_Testing <- c('2023-01-03')
#' Final_Date_Testing <- c('')
#' Rf <- 0
#' type_ANNt <- 'T8'
#' ANNt_Prob <- c('Yes', 170, 500, 'Cov', 0.01, 0.8)
#' # Generate assets portfolio (maximum N assets specified)
#' Gen_portfolios(3,'2023-01-03','',0,'T8')
#'
Gen_portfolios <-function(N_Assets, Initial_Date_Testing, Final_Date_Testing,
                          Rf, type_ANNt, ANNt_Prob='No'){

  suppressPackageStartupMessages({
  library(quantmod)
  library(PortfolioAnalytics)
  library(PerformanceAnalytics)
  #library(nse2r)
  library(MFDFA)
  library(xts)
  library(quantmod)
  library(PerformanceAnalytics)
  library(magrittr)
  library(fBasics)
  library(tidyverse)
  library(stringr)
  library(dplyr)
  library(neuralnet)
  library(zoo)
  library(forecast)
  library(timetk)
  library(moments)
  library(data.table)
  library(ggplot2)
  library(rvest)
  library(caret)
  library (readxl)
  library(writexl)
  library(portfolio.optimization)
  library(PortfolioAnalytics)
  library(ROI)
  library(fPortfolio)
  library(timeSeries)
  library(gridExtra)
  library(cowplot)
  library(portfolioBacktest)
  library(CVXR)
  library(MFDFA)
  library(DEoptim)
    if (!requireNamespace("IntroCompFinR", quietly = TRUE)) {
      install.packages("IntroCompFinR", repos="http://R-Forge.R-project.org")
    }
  library(IntroCompFinR)
  library(Matrix)
  })
  #load('~/Rf.rda')


  if(type_ANNt=='T1'){
    load('~/T1.rda')
    Type_ANNt=T1
    message("T1= Type_ANNt: NNet_Signal_Traning - Assets with the highest probability obtained with the NeuralNet Package's ANN and Signal probability in the training sample is implemented")
  } else {
    if(type_ANNt=='T2'){
      load('~/T2.rda')
      Type_ANNt=T2
      message("T2= Type_ANNt: NNet_t_Training - Assets with the highest probability obtained with the NeuralNet Package´s ANN and Student's t probability distribution  in the training sample is implemented")
    } else{
      if(type_ANNt=='T3'){
        load('~/T3.rda')
        Type_ANNt=T3
        message("T3= Type_ANNt: MC_Signal_Training - Assets with the highest probability obtained with the manually programmed ANN and Signal probability in the training sample is implemented")
      } else{
        if(type_ANNt=='T4'){
          load('~/T4.rda')
          Type_ANNt=T4
          message("T4= Type_ANNt: MC_t_Training - Assets with the highest probability obtained with the manually programmed ANN and Signal probability in the test sample is implemented")
        } else{
          if(type_ANNt=='T5'){
            load('~/T5.rda')
            Type_ANNt=T5
            message("T5= Type_ANNt: NNet_Signal_Test - Assets with the highest probability obtained with the NeuralNet Package's ANN and Signal probability in the test sample is implemented")
          } else{
            if(type_ANNt=='T6'){
              load('~/T6.rda')
              Type_ANNt=T6
              message("T6= Type_ANNt: NNet_t_Test - Assets with the highest probability obtained with the NeuralNet Package´s ANN and Student's t probability distribution  in the test sample is implemented")
            } else{
              if(type_ANNt=='T7'){
                load('~/T7.rda')
                Type_ANNt=T7
                message("T7= Type_ANNt: MC_Signal_Test - Assets with the highest probability obtained with the manually programmed ANN and Signal probability in the test sample is implemented")
              } else{
                if(type_ANNt=='T8'){
                  load("~/T8.rda") # Carrega objeto scenario.set
                  Type_ANNt=T8
                  message("T8= Type_ANNt: MC_t_Test - Assets with the highest probability obtained with the manually programmed ANN and Student's t probability distribution  in the test sample is implemented")
                }}}}}}}}

  save(Type_ANNt, type_ANNt, file='~/Type_ANNt.rda')
  #save(type_ANNt, file='~/type_ANNt.rda')

  # Duração do processamento 1720/length(dados)=1.2 min)
  if (file.exists("~/x5.rda")==TRUE){
  load("~/x5.rda") # Carrega objeto scenario.set
  } else { x5=Rf}
  load("~/scenario.set.rda") # Carrega objeto scenario.set
  load("~/I_dataPredict.rda") # Carrega objeto scenario.set
  load("~/F_dataPredict.rda") # Carrega objeto scenario.set
  if(Rf=='x5'){
    Rf=x5
  }
  if(exists('Initial_Date_Testing')==FALSE) {
    load("~/Initial_Date_Testing.rda")
  }
  if(exists('Final_Date_Testing')==FALSE){
    load("~/Final_Date_Training.rda")
    load("~/Final_Date_Testing.rda")
  }

  if(file.exists("~/Signal_Sharpe.rda")==TRUE){
    load("~/Signal_Sharpe.rda")
  }else{
    Signal_Sharpe=0
    save(Signal_Sharpe, file="~/Signal_Sharpe.rda")
  }

  # h is the number of assets, case the ANNt_Oliveira_Ceretta went used
  if(N_Assets=='n_Assets'){
    load('~/x4.rda')
    N_Assets=x4
  }
  dados<-scenario.set
  nAtivos = ncol(dados)

  Fator_Tempo = 180/(nrow(dados))
  Unidade=' minute(s)'
  Tempo= round(Fator_Tempo*(ncol((dados))-1),2)
  if (Tempo>120){
    Unidade=' hour(s)'
    Tempo=round(Tempo/60,2)
  }
  dados2=data.frame(dados)
  cat(paste("
   Estimating portfolios, total processing time: ", Tempo, Unidade,"
___________________________________________________________________
", sep=""))

  n_assets=N_Assets

  if(Initial_Date_Testing==('')){
    load("~/x1.rda")
    Final_Date_Training=x1

    if(length(which(rownames(as.data.frame(scenario.set))==Final_Date_Training))==0){
      while(length(which(rownames(as.data.frame(scenario.set))==Final_Date_Training))==0){
        dia=as.Date(Final_Date_Training)
        new_day=dia-1
        Final_Date_Training = as.character(new_day)
      }
    }

    D = which(rownames(as.data.frame(scenario.set))==Final_Date_Training)
    Initial_Date_Testing= rownames(as.data.frame(scenario.set)[D+1,])
  }
  if(length(which(rownames(dados2)==Initial_Date_Testing))==0){
    #Final_Date_Testing=rownames(dados2[nrow(dados2),])
    #Final_Date_Testing=Sys.Date()
    while(length(which(rownames(dados2)==Initial_Date_Testing))==0){
      dia=as.Date(Initial_Date_Testing)
      new_day=dia+1
      Initial_Date_Testing = as.character(new_day)
      print ('Initial Ok')
    }
    #print ('Initial Date Testing Ok')
  }
  if(Final_Date_Testing==('')){
    Final_Date_Testing=rownames(dados2[nrow(dados2),])
    #Final_Date_Testing=Sys.Date()
  }
  if(length(which(rownames(dados2)==Final_Date_Testing))==0){
    #Final_Date_Testing=rownames(dados2[nrow(dados2),])
    #Final_Date_Testing=Sys.Date()
    while(length(which(rownames(dados2)==Final_Date_Testing))==0){
      dia=as.Date(Final_Date_Testing)
      new_day=dia-1
      Final_Date_Testing = as.character(new_day)
      #print ('Final Ok')
    }
    #print ('Initial Date Testing Ok')
  }


  Rf=Rf/100

  scenario.set = data.frame(scenario.set)
  if(class(Initial_Date_Testing)!=('numeric')){
    Datas1Predict = rownames(scenario.set)[
      (which(rownames(scenario.set)==Initial_Date_Testing)):(which(rownames(scenario.set)==Final_Date_Testing))]
  }else{
    Datas1Predict = rownames(scenario.set)[(Initial_Date_Testing+6):(which(rownames(scenario.set)==Final_Date_Testing))]
  }
  save(Datas1Predict,file='~/Datas1Predict.rda')
  PosCovidSP500 = as.matrix(scenario.set[Datas1Predict,1])
  colnames(PosCovidSP500)=colnames(scenario.set[1])
  rownames(PosCovidSP500)=Datas1Predict
  TodosAtivosPredict = as.matrix(rbind(scenario.set[Datas1Predict,-1]))

  options(warn=-1)

  print("Dates Verification Ok")
  ######################## Adjust of nrow series for GMV and Sharpe #############
  all.returns <- TodosAtivosPredict
  #  if (nrow(all.returns)<ncol(all.returns)){
  #    message("The length of the series is less than the number of assets. I will increase the length so I can calculate the Sharpe portfolio of all assets. I'll do this just for this portfolio, ok!")
  #  }
  if ((nrow(all.returns)<ncol(all.returns))==TRUE){
    I = which(rownames(scenario.set)==rownames(all.returns)[nrow(all.returns)])
    I = I-(ncol(all.returns))-9
    Inicio=rownames(scenario.set)[I]
    Fim=rownames(all.returns)[nrow(all.returns)]


    while(length(which(rownames(scenario.set)==Inicio))==0){
      dia=as.Date(Inicio)
      new_day=dia-1
      Inicio = as.character(new_day)
    }

    while(length(which(rownames(scenario.set)==Fim))==0){
      dia=as.Date(Fim)
      new_day=dia-1
      Fim = as.character(new_day)
    }
    all.returns=scenario.set[which(rownames(scenario.set)==as.character(Inicio)):which(rownames(scenario.set)==Fim),-1]
  }

if ((ncol(TodosAtivosPredict)<nrow(TodosAtivosPredict))==TRUE){
  all.returns=TodosAtivosPredict
}

  # y=0
  #  for (k in 1:(nAtivos-1)){
  #  ativo = k
  #Envelope
  #  for( m in 1:nrow(all.returns)){
  #    if(all.returns[m,k]==0){
  #    all.returns[m,k]==0.0000000001
  #   x=1
  #    y=y+x
  #  }}}

  #Contador=round(nrow(all.returns),-1)
  #if(nrow(all.returns)-Contador<0){
  #Contador=Contador-10
  #}
  #Remover= nrow(all.returns)-Contador
  #if(ncol(all.returns)>10){
  #  all.returns <- all.returns[1:(nrow(all.returns)-Remover),]

   # if (nrow(all.returns)-ncol(all.returns)<10){
    #  Inicio=as.Date(rownames(all.returns)[1])
    #  Fim=as.Date(rownames(all.returns)[nrow(all.returns)])
    #  all.returns=scenario.set[(which(rownames(scenario.set)==Inicio)-20):which(rownames(scenario.set)==Fim),-1]
    #}
  #}


  #if(ncol(scenario.set)>480 & ncol(scenario.set)<500){
  #  Fi = ncol(scenario.set)+9
  #  I=(nrow(all.returns)-Fi)+1
  #  all.returns=all.returns[I:nrow(all.returns),]
  #}

  print("Lenght Data Verification Ok")
  ###############################################################################




  a<-0.9
  N<-1024
  tsx<-MFsim(N,a)

  #### Cria??o da vari?vel de armazenamento dos resultados das RNAs Test
  #### Particular por Probabilidade t de Student
  ResProb_MFractal = matrix(ncol=nAtivos-1,nrow=1)
  ResProb_MFractal = data.frame(ResProb_MFractal)
  colnames(ResProb_MFractal)=colnames(scenario.set)[-1]
  ResProb_MFractal

  # Criando as vari?veis como vetor para treinamento - com datas espec?ficas
  for (k in 1:(nAtivos-1)){
    ativo = k+1
    #Envelope
    test_logic = which(scenario.set[,ativo]==0)
    if(length(test_logic)!=0){
      test_logico=NULL
      for( m in 2:length(test_logic)){
        test_logico[m-1] = test_logic[m]-test_logic[m-1]
      }
      if(any(is.na(test_logico))==TRUE){
        test_logico=0}
    } else{ test_logico=0}


    Test_logico_ =any(test_logico==1)
    if(Test_logico_==TRUE){
      MDM=0
    } else {
      # Calculo das defasagens para cada ativo
      dat_MF <- data.frame(dados[,ativo])
      rownames(dat_MF)=rownames(dados)
      Inicio_data = Initial_Date_Testing
      Fim_data = Final_Date_Testing
      I_data = which(rownames(dat_MF)==Inicio_data)
      F_data = which(rownames(dat_MF)==Fim_data)
      if(class(Initial_Date_Testing)==('numeric')){
        I_data=Initial_Date_Testing
      }
      entradas = as.matrix(dat_MF[I_data:F_data,])
      saidas = as.matrix(dat_MF[(I_data+1):(F_data+1),1])

      scale=10:100
      q<--10:10
      m<-1
      b_MF<-MFDFA(as.timeSeries(dat_MF), scale, m, q)

      # MDM - Market Deficiency Measure
      MDM = 1/2*(abs((b_MF$Hq[1]-0.5))+abs(b_MF$Hq[11]-0.5))
      ## Not run:
      ## Results plot ####
    }

    # Resultados das Probabilidades

    ResProb_MFractal[1,k]= MDM

  }

  print("MDM Verification Ok")
  # Classificacao Muti_Fractal
  #Classificacao_MFractal <- sort(ResProb_MFractal, decreasing=FALSE)
  nomes = colnames(ResProb_MFractal)
  prob = t(ResProb_MFractal)
  Res=as.matrix(ResProb_MFractal)
  Res2 = data.frame(Nomes=nomes,Prob=Res[1,])
  Test = arrange(Res2, desc(Prob))
  Classificacao_MFractal= matrix(data=ncol(ResProb_MFractal):1, nrow=1, ncol=ncol(ResProb_MFractal))
  colnames(Classificacao_MFractal)= Test$Nomes
  Classificacao_MFractal[1,]=Test$Prob

  #Classificacao_MFractal <- sort(ResProb_MFractal, decreasing=TRUE)

  # Carteira Multifractal
  Class=colnames(Classificacao_MFractal)
  Carteira_MFractal = Class[1:n_assets]
  C_MFractal = as.data.frame(scenario.set) %>%
    dplyr::select(which((colnames(scenario.set) %in% Carteira_MFractal)))
  C_MFractal = C_MFractal[Datas1Predict,]
  save(C_MFractal,file='~/CMFractal.rda')
  Pesos_MFractal = c(rep(1/n_assets,n_assets))
  save(Pesos_MFractal, file='~/Pesos_MFractal.rda')
  Ret_C_MFractal_EQ = as.matrix(C_MFractal) %*% Pesos_MFractal

  # Weight extract
  C_Pesos_MFractal = data.frame(colnames(C_MFractal),Pesos_MFractal)
  Pesos_MFractal_1 <- C_Pesos_MFractal[C_Pesos_MFractal[,2]>0,]
  Pesos_MFractal_2<- t(matrix(Pesos_MFractal_1[,2]))
  colnames(Pesos_MFractal_2) <- Pesos_MFractal_1[,1]
  rownames(Pesos_MFractal_2)<-'Weight'
  #print(paste('Weights of the MF-EQ Portfolio:'))
  #   print(Pesos_MFractal_2)

  # Carteira de Markovitz de Minima Variância M_Fractal
  save(C_MFractal, file='~/C_MFractal.rda')
  tryCatch({
    Pesos_MFractal_Mkv <- round(tseries::portfolio.optim(as.matrix(C_MFractal))$pw, 4)

    if(any(is.na(Pesos_MFractal_Mkv))==TRUE){
      EPR=colMeans(C_MFractal)
      COV=nearPD(as.matrix(cov(C_MFractal)))$mat
      GMV_MF=globalMin.portfolio(EPR,COV, shorts = FALSE)
      GMV_Return_MF = GMV_MF$er
      GMV_sd_MF = GMV_MF$sd
      Pesos_MFractal_Mkv  = GMV_MF$weights
    }
  }, error=function(e){
    EPR=colMeans(C_MFractal)
    COV=nearPD(as.matrix(cov(C_MFractal)))$mat
    GMV_MF=globalMin.portfolio(EPR,COV, shorts = FALSE)
    GMV_Return_MF = GMV_MF$er
    GMV_sd_MF = GMV_MF$sd
    Pesos_MFractal_Mkv  = GMV_MF$weights
  })





  Ret_C_MFractal = as.matrix(C_MFractal)%*% Pesos_MFractal_Mkv


  # Weight extract
  C_Pesos_MFractal_Mkv = data.frame(colnames(C_MFractal),Pesos_MFractal_Mkv)
  Pesos_MFractal_Mkv1 <- C_Pesos_MFractal_Mkv[C_Pesos_MFractal_Mkv[,2]>0,]
  Pesos_MFractal_Mkv2<- t(matrix(Pesos_MFractal_Mkv1[,2]))
  colnames(Pesos_MFractal_Mkv2) <- Pesos_MFractal_Mkv1[,1]
  rownames(Pesos_MFractal_Mkv2)<-'Weight'
  #print(paste('Weights of the MF-MKW Portfolio:'))
  #   print(Pesos_MFractal_Mkv2)




  ################################################################################
  # Comparativo com a Carteira Multi Fractal _ MF
  # Carteira de Buffet - 7 ativos - 80%
  scenario.set = data.frame(scenario.set)

  #Datas1Predict = rownames(scenario.set)[
  # (which(rownames(scenario.set)=="2020-01-20")):(nrow(scenario.set)-1)]

  ###################################################################################
  # Carteira de Markovitz de Minima Variância obtida a partir de todos ativos
  TodosAtivosPredict = as.matrix(rbind(scenario.set[Datas1Predict,-1]))
  #pesos_todosPredict <- round(tseries::portfolio.optim(all.returns)$pw, 4)
  library(quadprog)
  library(Matrix)

  assets= ncol(all.returns)
  save(all.returns, file='~/all.returns.rda')
  H <- cov(all.returns)
  #H <- nearPD(as.matrix(cov(all.returns)))$mat
  f <- rep(0, assets)
  Aeq <- rep(1, assets)
  beq <- 1
  lb <- rep(0, assets)
  ub <- rep(1, assets)

  tryCatch({
    soluction <- quadprog(H, f, NULL, NULL, Aeq, beq, lb, ub)
    pesos_todosPredict <- round(soluction$x, 4)
      if(any(is.na(pesos_todosPredict))==TRUE){
        EPR=colMeans(all.returns)
        COV=nearPD(as.matrix(cov(all.returns)))$mat
        GMV=globalMin.portfolio(EPR,COV, shorts = FALSE)
        GMV_Return = GMV$er
        GMV_sd = GMV$sd
        pesos_todosPredict = GMV$weights
      }
    }, error=function(e){
      EPR=colMeans(all.returns)
      COV=nearPD(as.matrix(cov(all.returns)))$mat
      GMV=globalMin.portfolio(EPR,COV, shorts = FALSE)
      GMV_Return = GMV$er
      GMV_sd = GMV$sd
      pesos_todosPredict = GMV$weights
    })
  #pesos_todosPredict


  #ts=as.ts(all.returns[11:nrow(all.returns),])
  #pd_D_mat <- nearPD(ts)

  #output <- solve.QP(Dmat = as.matrix(ts),
  #                   dvec = d_vec,
  #                  Amat = ts,
  #                   bvec = 0,
  #                  meq  = 1)

  RetornoMedioMArkovitz = as.matrix(TodosAtivosPredict)%*% pesos_todosPredict
  MKW = as.matrix(all.returns)%*% pesos_todosPredict
  mean_MKW=mean(MKW)
  sd_MKW=sd(MKW)

  # Weight extract
  Carteira_Markov = data.frame(colnames(TodosAtivosPredict),pesos_todosPredict)
  Pesos_C_Markov <- Carteira_Markov[Carteira_Markov[,2]>0,]
  Pesos_C_Markov2 <- t(matrix(Pesos_C_Markov[,2]))
  colnames(Pesos_C_Markov2) <- Pesos_C_Markov[,1]
  rownames(Pesos_C_Markov2)<-'Weight'
  print(paste('[1] weights of the MARKOWITZ Portfolio:'))
  print(Pesos_C_Markov2)

  print(paste('[2] Weights of the MF-EQ Portfolio:'))
  print(Pesos_MFractal_2)

  print(paste('[3] Weights of the MF_MKW Portfolio:'))
  print(Pesos_MFractal_Mkv2)

  CarteiraComparativa = colnames(Type_ANNt[1:n_assets])
  ##################### Verificacao de tickers incorretos
  #tem_numero <- grepl("[0-9]", CarteiraComparativa)
  tem_numero <- grepl("^V\\d+$", CarteiraComparativa)
  if(length(tem_numero)!=0){
    teste=CarteiraComparativa[tem_numero]
    nomes_errados=which(CarteiraComparativa==teste)
    correcao=colnames(Type_ANNt[n_assets+1])
    CarteiraComparativa[nomes_errados]=correcao
  }

  #####################


  # Carteira de pesos iguais
  PesosComparativos = c(rep(1/n_assets,n_assets))

  if (length(CarteiraComparativa)!=length(PesosComparativos)){
    CarteiraComparativa[length(PesosComparativos)]=colnames(Type_ANNt[n_assets+1])
  }

  save(CarteiraComparativa, file='~/CarteiraComparativa.rda')

  C_Net_T_comparativa = as.data.frame(scenario.set) %>%
    dplyr::select(which((colnames(scenario.set) %in% CarteiraComparativa)))
  C_Net_T_comparativa = C_Net_T_comparativa[Datas1Predict,]

  save(C_Net_T_comparativa, file='~/C_Net_T_comparativa.rda')
  save(PesosComparativos, file='~/PesosComparativos.rda')

  Media_C_Net_T_Comparativa = as.matrix(C_Net_T_comparativa) %*% PesosComparativos


  # Weight extract
  C_Pesos_Eq_ANNt= data.frame(colnames(C_Net_T_comparativa),PesosComparativos)
  Pesos_ANNt_Eq1 <- C_Pesos_Eq_ANNt[C_Pesos_Eq_ANNt[,2]>0,]
  Pesos_ANNt_Eq2<- round(t(matrix(Pesos_ANNt_Eq1[,2])),4)
  colnames(Pesos_ANNt_Eq2) <- Pesos_ANNt_Eq1[,1]
  rownames(Pesos_ANNt_Eq2)<-'Weight'
  print(paste('[4] Weights of the ANNt_EQ Portfolio:'))
  print(Pesos_ANNt_Eq2)


  ###############################################################################
  # GMV - Global Minimum Variance
  if(nrow(TodosAtivosPredict)<ncol(TodosAtivosPredict)){
    #EPR=colMeans(all.returns)
    #COV=var(all.returns)
    #GMV=globalMin.portfolio(EPR,COV)
    GMV_Return = mean(RetornoMedioMArkovitz)
    GMV_sd = sd(RetornoMedioMArkovitz)
    weight_GMV = pesos_todosPredict
  }else{
    EPR=colMeans(TodosAtivosPredict)
    save(TodosAtivosPredict, file='~/TodosAtivosPredict.rda')
    COV=nearPD(as.matrix(cov(TodosAtivosPredict)))$mat
    GMV=globalMin.portfolio(EPR,COV, shorts=FALSE)
    GMV_Return = GMV$er
    GMV_sd = GMV$sd
    weight_GMV = GMV$weights}


  ##############################################################################
  # Carteira RNA NNet dist T com pesos de Markovitz  para Comparação
  save(C_Net_T_comparativa, file='~/C_Net_T_comparativa.rda')
  tryCatch({
    pesos_MarkovitzNNet_T <- round(tseries::portfolio.optim(
      as.matrix(C_Net_T_comparativa))$pw, 4)
        if(any(is.na(pesos_MarkovitzNNet_T))==TRUE){
          EPR=colMeans(C_Net_T_comparativa)
          COV=nearPD(as.matrix(cov(C_Net_T_comparativa)))$mat
          GMV_Net=globalMin.portfolio(EPR,COV, shorts = FALSE)
          GMV_Return_Net = GMV_Net$er
          GMV_sd_Net = GMV_Net$sd
          pesos_MarkovitzNNet_T  = GMV_Net$weights
        }
    }, error=function(e){
      EPR=colMeans(C_Net_T_comparativa)
      COV=nearPD(as.matrix(cov(C_Net_T_comparativa)))$mat
      GMV_Net=globalMin.portfolio(EPR,COV, shorts = FALSE)
      GMV_Return_Net = GMV_Net$er
      GMV_sd_Net = GMV_Net$sd
      pesos_MarkovitzNNet_T  = GMV_Net$weights
    }, finnaly = {
      if (exists('pesos_MarkovitzNNet_T')==FALSE){
        EPR=colMeans(C_Net_T_comparativa)
        COV=nearPD(as.matrix(cov(C_Net_T_comparativa)))$mat
        GMV_Net=globalMin.portfolio(EPR,COV, shorts = FALSE)
        GMV_Return_Net = GMV_Net$er
        GMV_sd_Net = GMV_Net$sd
        pesos_MarkovitzNNet_T  = GMV_Net$weights
          }
  })


  Ret_Medio_RNA_T_Mkv = as.matrix(C_Net_T_comparativa) %*% pesos_MarkovitzNNet_T

  # Weight extract
  C_Pesos_MKV_ANNt= data.frame(colnames(C_Net_T_comparativa),pesos_MarkovitzNNet_T)
  Pesos_ANNt_Mkv1 <- C_Pesos_MKV_ANNt[C_Pesos_MKV_ANNt[,2]>0,]
  Pesos_ANNt_Mkv2<- t(matrix(Pesos_ANNt_Mkv1[,2]))
  colnames(Pesos_ANNt_Mkv2) <- Pesos_ANNt_Mkv1[,1]
  rownames(Pesos_ANNt_Mkv2)<-'Weight'
  print(paste('[5] Weights of the ANNt_MKW Portfolio:'))
  print(Pesos_ANNt_Mkv2)



  ################################cARTEIRAS SHARPE ###############################
  ### Carteira Sharpe todos os ativos
  ## Optmization
  symbols = colnames(TodosAtivosPredict)
  #####

  #init.portf <- portfolio.spec(assets = symbols)
  #init.portf <- add.constraint(portfolio = init.portf, type = "full_investment")
  #init.portf <- add.constraint(portfolio = init.portf, type = "long_only")
  #init.portf <- add.objective(portfolio = init.portf, type = "return", name = "mean")
  #init.portf

  #init.portf <- add.constraint(portfolio = init.portf, type = "risk",
  #                             name = "StdDev", multiplier = 0)
  #port1 <- add.constraint(portfolio = init.portf,
  #                        type = "diversification", min=0, max=1,
  #                        indexnum=2)
  #port1 <- add.constraint(portfolio = init.portf, type = "risk", name = "StdDev")


  ### Carteira Sharpe todos os ativos
  #maxSRport.rp <- optimize.portfolio(R=TodosAtivosPredict,
  #                                  portfolio = port1,
  #                                   optimize_method = "random",
  #                                  search_size = 20000,
  #                                 maxSR=TRUE, trace = TRUE)
  #maxSRport.rp

  #maxSR.weight.rp <- extractWeights(maxSRport.rp)


  ##############################################################################
  ######## Sharpe Calculate
  ##############################################################################
  if(Final_Date_Testing=='2022-07-12'){
    all.returns <- all.returns[1:(nrow(all.returns)-60),]


    init.portf <- portfolio.spec(assets = symbols)
    init.portf <- add.constraint(portfolio = init.portf, type = "full_investment")
    init.portf <- add.constraint(portfolio = init.portf, type = "long_only")
    init.portf <- add.objective(portfolio = init.portf, type = "return", name = "mean")
    init.portf

    init.portf <- add.constraint(portfolio = init.portf, type = "risk",
                                 name = "StdDev", multiplier = 0)
    port1 <- add.constraint(portfolio = init.portf,
                            type = "diversification", min=0, max=1,
                            indexnum=2)
    port1 <- add.constraint(portfolio = init.portf, type = "risk", name = "StdDev")


    ### Carteira Sharpe todos os ativos
    maxSRport.rp <- optimize.portfolio(R=all.returns,
                                       portfolio = port1,
                                       optimize_method = "random",
                                       search_size = 20000,
                                       maxSR=TRUE, trace = TRUE)
    maxSRport.rp

    weight_test <- extractWeights(maxSRport.rp)



  } else{
    #######################Verify if ANNt_Oliveira_Ceretta_S was ativate###########
    if (file.exists('~/weight_test.rda')==TRUE){
      load('~/weight_test.rda')
      load('~/sd_sharpe.rda')
      load('~/weight_test.rda')
    } else{weight_test=NULL}

    if(Signal_Sharpe==0 | length(weight_test)!=ncol(all.returns)){

      n_testing=which(rownames(dados2)==Final_Date_Testing)-which(rownames(dados2)==Initial_Date_Testing)
      #if(n_testing<ncol(dados2)){
      #  stop("You need to specify a test period greater than the number of assets for the Sharpe portfolio to have a solution!")
      #}

      ####### set up portfolio with objetive and constraints
      #n.assets <- length(colnames(all.returns))
      #port.sec <- portfolio.spec(assets = colnames(all.returns))
      #port.sec <- add.objective(portfolio = port.sec, type = "risk", name = "StdDev")
      #port.sec <- add.objective(portfolio = port.sec, type = "return", name = "mean")
      #port.sec <- add.constraint(portfolio = port.sec, type = "full_investiment")
      #port.sec <- add.constraint(portfolio = port.sec, type = "box", min = 0, max = 1)


      # map off efficient frontier (for variance risk)
      #eff.frontier <- create.EfficientFrontier(R = all.returns, portfolio = port.sec,
      #                                         n.portfolio = 2000, type = "mean-StdDev")

      # Daily Sharpe ratio
      rf=(1+Rf)^(1/252)-1
      #sharpe.ratios <- (eff.frontier$frontier[,"mean"]-rf)/eff.frontier$frontier[,"StdDev"]
      #max.sharpe.ratio <- sharpe.ratios[sharpe.ratios==max(sharpe.ratios)]
      #optimal.port.name <- names(max.sharpe.ratio)
      #optimal.mean <- eff.frontier$frontier[optimal.port.name,"mean"]
      #optimal.sd <- eff.frontier$frontier[optimal.port.name,"StdDev"]

      #n.trading.days.per.year <- 1

      #print(sprintf("Optimal Sharpe Ratio: %f", max.sharpe.ratio*sqrt(n.trading.days.per.year)))
      #print(sprintf("Optimal E(port return): %f", optimal.mean*sqrt(n.trading.days.per.year)))
      #mean_sharpe = optimal.mean*sqrt(n.trading.days.per.year)
      #print(sprintf("Optimal sd(port return): %f", optimal.sd*sqrt(n.trading.days.per.year)))
      #sd_sharpe <- optimal.sd*sqrt(n.trading.days.per.year)

      #print("Optimal weights")
      #weight_test <- eff.frontier$frontier[optimal.port.name,(1:n.assets)+3]


      ################# SHARPE manual construction ###############################
      ################# Envelope LOOP 5000 vezes #######################################
      {

        pesosCarteira <- function(retornosAtivos, retornoAlvo) {
          ## Argumentos:
          # retornosAtivos - conjunto de dados dos retornos dos ativos
          # retornoAlvo - o retorno-alvo da carteira

          ##  A fun??o solve.QP() do pacote quadprog implementa o m?todo dual de Goldfarb e Idnani (1982, 1983)
          ##  para a solu??o do problema de otimiza??o quadr?tica na forma
          ##  min(-d'b + 1/2 b' Db) com as restri??es A'T b >= b0.

          ## Para detalhes, veja D. Goldfarb and A. Idnani (1983). "A numerically stable dual method for solving strictly convex #quadratic programs". Mathematical Programming, 27, 1-33.

          ## A solu??o aqui s?o os pesos que minimizam o risco para o retorno em 'retornoAlvo'

          if(!require("quadprog")) install.packages("quadprog")
          suppressMessages(suppressWarnings(library(quadprog)))

          nAtivos  <-  ncol(retornosAtivos)
          portfolio <- solve.QP(
            Dmat <- nearPD(as.matrix(cov(retornosAtivos)))$mat,
            #Dmat <- cov(retornosAtivos),                        # matriz D
            dvec <- rep(0, times = nAtivos),                    # vetor  d
            Amat <- t(rbind(retorno = colMeans(retornosAtivos), # matriz A de restri??es
                            orcamento = rep(1, nAtivos),
                            longa = diag(nAtivos))),
            bvec <- c(retorno = retornoAlvo,                    # vetor  b0
                      orcamento = 1,
                      longa = rep(0, times = nAtivos)),
            meq = 2)                                            # as primeiro meq restri??es s?o igualdades

          pesos  <-  portfolio$solution # vetor contendo a solu??o do problema
          pesos
        }



        fronteiraCarteira <- function(retornosAtivos, nPontos = 40) {
          # Quantidade de ativos
          nAtivos <- ncol(retornosAtivos)
          # Retornos-alvo
          mu <- colMeans(retornosAtivos)
          retornoAlvo <- seq(min(mu), max(mu), length = nPontos)
          # Pesos ?timos
          pesos <- rep(0, nAtivos)
          pesos[which.min(mu)] <- 1
          for (i in 2:(nPontos-1)) {
            novosPesos <- pesosCarteira(retornosAtivos, retornoAlvo[i])
            pesos <- rbind(pesos, novosPesos)
          }
          novosPesos <- rep(0, nAtivos)
          novosPesos[which.max(mu)] <- 1
          pesos <- rbind(pesos, novosPesos)
          pesos <- round(pesos, 4)
          colnames(pesos) <- colnames(retornosAtivos)
          rownames(pesos) <- 1:nPontos

          # Valor do retorno
          pesos
        }


        retornosAtivos = all.returns


        pesos_front <- fronteiraCarteira(retornosAtivos, nPontos=500)


        Medias_set.returns <- as.matrix(t(apply(all.returns, 2, mean)))
        mu = Medias_set.returns
        retornoAlvos  <-  seq(min(mu), max(mu), length = nrow(pesos_front))

        riscosAlvo  <-  NULL
        for (i in 1:nrow(pesos_front)) {
          novoRiscoAlvo  <-  sqrt(pesos_front[i, ] %*%
                                    cov(retornosAtivos) %*%
                                    pesos_front[i, ])
          riscosAlvo  <-  c(riscosAlvo, novoRiscoAlvo)
        }

        rf=(1+Rf)^(1/252)-1
        S_=tan((retornoAlvos-rf)/riscosAlvo)

        fronteiraEficiente <- data.frame(risco=riscosAlvo, retorno=retornoAlvos, Sharpe = S_)
        sHARPEMAX = which(fronteiraEficiente$Sharpe==max(fronteiraEficiente$Sharpe))

        mean_sharpe=fronteiraEficiente$retorno[sHARPEMAX]
        sd_sharpe=fronteiraEficiente$risco[sHARPEMAX]
        weight_test = pesos_front[sHARPEMAX,]

      }

    }else{
      load('~/mean_sharpe.rda')
      load('~/sd_sharpe.rda')
      load('~/weight_test.rda')
    }

  }
  #########################################

  weight_test <- round(weight_test,4)
  weight_Sharpe= weight_test[which(weight_test !=0)]
  weight_Sharpe

  # Weight extract
  Weight_Sharpe_1 <- t(as.data.frame(weight_Sharpe))
  colnames(Weight_Sharpe_1)<-str_replace(colnames(Weight_Sharpe_1),'w.','')
  rownames(Weight_Sharpe_1)<-'Weight'

  print(paste('[6] Weights of the SHARPE Portfolio:'))
  print(Weight_Sharpe_1)
  #weight
  ### Retornos carteira Sharpe todos os ativos
  #RetornoMedioMaxIS = as.matrix(TodosAtivosPredict)%*% maxSR.weight.rp
  RetornoMedioMaxIS = as.matrix(TodosAtivosPredict)%*% weight_test

  ##############################################################################
  ### Carteira Sharpe MF_DFA
  ##############################################################################
  ## Optmization
  #symbols_MFractal = colnames(C_MFractal)
  #init.portf.MF <- portfolio.spec(assets = symbols_MFractal)
  #init.portf.MF <- add.constraint(portfolio = init.portf.MF, type = "full_investment")
  #init.portf.MF <- add.constraint(portfolio = init.portf.MF, type = "long_only")
  #init.portf.MF <- add.objective(portfolio = init.portf.MF, type = "return", name = "mean")
  #init.portf.MF

  #init.portf.MF <- add.constraint(portfolio = init.portf.MF, type = "risk",
  #                               name = "StdDev", multiplier = 0)
  #port1.MF <- add.constraint(portfolio = init.portf.MF,
  #                         type = "diversification", min=0, max=1,
  #                        indexnum=2)
  #port1.MF <- add.constraint(portfolio = init.portf.MF, type = "risk", name = "StdDev")


  #maxSRport.rp.MFractal <- optimize.portfolio(R=C_MFractal,
  #                                           portfolio = port1.MF,
  #                                          optimize_method = "random",
  #                                         search_size = 2000,
  #                                        maxSR=TRUE, trace = TRUE)
  #maxSRport.rp.MFractal

  #maxSR.weight.rp.MFractal <- extractWeights(maxSRport.rp.MFractal)
  #maxSR.weight.rp.MFractal

  #RetornoMedioMaxIS_MFractal = as.matrix(C_MFractal)%*% maxSR.weight.rp.MFractal

  ##################################################################
  all.returns.MF <- as.matrix(C_MFractal)
  save(all.returns.MF, file='~/all.returns.MF.rda')

tryCatch({
  ## set up portfolio with objetive and constraints
  n.assets.MF <- length(colnames(all.returns.MF))
  port.sec.MF <- portfolio.spec(assets = colnames(all.returns.MF))
  port.sec.MF <- add.objective(portfolio = port.sec.MF, type = "risk", name = "StdDev")
  port.sec.MF <- add.objective(portfolio = port.sec.MF, type = "return", name = "mean")
  port.sec.MF <- add.constraint(portfolio = port.sec.MF, type = "full_investiment")
  port.sec.MF <- add.constraint(portfolio = port.sec.MF, type = "box", min = 0, max = 1)

  # map off efficient frontier (for variance risk)
  eff.frontier.MF <- create.EfficientFrontier(R = all.returns.MF, portfolio = port.sec.MF,
                                              n.portfolio = 2000, type = "mean-StdDev")

  # Daily Sharpe ratio
  rf2 <- (1+Rf)^(1/252-1) # Renda Fixa
  sharpe.ratios.MF <- (eff.frontier.MF$frontier[,"mean"]-rf2)/eff.frontier.MF$frontier[,"StdDev"]
  max.sharpe.ratio.MF <- sharpe.ratios.MF[sharpe.ratios.MF==max(sharpe.ratios.MF)]
  optimal.port.name.MF <- names(max.sharpe.ratio.MF)
  optimal.mean.MF <- eff.frontier.MF$frontier[optimal.port.name.MF,"mean"]
  optimal.sd.MF <- eff.frontier.MF$frontier[optimal.port.name.MF,"StdDev"]

  n.trading.days.per.year.MF <- 1

  #print(sprintf("Optimal Sharpe Ratio: %f", max.sharpe.ratio.MF*sqrt(n.trading.days.per.year.MF)))
  #print(sprintf("Optimal E(port return): %f", optimal.mean.MF*sqrt(n.trading.days.per.year.MF)))
  mean_sharpe.MF = optimal.mean.MF*sqrt(n.trading.days.per.year.MF)
  #print(sprintf("Optimal sd(port return): %f", optimal.sd.MF*sqrt(n.trading.days.per.year.MF)))
  sd_sharpe.MF <- optimal.sd.MF*sqrt(n.trading.days.per.year.MF)

  #print("Optimal weights")
  weight_test_MF <- eff.frontier.MF$frontier[optimal.port.name.MF,(1:n.assets.MF)+3]
  weight_test_MF <- round(weight_test_MF,4)
  weight_Sharpe_MF= weight_test_MF[which(weight_test_MF !=0)]

  # Weight extract
  #############################################################################

}, error=function(e){

          pesosCarteira <- function(retornosAtivos, retornoAlvo) {
            ## Argumentos:
            # retornosAtivos - conjunto de dados dos retornos dos ativos
            # retornoAlvo - o retorno-alvo da carteira

            ##  A fun??o solve.QP() do pacote quadprog implementa o m?todo dual de Goldfarb e Idnani (1982, 1983)
            ##  para a solu??o do problema de otimiza??o quadr?tica na forma
            ##  min(-d'b + 1/2 b' Db) com as restri??es A'T b >= b0.

            ## Para detalhes, veja D. Goldfarb and A. Idnani (1983). "A numerically stable dual method for solving strictly convex #quadratic programs". Mathematical Programming, 27, 1-33.

            ## A solu??o aqui s?o os pesos que minimizam o risco para o retorno em 'retornoAlvo'

            if(!require("quadprog")) install.packages("quadprog")
            suppressMessages(suppressWarnings(library(quadprog)))

            nAtivos  <-  ncol(retornosAtivos)
            portfolio <- solve.QP(
              Dmat <- nearPD(as.matrix(cov(retornosAtivos)))$mat,
              #Dmat <- cov(retornosAtivos),                        # matriz D
              dvec <- rep(0, times = nAtivos),                    # vetor  d
              Amat <- t(rbind(retorno = colMeans(retornosAtivos), # matriz A de restri??es
                              orcamento = rep(1, nAtivos),
                              longa = diag(nAtivos))),
              bvec <- c(retorno = retornoAlvo,                    # vetor  b0
                        orcamento = 1,
                        longa = rep(0, times = nAtivos)),
              meq = 2)                                            # as primeiro meq restri??es s?o igualdades

            pesos  <-  portfolio$solution # vetor contendo a solu??o do problema
            pesos
          }



          fronteiraCarteira <- function(retornosAtivos, nPontos = 40) {
            # Quantidade de ativos
            nAtivos <- ncol(retornosAtivos)
            # Retornos-alvo
            mu <- colMeans(retornosAtivos)
            retornoAlvo <- seq(min(mu), max(mu), length = nPontos)
            # Pesos ?timos
            pesos <- rep(0, nAtivos)
            pesos[which.min(mu)] <- 1
            for (i in 2:(nPontos-1)) {
              novosPesos <- pesosCarteira(retornosAtivos, retornoAlvo[i])
              pesos <- rbind(pesos, novosPesos)
            }
            novosPesos <- rep(0, nAtivos)
            novosPesos[which.max(mu)] <- 1
            pesos <- rbind(pesos, novosPesos)
            pesos <- round(pesos, 4)
            colnames(pesos) <- colnames(retornosAtivos)
            rownames(pesos) <- 1:nPontos

            # Valor do retorno
            pesos
          }


          retornosAtivos = C_MFractal


          pesos_front <- fronteiraCarteira(retornosAtivos, nPontos=500)


          Medias_set.returns <- as.matrix(t(apply(all.returns.MF, 2, mean)))
          mu = Medias_set.returns
          retornoAlvos  <-  seq(min(mu), max(mu), length = nrow(pesos_front))

          riscosAlvo  <-  NULL
          for (i in 1:nrow(pesos_front)) {
            novoRiscoAlvo  <-  sqrt(pesos_front[i, ] %*%
                                      cov(retornosAtivos) %*%
                                      pesos_front[i, ])
            riscosAlvo  <-  c(riscosAlvo, novoRiscoAlvo)
          }

          rf=(1+Rf)^(1/252)-1
          S_=tan((retornoAlvos-rf)/riscosAlvo)

          fronteiraEficiente <- data.frame(risco=riscosAlvo, retorno=retornoAlvos, Sharpe = S_)
          sHARPEMAX = which(fronteiraEficiente$Sharpe==max(fronteiraEficiente$Sharpe))

          mean_sharpe=fronteiraEficiente$retorno[sHARPEMAX]
          sd_sharpe=fronteiraEficiente$risco[sHARPEMAX]
          weight_Sharpe_MF = pesos_front[sHARPEMAX,]
          weight_Sharpe_MF= weight_Sharpe_MF[which(weight_Sharpe_MF !=0)]
})

###############################################################################
  if ((length(weight_Sharpe_MF)!=ncol(C_MFractal)) | (class(weight_Sharpe_MF)!='numeric')){
    pesosCarteira <- function(retornosAtivos, retornoAlvo) {
      ## Argumentos:
      # retornosAtivos - conjunto de dados dos retornos dos ativos
      # retornoAlvo - o retorno-alvo da carteira

      ##  A fun??o solve.QP() do pacote quadprog implementa o m?todo dual de Goldfarb e Idnani (1982, 1983)
      ##  para a solu??o do problema de otimiza??o quadr?tica na forma
      ##  min(-d'b + 1/2 b' Db) com as restri??es A'T b >= b0.

      ## Para detalhes, veja D. Goldfarb and A. Idnani (1983). "A numerically stable dual method for solving strictly convex #quadratic programs". Mathematical Programming, 27, 1-33.

      ## A solu??o aqui s?o os pesos que minimizam o risco para o retorno em 'retornoAlvo'

      if(!require("quadprog")) install.packages("quadprog")
      suppressMessages(suppressWarnings(library(quadprog)))

      nAtivos  <-  ncol(retornosAtivos)
      portfolio <- solve.QP(
        Dmat <- nearPD(as.matrix(cov(retornosAtivos)))$mat,
        #Dmat <- cov(retornosAtivos),                        # matriz D
        dvec <- rep(0, times = nAtivos),                    # vetor  d
        Amat <- t(rbind(retorno = colMeans(retornosAtivos), # matriz A de restri??es
                        orcamento = rep(1, nAtivos),
                        longa = diag(nAtivos))),
        bvec <- c(retorno = retornoAlvo,                    # vetor  b0
                  orcamento = 1,
                  longa = rep(0, times = nAtivos)),
        meq = 2)                                            # as primeiro meq restri??es s?o igualdades

      pesos  <-  portfolio$solution # vetor contendo a solu??o do problema
      pesos
    }



    fronteiraCarteira <- function(retornosAtivos, nPontos = 40) {
      # Quantidade de ativos
      nAtivos <- ncol(retornosAtivos)
      # Retornos-alvo
      mu <- colMeans(retornosAtivos)
      retornoAlvo <- seq(min(mu), max(mu), length = nPontos)
      # Pesos ?timos
      pesos <- rep(0, nAtivos)
      pesos[which.min(mu)] <- 1
      for (i in 2:(nPontos-1)) {
        novosPesos <- pesosCarteira(retornosAtivos, retornoAlvo[i])
        pesos <- rbind(pesos, novosPesos)
      }
      novosPesos <- rep(0, nAtivos)
      novosPesos[which.max(mu)] <- 1
      pesos <- rbind(pesos, novosPesos)
      pesos <- round(pesos, 4)
      colnames(pesos) <- colnames(retornosAtivos)
      rownames(pesos) <- 1:nPontos

      # Valor do retorno
      pesos
    }


    retornosAtivos = C_MFractal


    pesos_front <- fronteiraCarteira(retornosAtivos, nPontos=500)


    Medias_set.returns <- as.matrix(t(apply(all.returns.MF, 2, mean)))
    mu = Medias_set.returns
    retornoAlvos  <-  seq(min(mu), max(mu), length = nrow(pesos_front))

    riscosAlvo  <-  NULL
    for (i in 1:nrow(pesos_front)) {
      novoRiscoAlvo  <-  sqrt(pesos_front[i, ] %*%
                                cov(retornosAtivos) %*%
                                pesos_front[i, ])
      riscosAlvo  <-  c(riscosAlvo, novoRiscoAlvo)
    }

    rf=(1+Rf)^(1/252)-1
    S_=tan((retornoAlvos-rf)/riscosAlvo)

    fronteiraEficiente <- data.frame(risco=riscosAlvo, retorno=retornoAlvos, Sharpe = S_)
    sHARPEMAX = which(fronteiraEficiente$Sharpe==max(fronteiraEficiente$Sharpe))

    mean_sharpe=fronteiraEficiente$retorno[sHARPEMAX]
    sd_sharpe=fronteiraEficiente$risco[sHARPEMAX]
    weight_Sharpe_MF = pesos_front[sHARPEMAX,]
    weight_Sharpe_MF= weight_Sharpe_MF[which(weight_Sharpe_MF !=0)]
  }
  ##################################$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$





































  ######################$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$
  Weight_Sharpe_MF <- t(as.data.frame(weight_Sharpe_MF))
  colnames(Weight_Sharpe_MF)<-str_replace(colnames(Weight_Sharpe_MF),'w.','')
  rownames(Weight_Sharpe_MF)<-'Weight'

  print(paste('[7] Weights of the MF_SHARPE Portfolio:'))
  print(Weight_Sharpe_MF)

  ### Retornos carteira Sharpe MF_DFA Multifractal
  if(length(weight_test_MF)==ncol(C_MFractal)){
  RetornoMedioMaxIS_MFractal = as.matrix(C_MFractal)%*% weight_test_MF
  }else{
    RetornoMedioMaxIS_MFractal = as.matrix(C_MFractal)%*% weight_test_MF[1,]
  }
  ################################################################################
  ### Carteira Sharpe RNAt
  ##############################################################################
  ## Optmization
  #symbols_RNAt = colnames(C_Net_T_comparativa)

  #init.portf <- portfolio.spec(assets = symbols_RNAt)
  #init.portf <- add.constraint(portfolio = init.portf, type = "full_investment")
  #init.portf <- add.constraint(portfolio = init.portf, type = "long_only")
  #init.portf <- add.objective(portfolio = init.portf, type = "return", name = "mean")
  #init.portf

  #init.portf <- add.constraint(portfolio = init.portf, type = "risk",
  #                            name = "StdDev", multiplier = 0)
  #port1 <- add.constraint(portfolio = init.portf,
  #                       type = "diversification", min=0, max=1,
  #                      indexnum=2)
  #port1 <- add.constraint(portfolio = init.portf, type = "risk", name = "StdDev")



  #maxSRport.rp.RNAt<- optimize.portfolio(R=C_Net_T_comparativa,
  #                                      portfolio = port1,
  #                                     optimize_method = "random",
  #                                    search_size = 2000,
  #                                   maxSR=TRUE, trace = TRUE)
  #maxSRport.rp.RNAt

  #maxSR.weight.rp.RNAt <- extractWeights(maxSRport.rp.RNAt)

  #RetornoMedioMaxIS_RNAt = as.matrix(C_Net_T_comparativa)%*% maxSR.weight.rp.RNAt

  ################################################################################
  ### Retornos carteira Sharpe RNAt
  all.returns_RNA_t <- as.matrix(C_Net_T_comparativa)

tryCatch({
  ## set up portfolio with objetive and constraints
  n.assets.RNAt <- length(colnames(all.returns_RNA_t))

  port.sec.RNAt <- portfolio.spec(assets = colnames(all.returns_RNA_t))
  port.sec.RNAt <- add.objective(portfolio = port.sec.RNAt, type = "risk", name = "StdDev")
  port.sec.RNAt <- add.objective(portfolio = port.sec.RNAt, type = "return", name = "mean")
  port.sec.RNAt <- add.constraint(portfolio = port.sec.RNAt, type = "full_investiment")
  port.sec.RNAt <- add.constraint(portfolio = port.sec.RNAt, type = "box", min = 0, max = 1)

  # map off efficient frontier (for variance risk)
  eff.frontier_RNA_t <- create.EfficientFrontier(R = all.returns_RNA_t, portfolio = port.sec.RNAt,
                                                 n.portfolio = 2000, type = "mean-StdDev")

  # Daily Sharpe ratio
  rf=(1+Rf)^(1/252)-1
  sharpe.ratios_RNA_t <- (eff.frontier_RNA_t$frontier[,"mean"]-rf)/eff.frontier_RNA_t$frontier[,"StdDev"]
  max.sharpe.ratio_RNA_t <- sharpe.ratios_RNA_t[sharpe.ratios_RNA_t==max(sharpe.ratios_RNA_t)]
  optimal.port.name.RNAt <- names(max.sharpe.ratio_RNA_t)
  optimal.mean.RNAt <- eff.frontier_RNA_t$frontier[optimal.port.name.RNAt,"mean"]
  optimal.sd.RNAt <- eff.frontier_RNA_t$frontier[optimal.port.name.RNAt,"StdDev"]

  n.trading.days.per.year.RNAt <- 1

  #print(sprintf("Optimal Sharpe Ratio: %f", max.sharpe.ratio_RNA_t*sqrt(n.trading.days.per.year.RNAt)))
  #print(sprintf("Optimal E(port return): %f", optimal.mean.RNAt*sqrt(n.trading.days.per.year.RNAt)))
  mean_sharpe_RNA_t = optimal.mean.RNAt*sqrt(n.trading.days.per.year.RNAt)
  #print(sprintf("Optimal sd(port return): %f", optimal.sd.RNAt*sqrt(n.trading.days.per.year.RNAt)))
  sd_sharpe_RNA_t <- optimal.sd.RNAt*sqrt(n.trading.days.per.year.RNAt)
  #print("Optimal weights")
  weight_test_RNAt <- eff.frontier_RNA_t$frontier[optimal.port.name.RNAt,(1:n.assets.RNAt)+3]
  weight_test_RNAt <- round(weight_test_RNAt,4)
  weight_Sharpe_RNA_t= weight_test_RNAt[which(weight_test_RNAt !=0)]
  weight_Sharpe_RNA_t

  ################################################################################
}, error=function(e){

  pesosCarteira <- function(retornosAtivos, retornoAlvo) {
    ## Argumentos:
    # retornosAtivos - conjunto de dados dos retornos dos ativos
    # retornoAlvo - o retorno-alvo da carteira

    ##  A fun??o solve.QP() do pacote quadprog implementa o m?todo dual de Goldfarb e Idnani (1982, 1983)
    ##  para a solu??o do problema de otimiza??o quadr?tica na forma
    ##  min(-d'b + 1/2 b' Db) com as restri??es A'T b >= b0.

    ## Para detalhes, veja D. Goldfarb and A. Idnani (1983). "A numerically stable dual method for solving strictly convex #quadratic programs". Mathematical Programming, 27, 1-33.

    ## A solu??o aqui s?o os pesos que minimizam o risco para o retorno em 'retornoAlvo'

    if(!require("quadprog")) install.packages("quadprog")
    suppressMessages(suppressWarnings(library(quadprog)))

    nAtivos  <-  ncol(retornosAtivos)
    portfolio <- solve.QP(
      Dmat <- nearPD(as.matrix(cov(retornosAtivos)))$mat,
      #Dmat <- cov(retornosAtivos),                        # matriz D
      dvec <- rep(0, times = nAtivos),                    # vetor  d
      Amat <- t(rbind(retorno = colMeans(retornosAtivos), # matriz A de restri??es
                      orcamento = rep(1, nAtivos),
                      longa = diag(nAtivos))),
      bvec <- c(retorno = retornoAlvo,                    # vetor  b0
                orcamento = 1,
                longa = rep(0, times = nAtivos)),
      meq = 2)                                            # as primeiro meq restri??es s?o igualdades

    pesos  <-  portfolio$solution # vetor contendo a solu??o do problema
    pesos
  }



  fronteiraCarteira <- function(retornosAtivos, nPontos = 40) {
    # Quantidade de ativos
    nAtivos <- ncol(retornosAtivos)
    # Retornos-alvo
    mu <- colMeans(retornosAtivos)
    retornoAlvo <- seq(min(mu), max(mu), length = nPontos)
    # Pesos ?timos
    pesos <- rep(0, nAtivos)
    pesos[which.min(mu)] <- 1
    for (i in 2:(nPontos-1)) {
      novosPesos <- pesosCarteira(retornosAtivos, retornoAlvo[i])
      pesos <- rbind(pesos, novosPesos)
    }
    novosPesos <- rep(0, nAtivos)
    novosPesos[which.max(mu)] <- 1
    pesos <- rbind(pesos, novosPesos)
    pesos <- round(pesos, 4)
    colnames(pesos) <- colnames(retornosAtivos)
    rownames(pesos) <- 1:nPontos

    # Valor do retorno
    pesos
  }


  retornosAtivos = C_Net_T_comparativa


  pesos_front <- fronteiraCarteira(retornosAtivos, nPontos=500)


  Medias_set.returns <- as.matrix(t(apply(all.returns_RNA_t, 2, mean)))
  mu = Medias_set.returns
  retornoAlvos  <-  seq(min(mu), max(mu), length = nrow(pesos_front))

  riscosAlvo  <-  NULL
  for (i in 1:nrow(pesos_front)) {
    novoRiscoAlvo  <-  sqrt(pesos_front[i, ] %*%
                              cov(retornosAtivos) %*%
                              pesos_front[i, ])
    riscosAlvo  <-  c(riscosAlvo, novoRiscoAlvo)
  }

  rf=(1+Rf)^(1/252)-1
  S_=tan((retornoAlvos-rf)/riscosAlvo)

  fronteiraEficiente <- data.frame(risco=riscosAlvo, retorno=retornoAlvos, Sharpe = S_)
  sHARPEMAX = which(fronteiraEficiente$Sharpe==max(fronteiraEficiente$Sharpe))

  mean_sharpe=fronteiraEficiente$retorno[sHARPEMAX]
  sd_sharpe=fronteiraEficiente$risco[sHARPEMAX]
  weight_Sharpe_RNA_t= pesos_front[sHARPEMAX,]
  weight_Sharpe_RNA_t= weight_Sharpe_RNA_t[which(weight_Sharpe_RNA_t!=0)]
})

  ################################################################################
  if ((length(weight_Sharpe_RNA_t)!=ncol(C_Net_T_comparativa)) | (class(weight_Sharpe_RNA_t)!='numeric')){
    pesosCarteira <- function(retornosAtivos, retornoAlvo) {
      ## Argumentos:
      # retornosAtivos - conjunto de dados dos retornos dos ativos
      # retornoAlvo - o retorno-alvo da carteira

      ##  A fun??o solve.QP() do pacote quadprog implementa o m?todo dual de Goldfarb e Idnani (1982, 1983)
      ##  para a solu??o do problema de otimiza??o quadr?tica na forma
      ##  min(-d'b + 1/2 b' Db) com as restri??es A'T b >= b0.

      ## Para detalhes, veja D. Goldfarb and A. Idnani (1983). "A numerically stable dual method for solving strictly convex #quadratic programs". Mathematical Programming, 27, 1-33.

      ## A solu??o aqui s?o os pesos que minimizam o risco para o retorno em 'retornoAlvo'

      if(!require("quadprog")) install.packages("quadprog")
      suppressMessages(suppressWarnings(library(quadprog)))

      nAtivos  <-  ncol(retornosAtivos)
      portfolio <- solve.QP(
        Dmat <- nearPD(as.matrix(cov(retornosAtivos)))$mat,
        #Dmat <- cov(retornosAtivos),                        # matriz D
        dvec <- rep(0, times = nAtivos),                    # vetor  d
        Amat <- t(rbind(retorno = colMeans(retornosAtivos), # matriz A de restri??es
                        orcamento = rep(1, nAtivos),
                        longa = diag(nAtivos))),
        bvec <- c(retorno = retornoAlvo,                    # vetor  b0
                  orcamento = 1,
                  longa = rep(0, times = nAtivos)),
        meq = 2)                                            # as primeiro meq restri??es s?o igualdades

      pesos  <-  portfolio$solution # vetor contendo a solu??o do problema
      pesos
    }



    fronteiraCarteira <- function(retornosAtivos, nPontos = 40) {
      # Quantidade de ativos
      nAtivos <- ncol(retornosAtivos)
      # Retornos-alvo
      mu <- colMeans(retornosAtivos)
      retornoAlvo <- seq(min(mu), max(mu), length = nPontos)
      # Pesos ?timos
      pesos <- rep(0, nAtivos)
      pesos[which.min(mu)] <- 1
      for (i in 2:(nPontos-1)) {
        novosPesos <- pesosCarteira(retornosAtivos, retornoAlvo[i])
        pesos <- rbind(pesos, novosPesos)
      }
      novosPesos <- rep(0, nAtivos)
      novosPesos[which.max(mu)] <- 1
      pesos <- rbind(pesos, novosPesos)
      pesos <- round(pesos, 4)
      colnames(pesos) <- colnames(retornosAtivos)
      rownames(pesos) <- 1:nPontos

      # Valor do retorno
      pesos
    }


    retornosAtivos = C_Net_T_comparativa


    pesos_front <- fronteiraCarteira(retornosAtivos, nPontos=500)


    Medias_set.returns <- as.matrix(t(apply(all.returns_RNA_t, 2, mean)))
    mu = Medias_set.returns
    retornoAlvos  <-  seq(min(mu), max(mu), length = nrow(pesos_front))

    riscosAlvo  <-  NULL
    for (i in 1:nrow(pesos_front)) {
      novoRiscoAlvo  <-  sqrt(pesos_front[i, ] %*%
                                cov(retornosAtivos) %*%
                                pesos_front[i, ])
      riscosAlvo  <-  c(riscosAlvo, novoRiscoAlvo)
    }

    rf=(1+Rf)^(1/252)-1
    S_=tan((retornoAlvos-rf)/riscosAlvo)

    fronteiraEficiente <- data.frame(risco=riscosAlvo, retorno=retornoAlvos, Sharpe = S_)
    sHARPEMAX = which(fronteiraEficiente$Sharpe==max(fronteiraEficiente$Sharpe))

    mean_sharpe=fronteiraEficiente$retorno[sHARPEMAX]
    sd_sharpe=fronteiraEficiente$risco[sHARPEMAX]
    weight_Sharpe_RNA_t= pesos_front[sHARPEMAX,]
    weight_Sharpe_RNA_t= weight_Sharpe_RNA_t[which(weight_Sharpe_RNA_t!=0)]

  }

  ######################$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$

  # Weight extract
  Weight_ANNt_Sharpe <- t(as.data.frame(weight_Sharpe_RNA_t))
  colnames(Weight_ANNt_Sharpe)<-str_replace(colnames(Weight_ANNt_Sharpe),'w.','')
  rownames(Weight_ANNt_Sharpe)<-'Weight'
  print(paste('[8] Weights of the ANNt_SHARPE Portfolio:'))
  print(Weight_ANNt_Sharpe)

  if(length(weight_test_RNAt)==ncol(C_Net_T_comparativa)){
    RetornoMedioMaxIS_RNAt = as.matrix(C_Net_T_comparativa)%*% weight_test_RNAt
  }else{
    RetornoMedioMaxIS_RNAt = as.matrix(C_Net_T_comparativa)%*% weight_test_RNAt[1,]
  }

  #####
  #############################################################################





  ##################################$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$$

### ANNt_Prob

  ################################################################################
  if(ANNt_Prob[1]=='Yes' & length(ANNt_Prob)==1){
    ANNt_Prob <- c('Yes', N_Assets, 500, 'Cov', 0.5)
    }

  if (ANNt_Prob[1]=='Yes') {
      Num_Assets= as.numeric(ANNt_Prob[2])
      nPoints= as.numeric(ANNt_Prob[3])
      Lambda1 = as.numeric(ANNt_Prob[5])
      if (length(ANNt_Prob)==6){
      Lambda2 = as.numeric(ANNt_Prob[6])
      }
  # 1. Carregar o pacote para otimização quadrática
  if(!require(quadprog)) install.packages("quadprog")
  library(quadprog)
  library(Matrix)
  library(splines)
  library(ggplot2)
  library(dplyr)

  load('~/Summary_ANNt_Training.rda')
  load('~/Summary_ANNt_Testing.rda')
  load('~/scenario.set.rda')
  # 2. Configurando o problema (Maximizar: Retorno - lambda * Variância)
  # Na notação matricial da solve.QP: min 0.5 * w' Dmat w - dvec' w
  #Dmat <- 2 * lambda * matriz_cov
  #dvec <- retornos
  ########################### Type_ANNt_Prob = Cov #############################
  if (ANNt_Prob[4]=="Cov"){
  if (type_ANNt=="T4"){
    Ativos=rownames(Summary_ANNt_Training)
    P=Summary_ANNt_Training[1:Num_Assets,c(17,1,18)]
    save(P,file='~/P.rda')
  }
  if (type_ANNt=="T8"){
    Ativos=rownames(Summary_ANNt_Testing)
    P=Summary_ANNt_Testing[1:Num_Assets,c(17,1,18)]
    save(P,file='~/P.rda')
  }
  Ativos=Ativos[1:Num_Assets]
  R = as.data.frame(all.returns) %>%
    dplyr::select(which((colnames(all.returns) %in% Ativos)))
  #R=R1[6:which(rownames(R1)=='2022-12-29'),]
  #R=R1[which(rownames(R1)=='2022-12-29'):nrow(R1),]
  #save(R,file='~/R.rda')

################################################################################
## Verificacao de Stringrs diferentes

################################################################################
  Nomes_ordem = rownames(P)
  R=R[,Nomes_ordem]
  #P=1-P
  save(R,file='~/R.rda')

  matriz_quadrada <- matrix(0, nrow = Num_Assets, ncol = Num_Assets-3)

  # 3. Inserir a matriz original nas 3 primeiras linhas da nova matriz
  P2<- cbind(P,matriz_quadrada)
  Dmat <- -as.matrix(P2)
  #######

  Dmat_fixed = Dmat
  #tryCatch({
    Dmat <- 2*Lambda1*nearPD(as.matrix(Dmat_fixed))$mat
  #}, error=function(e){
   # eig <- eigen(Dmat)
    # Substitui autovalores negativos por 1e-8
    #eig$values <- pmax(as.numeric(eig$values), 1e-8)
    #Dmat_fixed <- eig$vectors %*% diag(eig$values) %*% t(eig$vectors)
    #pesos_front <- fronteiraCarteira(retornosAtivos, nPontos=nPoints)
    #################
    #tryCatch({
     # Dmat_sim =forceSymmetric(as.matrix(Dmat_fixed))
      #Dmat <- 2*Lambda*nearPD(Dmat_sim,corr=FALSE, keepDiag=TRUE)$mat

    #})
    ################

  #})

  ##########
  retornoAlvo <- seq(min(mu), max(mu), length = nPoints)

  pesosCarteira <- function(retornosAtivos, retornoAlvo) {

    if(!require("quadprog")) install.packages("quadprog")
    suppressMessages(suppressWarnings(library(quadprog)))

    nAtivos  <-  Num_Assets

    portfolio <- solve.QP(
      Dmat=Dmat,
      #Dmat <- 2*Lambda*nearPD(as.matrix(Dmat_fixed))$mat,
      #Dmat <- cov(retornosAtivos),                        # matriz D
      #dvec <- rep(0, times = nAtivos)/Lambda,                    # vetor  d
      dvec <- colMeans(R),
      Amat <- t(rbind(retorno = colMeans(retornosAtivos), # matriz A de restri??es
                      orcamento = rep(1, nAtivos),
                      longa = diag(nAtivos))),
      bvec <- c(retorno = retornoAlvo,                    # vetor  b0
                orcamento = 1,
                longa = rep(0, times = nAtivos)),
      meq = 2)                                            # as primeiro meq restri??es s?o igualdades

    pesos  <-  portfolio$solution # vetor contendo a solu??o do problema
    pesos
  }
  fronteiraCarteira <- function(retornosAtivos, nPontos = nPoints) {
    # Quantidade de ativos
    nAtivos <- ncol(retornosAtivos)
    # Retornos-alvo
    mu <- colMeans(R)
    retornoAlvo <- seq(min(mu), max(mu), length = nPontos)
    # Pesos ?timos
    pesos <- rep(0, nAtivos)
    pesos[which.min(mu)] <- 1
    for (i in 2:(nPontos-1)) {
      novosPesos <- pesosCarteira(retornosAtivos, retornoAlvo[i])
      pesos <- rbind(pesos, novosPesos)
    }
    novosPesos <- rep(0, nAtivos)
    novosPesos[which.max(mu)] <- 1
    pesos <- rbind(pesos, novosPesos)
    pesos <- round(pesos, 4)
    colnames(pesos) <- colnames(retornosAtivos)
    rownames(pesos) <- 1:nPontos
    # Valor do retorno
    pesos
  }
  retornosAtivos = R
  tryCatch({
  pesos_front <- fronteiraCarteira(retornosAtivos, nPontos=nPoints)
  }, error=function(e){
    eig <- eigen(Dmat)
    # Substitui autovalores negativos por 1e-8
    eig$values <- pmax(as.numeric(eig$values), 1e-8)
    Dmat_fixed <- eig$vectors %*% diag(eig$values) %*% t(eig$vectors)
  pesos_front <- fronteiraCarteira(retornosAtivos, nPontos=nPoints)
#################
  tryCatch({
    Dmat_sim =forceSymmetric(as.matrix(Dmat_fixed))
    Dmat <- 2*Lambda1*nearPD(Dmat_sim,corr=FALSE, keepDiag=TRUE)$mat
    pesos_front <- fronteiraCarteira(retornosAtivos, nPontos=nPoints)
  })
################

  })
  Retornos_Carteiras= as.matrix(pesos_front) %*%colMeans(R)
  Prob_Carteiras=as.matrix(pesos_front) %*%P[,2]

  ANNt_weights_Max_Ret =pesos_front[which.max(Retornos_Carteiras),]
  Prob_ANNt_weights_Max_Ret = P[,2] %*% ANNt_weights_Max_Ret
  Ret_ANNt_weights_Max_Ret = colMeans(R) %*% ANNt_weights_Max_Ret
  ANNt_weights_Max_Ret <- ANNt_weights_Max_Ret[ANNt_weights_Max_Ret>0]
  Weight_ANNt_MAX=as.data.frame(t(as.data.frame(ANNt_weights_Max_Ret)))
  rownames(Weight_ANNt_MAX)='Weight'
  #ANNt_weights_Max_Ret
  print(paste('[9] Weights of the ANNt_Max_Ret Portfolio:'))
  #print(ANNt_weights_Max_Ret)
  print(Weight_ANNt_MAX)

  Nomes_Ret = rownames(as.data.frame(ANNt_weights_Max_Ret))
  R_Asset_Max=as.data.frame(R[,Nomes_Ret])
  Return_ANNt_Max_Ret = as.matrix(R_Asset_Max)%*%as.vector(ANNt_weights_Max_Ret)

  ANNt_weights_Max_Prob =pesos_front[which.max(Prob_Carteiras),]
  Nomes_Prob = rownames(as.data.frame(ANNt_weights_Max_Prob))
  Prob_ANNt_weights_Max_Prob = as.matrix(P[,2]) %*% as.vector(ANNt_weights_Max_Prob)
  Prob_ANNt_Max_Prob = P[Nomes_Prob,2]
  Prob_ANNt_Max_Prob_Portfolio = Prob_ANNt_Max_Prob%*% ANNt_weights_Max_Prob
  Ret_ANNt_weights_Max_Prob = colMeans(R) %*% ANNt_weights_Max_Prob
  ANNt_weights_Max_Prob <- ANNt_weights_Max_Prob[ANNt_weights_Max_Prob>0]
  Nomes_Prob = rownames(as.data.frame(ANNt_weights_Max_Prob))
  Prob_ANNt_Max_Prob = P[Nomes_Prob,2]
  Weight_ANNt_PROB=as.data.frame(t(as.data.frame(ANNt_weights_Max_Prob)))
  rownames(Weight_ANNt_PROB)='Weight'
  print(paste('[10] Weights of the ANNt_Max_Prob Portfolio:'))
  #print(ANNt_weights_Max_Prob)
  print(Weight_ANNt_PROB)

  Asset_Prob = colnames(as.data.frame(Weight_ANNt_PROB))
  #Retornos_Asset_Prob = colMeans(R %>% select(all_of(Asset_Prob)))
  #Retornos_Asset_Prob = R %>% select(all_of(Asset_Prob)) %>% rowMeans(na.rm = TRUE)
  R_Asset_Prob = as.data.frame(R[, Asset_Prob])
  Retornos_Asset_Prob <- colMeans(R_Asset_Prob)
  Prob_Asset_Prob = P[match(Asset_Prob, rownames(P)), 2]
  Prob_Asset_Prob = P[rownames(P) %in% Asset_Prob, 2]
  Points_Prob = cbind(Prob_Asset_Prob,Retornos_Asset_Prob)

  Return_ANNt_Max_Prob =as.matrix(R_Asset_Prob)%*%as.vector(ANNt_weights_Max_Prob)
  mean_R_Asset_Prob=colMeans(R_Asset_Prob)
  sd_R_Asset_Prob=sapply(as.data.frame(R_Asset_Prob), sd, na.rm = TRUE)
  }

  ########################### Type_ANNt_Prob = Cov2 #############################
  if (ANNt_Prob[4]=="Cov2"){
    if (type_ANNt=="T4"){
      Ativos=rownames(Summary_ANNt_Training)
      P=Summary_ANNt_Training[1:Num_Assets,c(17,1,18)]
      save(P,file='~/P.rda')
    }
    if (type_ANNt=="T8"){
      Ativos=rownames(Summary_ANNt_Testing)
      P=Summary_ANNt_Testing[1:Num_Assets,c(17,1,18)]
      save(P,file='~/P.rda')
    }
    Ativos=Ativos[1:Num_Assets]
    R = as.data.frame(all.returns) %>%
      dplyr::select(which((colnames(all.returns) %in% Ativos)))
    #R=R1[6:which(rownames(R1)=='2022-12-29'),]
    #R=R1[which(rownames(R1)=='2022-12-29'):nrow(R1),]
    #save(R,file='~/R.rda')

    ################################################################################
    ## Verificacao de Stringrs diferentes

    ################################################################################
    Nomes_ordem = rownames(P)
    R=R[,Nomes_ordem]
    #P=1-P
    save(R,file='~/R.rda')

    matriz_quadrada <- matrix(0, nrow = Num_Assets, ncol = Num_Assets-3)

    # 3. Inserir a matriz original nas 3 primeiras linhas da nova matriz
    P2<- cbind(P,matriz_quadrada)
    Dmat <- -as.matrix(P2)
    #######

    Dmat_fixed = Dmat
    #tryCatch({
    Dmat <- 2*Lambda1*nearPD(as.matrix(Dmat_fixed))$mat
    #}, error=function(e){
    # eig <- eigen(Dmat)
    # Substitui autovalores negativos por 1e-8
    #eig$values <- pmax(as.numeric(eig$values), 1e-8)
    #Dmat_fixed <- eig$vectors %*% diag(eig$values) %*% t(eig$vectors)
    #pesos_front <- fronteiraCarteira(retornosAtivos, nPontos=nPoints)
    #################
    #tryCatch({
    # Dmat_sim =forceSymmetric(as.matrix(Dmat_fixed))
    #Dmat <- 2*Lambda*nearPD(Dmat_sim,corr=FALSE, keepDiag=TRUE)$mat

    #})
    ################

    #})

    ##########
    retornoAlvo <- seq(min(mu), max(mu), length = nPoints)

    pesosCarteira_Por_Lambda <- function(retornosAtivos, Lambda_Entrada) {

      if(!require("quadprog")) install.packages("quadprog")
      library(quadprog)

      nAtivos <- Num_Assets
      mu <- colMeans(retornosAtivos)

      # 1. Configurando a Função Objetivo usando o Lambda de Entrada
      # Função: Min( 0.5 * x' * Dmat * x - dvec' * x )
      # Que se traduz em: Min( Lambda * Var(x) - Retorno(x) )
      #Dmat <- 2 * Lambda_Entrada * Sigma_ajustada
      Dmat <- 2*Lambda_Entrada*nearPD(as.matrix(Dmat_fixed))$mat
      dvec <- mu   # Importante: dvec precisa ser o vetor de retornos médios puro!

      # 2. Configurando APENAS a restrição de Orçamento e Posição Comprada
      # Tiramos completamente qualquer menção ao retornoAlvo daqui.
      Amat <- t(rbind(orcamento = rep(1, nAtivos),
                      longa = diag(nAtivos)))

      bvec <- c(orcamento = 1,
                longa = rep(0, times = nAtivos))

      # meq = 1 significa que APENAS o orçamento (1ª linha) é uma igualdade absoluta
      meq <- 1

      # 3. Execução da Otimização
      portfolio <- solve.QP(
        Dmat = Dmat,
        dvec = dvec,
        Amat = Amat,
        bvec = bvec,
        meq  = meq
      )

      return(portfolio$solution)
    }

    # Teste com baixíssima aversão ao risco (Vai concentrar tudo na ação de maior retorno) Ex. Lambda=0.000005
    pesos_agressivo <- pesosCarteira_Por_Lambda(R, Lambda_Entrada = Lambda1)

    # Teste com alta aversão ao risco (Vai espalhar os pesos buscando o menor risco)Ex. Lambda=10
    pesos_conservador <- pesosCarteira_Por_Lambda(R, Lambda_Entrada = Lambda2)

      ################


    Retornos_Carteiras= as.matrix(pesos_agressivo) %*%colMeans(R)
    Prob_Carteiras=as.matrix(pesos_agressivo) %*%P[,2]

    ANNt_weights_Max_Ret =round(pesos_agressivo,4)
    Prob_ANNt_weights_Max_Ret = P[ID,1] %*% ANNt_weights_Max_Ret
    Ret_ANNt_weights_Max_Ret = colMeans(R) %*% ANNt_weights_Max_Ret
    ANNt_weights_Max_Ret=t(as.data.frame(ANNt_weights_Max_Ret))
    colnames(ANNt_weights_Max_Ret)=Ativos
    Weight_ANNt_MAX <- ANNt_weights_Max_Ret[, as.logical(ANNt_weights_Max_Ret[1, ] > 0), drop = FALSE]
    rownames(Weight_ANNt_MAX)='Weight'
    #ANNt_weights_Max_Ret
    print(paste('[9] Weights of the ANNt_Max_Ret Portfolio:'))
    #print(ANNt_weights_Max_Ret)
    print(Weight_ANNt_MAX)

    Nomes_Ret = rownames(as.data.frame(ANNt_weights_Max_Ret))
    R_Asset_Max=as.data.frame(R)
    Return_ANNt_Max_Ret = as.matrix(R_Asset_Max)%*%as.vector(ANNt_weights_Max_Ret)

    ANNt_weights_Max_Prob =round(pesos_conservador,4)
    Nomes_Prob = Ativos
    Prob_ANNt_weights_Max_Prob = as.matrix(P[ID,1]) %*% as.vector(ANNt_weights_Max_Prob)
    Prob_ANNt_Max_Prob = P[Nomes_Prob,1]
    Prob_ANNt_Max_Prob_Portfolio = Prob_ANNt_Max_Prob%*% ANNt_weights_Max_Prob
    Ret_ANNt_weights_Max_Prob = colMeans(R) %*% ANNt_weights_Max_Prob
    ANNt_weights_Max_Prob=as.data.frame(ANNt_weights_Max_Prob)
    ANNt_weights_Max_Prob=as.data.frame(t(as.data.frame(ANNt_weights_Max_Prob)))
    colnames(ANNt_weights_Max_Prob)=colnames(R)
    ANNt_weights_Max_Prob <- ANNt_weights_Max_Prob[, as.logical(ANNt_weights_Max_Prob[1, ] > 0), drop = FALSE]
    Nomes_Prob2= colnames(ANNt_weights_Max_Prob)
    Prob_ANNt_Max_Prob = P[Nomes_Prob2,1,drop = FALSE]
    Weight_ANNt_PROB=as.data.frame(ANNt_weights_Max_Prob)
    rownames(Weight_ANNt_PROB)='Weight'
    print(paste('[10] Weights of the ANNt_Max_Prob Portfolio:'))
    #print(ANNt_weights_Max_Prob)
    print(Weight_ANNt_PROB)

    Asset_Prob = colnames(as.data.frame(Weight_ANNt_PROB))
    #Retornos_Asset_Prob = colMeans(R %>% select(all_of(Asset_Prob)))
    #Retornos_Asset_Prob = R %>% select(all_of(Asset_Prob)) %>% rowMeans(na.rm = TRUE)
    R_Asset_Prob = as.data.frame(R[, Asset_Prob])
    Retornos_Asset_Prob <- colMeans(R_Asset_Prob)
    Prob_Asset_Prob = P[match(Asset_Prob, rownames(P)), 1]
    Prob_Asset_Prob = P[rownames(P) %in% Asset_Prob, 1]
    Points_Prob = cbind(Prob_Asset_Prob,Retornos_Asset_Prob)

    Return_ANNt_Max_Prob =as.matrix(R_Asset_Prob)%*%as.vector(t(ANNt_weights_Max_Prob))
    mean_R_Asset_Prob=colMeans(R_Asset_Prob)
    sd_R_Asset_Prob=sapply(as.data.frame(R_Asset_Prob), sd, na.rm = TRUE)
  }



  ########################## Type_ANNt_Prob = "BETA" ##########################
  if (ANNt_Prob[4]=="BETA"){
    if (type_ANNt=="T4"){
      Ativos=rownames(Summary_ANNt_Training)
      P=Summary_ANNt_Training[1:Num_Assets,]
    }
    if (type_ANNt=="T8"){
      Ativos=rownames(Summary_ANNt_Testing)
      P=Summary_ANNt_Testing[1:Num_Assets,]
    }
    #save(R,file='~/R.rda')
    Ativos=Ativos[1:Num_Assets]
    R = as.data.frame(all.returns) %>%
      dplyr::select(which((colnames(all.returns) %in% Ativos)))
    #R=R1[6:which(rownames(R1)=='2022-12-29'),]
    #R=R1[which(rownames(R1)=='2022-12-29'):nrow(R1),]
    Nomes_ordem = rownames(P)
    R=R[,Nomes_ordem]
    save(R,file='~/R.rda')

    # 1. Instalar e carregar pacotes necessários
    if(!require(sn)) install.packages("sn")
    if(!require(ggplot2)) install.packages("ggplot2")

    library(sn)
    library(ggplot2)

    # ---- PASSO 1: DADOS DOS 470 ATIVOS ----
    set.seed(05)
    n_ativos <- as.numeric(ANNt_Prob[2])
    n_cenarios <- as.numeric(ANNt_Prob[3])
    ID = 1:n_ativos
    dados_ativos <- data.frame(
      ID = 1:n_ativos,
      Retorno_Esperado=P[ID,2],
      Prob_T_Media=P[ID,1],
      xi=P[ID,9],
      omega=P[ID,10],
      alpha=P[ID,11],
      nu=P[ID,12],
      Dev_Left=P[ID,15],
      Dev_Right=P[ID,16],
      Prob_Left=P[ID,17],
      Prob_Right=P[ID,18]
    )

    # ---- PASSO 2: GERAÇÃO DA MATRIZ DE CENÁRIOS SKEW-T ----
    # Aqui preservamos integralmente a assimetria e a curtose originais
    matriz_cenarios <- matrix(NA, nrow = n_cenarios, ncol = n_ativos)
    for(i in 1:n_ativos) {
      matriz_cenarios[, i] <- rst(n_cenarios,
                                  xi = dados_ativos$xi[i],
                                  omega = dados_ativos$omega[i],
                                  alpha = dados_ativos$alpha[i],
                                  nu = dados_ativos$nu[i])
    }

    # ---- PASSO 3: OTIMIZAÇÃO POR CENÁRIOS COM RESTRIÇÃO DE ESPARSIDADE ----
    otimizar_fronteira_prob <- function(matriz_ret, ret_esperados, lambda_prob, threshold = 0.005, meta_retorno=0.0025) {
      n <- ncol(matriz_ret)

      objetivo <- function(pesos) {
        pesos[pesos < 0] <- 0
        if(sum(pesos) == 0) pesos <- rep(1/n, n)
        pesos <- pesos / sum(pesos)

        ret_port_cenarios <- matriz_ret %*% pesos

        # Probabilidade de o portfólio superar uma meta mínima (Target bicaudal zero)
        prob_sucesso <- mean(ret_port_cenarios > meta_retorno)

        # Retorno esperado do portfólio
        ret_medio <- sum(pesos * ret_esperados)

        # Minimização: Queremos ALTO retorno e ALTA probabilidade
        # Controlamos a curvatura penalizando o retorno em função do ganho de probabilidade
        return(-ret_medio - lambda_prob * prob_sucesso)
      }

      pesos_iniciais <- rep(1/n, n)
      otim <- optim(pesos_iniciais, objetivo, method = "L-BFGS-B", lower = rep(0, n), upper = rep(1, n))

      pesos_finais <- otim$par
      pesos_finais[pesos_finais < threshold] <- 0 # Esparsidade natural aplicada
      pesos_finais <- pesos_finais / sum(pesos_finais)

      ret_final <- sum(pesos_finais * ret_esperados)
      ret_port_cen <- matriz_ret %*% pesos_finais
      prob_final <- mean(ret_port_cen > 0)

      return(list(pesos = pesos_finais, retorno = ret_final, probabilidade = prob_final, n_ativos = sum(pesos_finais > 0)))
    }

    # ---- PASSO 4: MAPEANDO AS DUAS CARTEIRAS DA FRONTEIRA -BETA---
    # Carteira 1: Máximo Retorno Esperado (Buscando o upside extremo da Skew-t) Ex. Lambda=0.01
    carteira_1 <- otimizar_fronteira_prob(matriz_cenarios, dados_ativos$Retorno_Esperado, lambda_prob = Lambda1)

    # Carteira 2: Máxima Probabilidade de Sucesso (Foco na cauda e consistência bicaudal) Ex.Lambda=0.8
    carteira_2 <- otimizar_fronteira_prob(matriz_cenarios, dados_ativos$Retorno_Esperado, lambda_prob = Lambda2)


    ANNt_weights_Max_Ret =carteira_1$pesos
    Prob_ANNt_weights_Max_Ret = P[ID,1] %*% ANNt_weights_Max_Ret
    Ret_ANNt_weights_Max_Ret = colMeans(R) %*% ANNt_weights_Max_Ret
    ANNt_weights_Max_Ret=t(as.data.frame(ANNt_weights_Max_Ret))
    colnames(ANNt_weights_Max_Ret)=Ativos
    Weight_ANNt_MAX <- ANNt_weights_Max_Ret[, as.logical(ANNt_weights_Max_Ret[1, ] > 0), drop = FALSE]
    rownames(Weight_ANNt_MAX)='Weight'
    #ANNt_weights_Max_Ret
    print(paste('[9] Weights of the ANNt_Max_Ret Portfolio:'))
    #print(ANNt_weights_Max_Ret)
    print(Weight_ANNt_MAX)

    Nomes_Ret = rownames(as.data.frame(ANNt_weights_Max_Ret))
    R_Asset_Max=as.data.frame(R)
    Return_ANNt_Max_Ret = as.matrix(R_Asset_Max)%*%as.vector(ANNt_weights_Max_Ret)

    ANNt_weights_Max_Prob =carteira_2$pesos
    Nomes_Prob = Ativos
    Prob_ANNt_weights_Max_Prob = as.matrix(P[ID,1]) %*% as.vector(ANNt_weights_Max_Prob)
    Prob_ANNt_Max_Prob = P[Nomes_Prob,1]
    Prob_ANNt_Max_Prob_Portfolio = Prob_ANNt_Max_Prob%*% ANNt_weights_Max_Prob
    Ret_ANNt_weights_Max_Prob = colMeans(R) %*% ANNt_weights_Max_Prob
    ANNt_weights_Max_Prob=as.data.frame(ANNt_weights_Max_Prob)
    ANNt_weights_Max_Prob=as.data.frame(t(as.data.frame(ANNt_weights_Max_Prob)))
    colnames(ANNt_weights_Max_Prob)=colnames(R)
    ANNt_weights_Max_Prob <- ANNt_weights_Max_Prob[, as.logical(ANNt_weights_Max_Prob[1, ] > 0), drop = FALSE]
    Nomes_Prob2= colnames(ANNt_weights_Max_Prob)
    Prob_ANNt_Max_Prob = P[Nomes_Prob2,1,drop = FALSE]
    Weight_ANNt_PROB=as.data.frame(ANNt_weights_Max_Prob)
    rownames(Weight_ANNt_PROB)='Weight'
    print(paste('[10] Weights of the ANNt_Max_Prob Portfolio:'))
    #print(ANNt_weights_Max_Prob)
    print(Weight_ANNt_PROB)

    Asset_Prob = colnames(as.data.frame(Weight_ANNt_PROB))
    #Retornos_Asset_Prob = colMeans(R %>% select(all_of(Asset_Prob)))
    #Retornos_Asset_Prob = R %>% select(all_of(Asset_Prob)) %>% rowMeans(na.rm = TRUE)
    R_Asset_Prob = as.data.frame(R[, Asset_Prob])
    Retornos_Asset_Prob <- colMeans(R_Asset_Prob)
    Prob_Asset_Prob = P[match(Asset_Prob, rownames(P)), 1]
    Prob_Asset_Prob = P[rownames(P) %in% Asset_Prob, 1]
    Points_Prob = cbind(Prob_Asset_Prob,Retornos_Asset_Prob)

    Return_ANNt_Max_Prob =as.matrix(R_Asset_Prob)%*%as.vector(t(ANNt_weights_Max_Prob))
    mean_R_Asset_Prob=colMeans(R_Asset_Prob)
    sd_R_Asset_Prob=sapply(as.data.frame(R_Asset_Prob), sd, na.rm = TRUE)



  }
  ########################## Type_ANNt_Prob = "CATS" ##########################
  if (ANNt_Prob[4]=="CATS"){
    if (type_ANNt=="T4"){
      Ativos=rownames(Summary_ANNt_Training)
      P=Summary_ANNt_Training[1:Num_Assets,]
    }
    if (type_ANNt=="T8"){
      Ativos=rownames(Summary_ANNt_Testing)
      P=Summary_ANNt_Testing[1:Num_Assets,]
    }
    save(R,file='~/R.rda')
    Ativos=Ativos[1:Num_Assets]
    R = as.data.frame(all.returns) %>%
      dplyr::select(which((colnames(all.returns) %in% Ativos)))
    #R=R1[6:which(rownames(R1)=='2022-12-29'),]
    #R=R1[which(rownames(R1)=='2022-12-29'):nrow(R1),]
    Nomes_ordem = rownames(P)
    R=R[,Nomes_ordem]
    save(R,file='~/R.rda')

    # 1. Instalar e carregar pacotes necessários
    if(!require(sn)) install.packages("sn")
    if(!require(ggplot2)) install.packages("ggplot2")

    library(sn)
    library(ggplot2)

    # ---- PASSO 1: DADOS DOS 470 ATIVOS ----
    set.seed(05)
    n_ativos <- as.numeric(ANNt_Prob[2])
    n_cenarios <- as.numeric(ANNt_Prob[3])
    ID = 1:n_ativos
    dados_ativos <- data.frame(
      ID = 1:n_ativos,
      Retorno_Esperado=P[ID,2],
      Prob_T_Media=P[ID,1],
      xi=P[ID,9],
      omega=P[ID,10],
      alpha=P[ID,11],
      nu=P[ID,12],
      Dev_Left=P[ID,15],
      Dev_Right=P[ID,16],
      Prob_Left=P[ID,17],
      Prob_Right=P[ID,18]
    )

    # ---- PASSO 2: GERAÇÃO DA MATRIZ DE CENÁRIOS SKEW-T ----
    # Aqui preservamos integralmente a assimetria e a curtose originais
    matriz_cenarios <- matrix(NA, nrow = n_cenarios, ncol = n_ativos)
    for(i in 1:n_ativos) {
      matriz_cenarios[, i] <- rst(n_cenarios,
                                  xi = dados_ativos$xi[i],
                                  omega = dados_ativos$omega[i],
                                  alpha = dados_ativos$alpha[i],
                                  nu = dados_ativos$nu[i])
    }

    # ---- PASSO 3: OTIMIZAÇÃO COM SEMI-VARIÂNCIA, CURTOSE E ESPARSIDADE ----
    otimizar_momentos_superiores <- function(matriz_ret, ret_esperados, lambda_prob, threshold = 0.005) {
      n <- ncol(matriz_ret)

      objetivo <- function(pesos) {
        pesos[pesos < 0] <- 0
        if(sum(pesos) == 0) pesos <- rep(1/n, n)
        pesos <- pesos / sum(pesos)

        # Retornos do portfólio no cenário
        ret_port <- matriz_ret %*% pesos
        mu_p <- mean(ret_port)

        # 1. SEMI-VARIÂNCIA ASSIMÉTRICA
        # Desvios negativos (Downside) vs Desvios positivos (Upside)
        desvios_neg <- ret_port[ret_port < mu_p] - mu_p
        desvios_pos <- ret_port[ret_port > mu_p] - mu_p

        semivar_down <- if(length(desvios_neg) > 0) mean(desvios_neg^2) else 0
        semivar_up   <- if(length(desvios_pos) > 0) mean(desvios_pos^2) else 0

        # Risco ajustado por assimetria: penaliza a cauda de perda e pondera a cauda de ganho
        semivar_assimetrica <- (2.0 * semivar_down) + (0.5 * semivar_up)

        # 2. CURTOSE (Quarto Momento Central - Medida de Caudas Grossas/Eventos Extremos)
        curtose_p <- mean((ret_port - mu_p)^4) / (mean((ret_port - mu_p)^2)^2)

        # 3. PROBABILIDADE DE GANHO E RETORNO
        prob_sucesso <- mean(ret_port > 0)
        ret_medio <- sum(pesos * ret_esperados)

        # Função Objetivo: Minimizar Riscos (Semi-variância + Curtose) e Maximizar Ganhos
        # O lambda_prob pondera a transição na fronteira eficiente
        return(semivar_assimetrica + 0.01 * curtose_p - ret_medio - lambda_prob * prob_sucesso)
      }

      pesos_iniciais <- rep(1/n, n)
      otim <- optim(pesos_iniciais, objetivo, method = "L-BFGS-B", lower = rep(0, n), upper = rep(1, n))

      pesos_finais <- otim$par
      pesos_finais[pesos_finais < threshold] <- 0 # Esparsidade natural LASSO
      pesos_finais <- pesos_finais / sum(pesos_finais)

      # Métricas Finais
      ret_final <- sum(pesos_finais * ret_esperados)
      ret_port_cen <- matriz_ret %*% pesos_finais
      prob_final <- mean(ret_port_cen > 0)

      return(list(pesos = pesos_finais, retorno = ret_final, probabilidade = prob_final, n_ativos = sum(pesos_finais > 0)))
    }

    # ---- PASSO 4: GERAR AS DUAS CARTEIRAS E A FRONTEIRA CONVEXA À DIREITA -CATS---
    # ANNt_MAX -  Máximo Retorno (Aproveitando distorções positivas de assimetria/curtose) Ex. Lambda1=0.01
    carteira_1 <- otimizar_momentos_superiores(matriz_cenarios, dados_ativos$Retorno_Esperado, lambda_prob = Lambda1)
    # ANNt_PROB -  Máxima Probabilidade (Foco na modelagem de cauda e controle de perdas) Lambda2=1.5
    carteira_2 <- otimizar_momentos_superiores(matriz_cenarios, dados_ativos$Retorno_Esperado, lambda_prob = Lambda2)

    ANNt_weights_Max_Ret =carteira_1$pesos
    Prob_ANNt_weights_Max_Ret = P[ID,1] %*% ANNt_weights_Max_Ret
    Ret_ANNt_weights_Max_Ret = colMeans(R) %*% ANNt_weights_Max_Ret
    ANNt_weights_Max_Ret=t(as.data.frame(ANNt_weights_Max_Ret))
    colnames(ANNt_weights_Max_Ret)=Ativos
    Weight_ANNt_MAX <- ANNt_weights_Max_Ret[, as.logical(ANNt_weights_Max_Ret[1, ] > 0), drop = FALSE]
    rownames(Weight_ANNt_MAX)='Weight'
    #ANNt_weights_Max_Ret
    print(paste('[9] Weights of the ANNt_Max_Ret Portfolio:'))
    #print(ANNt_weights_Max_Ret)
    print(Weight_ANNt_MAX)

    Nomes_Ret = colnames(as.data.frame(ANNt_weights_Max_Ret))
    R_Asset_Max=as.data.frame(R)
    Return_ANNt_Max_Ret = as.matrix(R_Asset_Max)%*%as.vector(ANNt_weights_Max_Ret)

    ANNt_weights_Max_Prob =carteira_2$pesos
    Nomes_Prob = Ativos
    Prob_ANNt_weights_Max_Prob = as.matrix(P[ID,1]) %*% as.vector(ANNt_weights_Max_Prob)
    Prob_ANNt_Max_Prob = P[Nomes_Prob,1]
    Prob_ANNt_Max_Prob_Portfolio = Prob_ANNt_Max_Prob%*% ANNt_weights_Max_Prob
    Ret_ANNt_weights_Max_Prob = colMeans(R) %*% ANNt_weights_Max_Prob
    ANNt_weights_Max_Prob=as.data.frame(ANNt_weights_Max_Prob)
    ANNt_weights_Max_Prob=as.data.frame(t(as.data.frame(ANNt_weights_Max_Prob)))
    colnames(ANNt_weights_Max_Prob)=colnames(R)
    ANNt_weights_Max_Prob <- ANNt_weights_Max_Prob[, as.logical(ANNt_weights_Max_Prob[1, ] > 0), drop = FALSE]
    Nomes_Prob2= colnames(ANNt_weights_Max_Prob)
    Prob_ANNt_Max_Prob = P[Nomes_Prob2,1,drop = FALSE]
    Weight_ANNt_PROB=as.data.frame(ANNt_weights_Max_Prob)
    rownames(Weight_ANNt_PROB)='Weight'
    print(paste('[10] Weights of the ANNt_Max_Prob Portfolio:'))
    #print(ANNt_weights_Max_Prob)
    print(Weight_ANNt_PROB)

    Asset_Prob = colnames(as.data.frame(Weight_ANNt_PROB))
    #Retornos_Asset_Prob = colMeans(R %>% select(all_of(Asset_Prob)))
    #Retornos_Asset_Prob = R %>% select(all_of(Asset_Prob)) %>% rowMeans(na.rm = TRUE)
    R_Asset_Prob = as.data.frame(R[, Asset_Prob])
    Retornos_Asset_Prob <- colMeans(R_Asset_Prob)
    Prob_Asset_Prob = P[match(Asset_Prob, rownames(P)), 2]
    Prob_Asset_Prob = P[rownames(P) %in% Asset_Prob, 2]
    Points_Prob = cbind(Prob_Asset_Prob,Retornos_Asset_Prob)

    Return_ANNt_Max_Prob =as.matrix(R_Asset_Prob)%*%as.vector(t(ANNt_weights_Max_Prob))
    mean_R_Asset_Prob=colMeans(R_Asset_Prob)
    sd_R_Asset_Prob=sapply(as.data.frame(R_Asset_Prob), sd, na.rm = TRUE)


  }


  ########################## Type_ANNt_Prob = "DSR" ##########################
  if (ANNt_Prob[4]=="DSR"){
    if (type_ANNt=="T4"){
      Ativos=rownames(Summary_ANNt_Training)
      P=Summary_ANNt_Training[1:Num_Assets,]
    }
    if (type_ANNt=="T8"){
      Ativos=rownames(Summary_ANNt_Testing)
      P=Summary_ANNt_Testing[1:Num_Assets,]
    }
    save(R,file='~/R.rda')
    Ativos=Ativos[1:Num_Assets]
    R = as.data.frame(all.returns) %>%
      dplyr::select(which((colnames(all.returns) %in% Ativos)))
    #R=R1[6:which(rownames(R1)=='2022-12-29'),]
    #R=R1[which(rownames(R1)=='2022-12-29'):nrow(R1),]
    Nomes_ordem = rownames(P)
    R=R[,Nomes_ordem]
    save(R,file='~/R.rda')

    # 1. Instalar e carregar pacotes necessários
    if(!require(sn)) install.packages("sn")
    if(!require(ggplot2)) install.packages("ggplot2")

    library(sn)
    library(ggplot2)

    # ---- PASSO 1: DADOS DOS 470 ATIVOS ----
    set.seed(05)
    n_ativos <- as.numeric(ANNt_Prob[2])
    n_cenarios <- as.numeric(ANNt_Prob[3])
    ID = 1:n_ativos
    dados_ativos <- data.frame(
      ID = 1:n_ativos,
      Retorno_Esperado=P[ID,2],
      Prob_T_Media=P[ID,1],
      xi=P[ID,9],
      omega=P[ID,10],
      alpha=P[ID,11],
      nu=P[ID,12],
      Dev_Left=P[ID,15],
      Dev_Right=P[ID,16],
      Prob_Left=P[ID,17],
      Prob_Right=P[ID,18]
    )

    # ---- PASSO 2: GERAÇÃO DA MATRIZ DE CENÁRIOS SKEW-T ----
    # Aqui preservamos integralmente a assimetria e a curtose originais
    matriz_cenarios <- matrix(NA, nrow = n_cenarios, ncol = n_ativos)
    for(i in 1:n_ativos) {
      matriz_cenarios[, i] <- rst(n_cenarios,
                                  xi = dados_ativos$xi[i],
                                  omega = dados_ativos$omega[i],
                                  alpha = dados_ativos$alpha[i],
                                  nu = dados_ativos$nu[i])
    }


    # ---- PASSO 3: OTIMIZAÇÃO DE SEMI-VARIÂNCIA À ESQUERDA PURA E ESPARSIDADE ----
    otimizar_semivariancia_esquerda <- function(matriz_ret, ret_esperados, lambda_prob, threshold = 0.005) {
      n <- ncol(matriz_ret)

      objetivo <- function(pesos) {
        pesos[pesos < 0] <- 0
        if(sum(pesos) == 0) pesos <- rep(1/n, n)
        pesos <- pesos / sum(pesos)

        # Retornos simulados do portfólio
        ret_port <- matriz_ret %*% pesos
        mu_p <- mean(ret_port)

        # SEMI-VARIÂNCIA À ESQUERDA PURA (Downside Risk)
        # Considera apenas desvios estritamente negativos em relação à média do portfólio
        desvios_neg <- ret_port[ret_port < mu_p] - mu_p
        semivar_down <- if(length(desvios_neg) > 0) mean(desvios_neg^2) else 0

        # Probabilidade de Ganho e Retorno Esperado
        prob_sucesso <- mean(ret_port > 0)
        ret_medio <- sum(pesos * ret_esperados)

        # Função Objetivo: Minimizar a Semi-Variância à Esquerda e Maximizar os retornos/probabilidades
        return(semivar_down - ret_medio - lambda_prob * prob_sucesso)
      }

      pesos_iniciais <- rep(1/n, n)
      otim <- optim(pesos_iniciais, objetivo, method = "L-BFGS-B", lower = rep(0, n), upper = rep(1, n))

      pesos_finais <- otim$par
      pesos_finais[pesos_finais < threshold] <- 0 # Indução da esparsidade natural L1
      pesos_finais <- pesos_finais / sum(pesos_finais)

      # Métricas Finais
      ret_final <- sum(pesos_finais * ret_esperados)
      ret_port_cen <- matriz_ret %*% pesos_finais
      prob_final <- mean(ret_port_cen > 0)

      return(list(pesos = pesos_finais, retorno = ret_final, probabilidade = prob_final, n_ativos = sum(pesos_finais > 0)))
    }

    # ---- PASSO 4: GERAR AS DUAS CARTEIRAS E A FRONTEIRA CONVEXA À DIREITA --DSR--
    # ANNt_MAX - Máximo Retorno (Aceitando maior volatilidade na cauda inferior) Ex. Lambda=0.01
    carteira_1 <- otimizar_semivariancia_esquerda(matriz_cenarios, dados_ativos$Retorno_Esperado, lambda_prob = Lambda1)
    # ANNt_PROB - Máxima Probabilidade (Foco estrito em blindar o Downside da Skew-t) Ex. Lambda=1.2
    carteira_2 <- otimizar_semivariancia_esquerda(matriz_cenarios, dados_ativos$Retorno_Esperado, lambda_prob = Lambda2)

    ANNt_weights_Max_Ret =carteira_1$pesos
    Prob_ANNt_weights_Max_Ret = P[ID,1] %*% ANNt_weights_Max_Ret
    Ret_ANNt_weights_Max_Ret = colMeans(R) %*% ANNt_weights_Max_Ret
    ANNt_weights_Max_Ret=t(as.data.frame(ANNt_weights_Max_Ret))
    colnames(ANNt_weights_Max_Ret)=Ativos
    Weight_ANNt_MAX <- ANNt_weights_Max_Ret[, as.logical(ANNt_weights_Max_Ret[1, ] > 0), drop = FALSE]
    rownames(Weight_ANNt_MAX)='Weight'
    #ANNt_weights_Max_Ret
    print(paste('[9] Weights of the ANNt_Max_Ret Portfolio:'))
    #print(ANNt_weights_Max_Ret)
    print(Weight_ANNt_MAX)

    Nomes_Ret = rownames(as.data.frame(ANNt_weights_Max_Ret))
    R_Asset_Max=as.data.frame(R)
    Return_ANNt_Max_Ret = as.matrix(R_Asset_Max)%*%as.vector(ANNt_weights_Max_Ret)

    ANNt_weights_Max_Prob =carteira_2$pesos
    Nomes_Prob = Ativos
    Prob_ANNt_weights_Max_Prob = as.matrix(P[ID,1]) %*% as.vector(ANNt_weights_Max_Prob)
    Prob_ANNt_Max_Prob = P[Nomes_Prob,1]
    Prob_ANNt_Max_Prob_Portfolio = Prob_ANNt_Max_Prob%*% ANNt_weights_Max_Prob
    Ret_ANNt_weights_Max_Prob = colMeans(R) %*% ANNt_weights_Max_Prob
    ANNt_weights_Max_Prob=as.data.frame(ANNt_weights_Max_Prob)
    ANNt_weights_Max_Prob=as.data.frame(t(as.data.frame(ANNt_weights_Max_Prob)))
    colnames(ANNt_weights_Max_Prob)=colnames(R)
    ANNt_weights_Max_Prob <- ANNt_weights_Max_Prob[, as.logical(ANNt_weights_Max_Prob[1, ] > 0), drop = FALSE]
    Nomes_Prob2= colnames(ANNt_weights_Max_Prob)
    Prob_ANNt_Max_Prob = P[Nomes_Prob2,1,drop = FALSE]
    Weight_ANNt_PROB=as.data.frame(ANNt_weights_Max_Prob)
    rownames(Weight_ANNt_PROB)='Weight'
    print(paste('[10] Weights of the ANNt_Max_Prob Portfolio:'))
    #print(ANNt_weights_Max_Prob)
    print(Weight_ANNt_PROB)

    Asset_Prob = colnames(as.data.frame(Weight_ANNt_PROB))
    #Retornos_Asset_Prob = colMeans(R %>% select(all_of(Asset_Prob)))
    #Retornos_Asset_Prob = R %>% select(all_of(Asset_Prob)) %>% rowMeans(na.rm = TRUE)
    R_Asset_Prob = as.data.frame(R[, Asset_Prob])
    Retornos_Asset_Prob <- colMeans(R_Asset_Prob)
    Prob_Asset_Prob = P[match(Asset_Prob, rownames(P)), 2]
    Prob_Asset_Prob = P[rownames(P) %in% Asset_Prob, 2]
    Points_Prob = cbind(Prob_Asset_Prob,Retornos_Asset_Prob)

    Return_ANNt_Max_Prob =as.matrix(R_Asset_Prob)%*%as.vector(t(ANNt_weights_Max_Prob))
    mean_R_Asset_Prob=colMeans(R_Asset_Prob)
    sd_R_Asset_Prob=sapply(as.data.frame(R_Asset_Prob), sd, na.rm = TRUE)

  }
  ########################## Type_ANNt_Prob = "Omega" ##########################
    if (ANNt_Prob[4]=="Omega"){
      if (type_ANNt=="T4"){
        Ativos=rownames(Summary_ANNt_Training)
        P=Summary_ANNt_Training[1:Num_Assets,]
      }
      if (type_ANNt=="T8"){
        Ativos=rownames(Summary_ANNt_Testing)
        P=Summary_ANNt_Testing[1:Num_Assets,]
      }
      save(R,file='~/R.rda')
      Ativos=Ativos[1:Num_Assets]
      R = as.data.frame(all.returns) %>%
        dplyr::select(which((colnames(all.returns) %in% Ativos)))
      #R=R1[6:which(rownames(R1)=='2022-12-29'),]
      #R=R1[which(rownames(R1)=='2022-12-29'):nrow(R1),]
      Nomes_ordem = rownames(P)
      R=R[,Nomes_ordem]
      save(R,file='~/R.rda')

      # 1. Instalar e carregar pacotes necessários
      if(!require(sn)) install.packages("sn")
      if(!require(ggplot2)) install.packages("ggplot2")

      library(sn)
      library(ggplot2)

      # ---- PASSO 1: DADOS DOS 470 ATIVOS ----
      set.seed(05)
      n_ativos <- as.numeric(ANNt_Prob[2])
      n_cenarios <- as.numeric(ANNt_Prob[3])
      ID = 1:n_ativos
      dados_ativos <- data.frame(
        ID = 1:n_ativos,
        Retorno_Esperado=P[ID,2],
        Prob_T_Media=P[ID,1],
        xi=P[ID,9],
        omega=P[ID,10],
        alpha=P[ID,11],
        nu=P[ID,12],
        Dev_Left=P[ID,15],
        Dev_Right=P[ID,16],
        Prob_Left=P[ID,17],
        Prob_Right=P[ID,18]
      )

      # ---- PASSO 2: GERAÇÃO DA MATRIZ DE CENÁRIOS SKEW-T ----
      # Aqui preservamos integralmente a assimetria e a curtose originais
      matriz_cenarios <- matrix(NA, nrow = n_cenarios, ncol = n_ativos)
      for(i in 1:n_ativos) {
        matriz_cenarios[, i] <- rst(n_cenarios,
                                    xi = dados_ativos$xi[i],
                                    omega = dados_ativos$omega[i],
                                    alpha = dados_ativos$alpha[i],
                                    nu = dados_ativos$nu[i])
      }


      # ---- PASSO 3: FUNÇÃO OBJETIVO - MAXIMIZAÇÃO DE ÔMEGA COM ESPARSIDADE LASSO ----
      otimizar_omega_lasso <- function(matriz_ret, ret_esperados, lambda_retorno, threshold = 0.005) {
        n <- ncol(matriz_ret)
        tau <- 0.01  # Retorno mínimo aceitável (Target)

        objetivo <- function(pesos) {
          # Restrição de Não-Negatividade (w >= 0)
          pesos[pesos < 0] <- 0
          if(sum(pesos) == 0) pesos <- rep(1/n, n)
          pesos <- pesos / sum(pesos) # Restrição de Capital (Soma pesos = 1)

          # Retornos simulados da carteira neste cenário
          ret_port_cenarios <- matriz_ret %*% pesos

          # Cálculo do Upside (Ganhos acima de tau) e Downside (Perdas abaixo de tau)
          upside <- mean(pmax(ret_port_cenarios - tau, 0))
          downside <- mean(pmax(tau - ret_port_cenarios, 0))

          # Evitar divisão por zero na cauda
          if(downside == 0) downside <- 1e-6

          # Razão Ômega
          omega_ratio <- upside / downside

          # Retorno Esperado da Carteira
          ret_medio <- sum(pesos * ret_esperados)

          # Minimizamos o inverso de Omega menos o prêmio por retorno (controlado por lambda)
          return(-omega_ratio - lambda_retorno * ret_medio)
        }

        pesos_iniciais <- rep(1/n, n)
        otim <- optim(pesos_iniciais, objetivo, method = "L-BFGS-B", lower = rep(0, n), upper = rep(1, n))

        pesos_finais <- otim$par
        pesos_finais[pesos_finais < threshold] <- 0 # Esparsidade natural aplicada aqui
        pesos_finais <- pesos_finais / sum(pesos_finais)

        # Métricas Finais
        ret_final <- sum(pesos_finais * ret_esperados)
        ret_port_cen <- matriz_ret %*% pesos_finais

        # Medida global de risco bicaudal (Volatilidade total integrada da Skew-t)
        risco_final <- sd(ret_port_cen)

        return(list(pesos = pesos_finais, retorno = ret_final, risco = risco_final, n_ativos = sum(pesos_finais > 0)))
      }


      # ---- PASSO 4: GERAR AS DUAS CARTEIRAS E A FRONTEIRA CONVEXA À DIREITA ----
      # ANNt_MAX - Maximização de Ganho de Cauda Direita Exponencial Ex. Lambda=4.5
      carteira_1 <- otimizar_omega_lasso(matriz_cenarios, dados_ativos$Retorno_Esperado, lambda_retorno = Lambda2)
      # ANNt_PROB - Maximização Pura do Balanço de Cauda (Ômega sem viés de ganho extremo) Ex. Lambda=0.1
      carteira_2 <- otimizar_omega_lasso(matriz_cenarios, dados_ativos$Retorno_Esperado, lambda_retorno = Lambda1)

      ANNt_weights_Max_Ret =carteira_1$pesos
      Prob_ANNt_weights_Max_Ret = P[ID,1] %*% ANNt_weights_Max_Ret
      Ret_ANNt_weights_Max_Ret = colMeans(R) %*% ANNt_weights_Max_Ret
      ANNt_weights_Max_Ret=t(as.data.frame(ANNt_weights_Max_Ret))
      colnames(ANNt_weights_Max_Ret)=Ativos
      Weight_ANNt_MAX <- ANNt_weights_Max_Ret[, as.logical(ANNt_weights_Max_Ret[1, ] > 0), drop = FALSE]
      rownames(Weight_ANNt_MAX)='Weight'
      #ANNt_weights_Max_Ret
      print(paste('[9] Weights of the ANNt_Max_Ret Portfolio:'))
      #print(ANNt_weights_Max_Ret)
      print(Weight_ANNt_MAX)

      Nomes_Ret = rownames(as.data.frame(ANNt_weights_Max_Ret))
      R_Asset_Max=as.data.frame(R)
      Return_ANNt_Max_Ret = as.matrix(R_Asset_Max)%*%as.vector(ANNt_weights_Max_Ret)

      ANNt_weights_Max_Prob =carteira_2$pesos
      Nomes_Prob = Ativos
      Prob_ANNt_weights_Max_Prob = as.matrix(P[ID,1]) %*% as.vector(ANNt_weights_Max_Prob)
      Prob_ANNt_Max_Prob = P[Nomes_Prob,1]
      Prob_ANNt_Max_Prob_Portfolio = Prob_ANNt_Max_Prob%*% ANNt_weights_Max_Prob
      Ret_ANNt_weights_Max_Prob = colMeans(R) %*% ANNt_weights_Max_Prob
      ANNt_weights_Max_Prob=as.data.frame(ANNt_weights_Max_Prob)
      ANNt_weights_Max_Prob=as.data.frame(t(as.data.frame(ANNt_weights_Max_Prob)))
      colnames(ANNt_weights_Max_Prob)=colnames(R)
      ANNt_weights_Max_Prob <- ANNt_weights_Max_Prob[, as.logical(ANNt_weights_Max_Prob[1, ] > 0), drop = FALSE]
      Nomes_Prob2= colnames(ANNt_weights_Max_Prob)
      Prob_ANNt_Max_Prob = P[Nomes_Prob2,1,drop = FALSE]
      Weight_ANNt_PROB=as.data.frame(ANNt_weights_Max_Prob)
      rownames(Weight_ANNt_PROB)='Weight'
      print(paste('[10] Weights of the ANNt_Max_Prob Portfolio:'))
      #print(ANNt_weights_Max_Prob)
      print(Weight_ANNt_PROB)

      Asset_Prob = colnames(as.data.frame(Weight_ANNt_PROB))
      #Retornos_Asset_Prob = colMeans(R %>% select(all_of(Asset_Prob)))
      #Retornos_Asset_Prob = R %>% select(all_of(Asset_Prob)) %>% rowMeans(na.rm = TRUE)
      R_Asset_Prob = as.data.frame(R[, Asset_Prob])
      Retornos_Asset_Prob <- colMeans(R_Asset_Prob)
      Prob_Asset_Prob = P[match(Asset_Prob, rownames(P)), 2]
      Prob_Asset_Prob = P[rownames(P) %in% Asset_Prob, 2]
      Points_Prob = cbind(Prob_Asset_Prob,Retornos_Asset_Prob)

      Return_ANNt_Max_Prob =as.matrix(R_Asset_Prob)%*%as.vector(t(ANNt_weights_Max_Prob))
      mean_R_Asset_Prob=colMeans(R_Asset_Prob)
      sd_R_Asset_Prob=sapply(as.data.frame(R_Asset_Prob), sd, na.rm = TRUE)


  }
  ########################## Type_ANNt_Prob = "VaR" ##########################
  if (ANNt_Prob[4]=="VaR"){
      if (type_ANNt=="T4"){
        Ativos=rownames(Summary_ANNt_Training)
        P=Summary_ANNt_Training[1:Num_Assets,]
      }
      if (type_ANNt=="T8"){
        Ativos=rownames(Summary_ANNt_Testing)
        P=Summary_ANNt_Testing[1:Num_Assets,]
      }
      save(R,file='~/R.rda')
      Ativos=Ativos[1:Num_Assets]
      R = as.data.frame(all.returns) %>%
        dplyr::select(which((colnames(all.returns) %in% Ativos)))
      #R=R1[6:which(rownames(R1)=='2022-12-29'),]
      #R=R1[which(rownames(R1)=='2022-12-29'):nrow(R1),]
      Nomes_ordem = rownames(P)
      R=R[,Nomes_ordem]
      save(R,file='~/R.rda')

      # 1. Instalar e carregar pacotes necessários
      if(!require(sn)) install.packages("sn")
      if(!require(ggplot2)) install.packages("ggplot2")

      library(sn)
      library(ggplot2)

      # ---- PASSO 1: DADOS DOS 470 ATIVOS ----
      set.seed(05)
      n_ativos <- as.numeric(ANNt_Prob[2])
      n_cenarios <- as.numeric(ANNt_Prob[3])
      ID = 1:n_ativos
      dados_ativos <- data.frame(
        ID = 1:n_ativos,
        Retorno_Esperado=P[ID,2],
        Prob_T_Media=P[ID,1],
        xi=P[ID,9],
        omega=P[ID,10],
        alpha=P[ID,11],
        nu=P[ID,12],
        Dev_Left=P[ID,15],
        Dev_Right=P[ID,16],
        Prob_Left=P[ID,17],
        Prob_Right=P[ID,18]
      )

      # ---- PASSO 2: GERAÇÃO DA MATRIZ DE CENÁRIOS SKEW-T ----
      # Aqui preservamos integralmente a assimetria e a curtose originais
      matriz_cenarios <- matrix(NA, nrow = n_cenarios, ncol = n_ativos)
      for(i in 1:n_ativos) {
        matriz_cenarios[, i] <- rst(n_cenarios,
                                    xi = dados_ativos$xi[i],
                                    omega = dados_ativos$omega[i],
                                    alpha = dados_ativos$alpha[i],
                                    nu = dados_ativos$nu[i])
      }

    # ---- PASSO 3: OTIMIZAÇÃO BASEADA EM VALUE AT RISK (VaR) ----
        otimizar_mean_var_portfolio <- function(matriz_ret, ret_esperados, lambda, confianca = 0.95, threshold = 0.005) {
          n <- ncol(matriz_ret)

          objetivo <- function(pesos) {
            # Restrições de caixa: não-negatividade
            pesos[pesos < 0] <- 0
            if(sum(pesos) == 0) pesos <- rep(1/n, n)
            pesos <- pesos / sum(pesos) # Soma = 1

            # Retornos simulados do portfólio nos cenários
            ret_port_cenarios <- matriz_ret %*% pesos

            # Cálculo do Value at Risk (VaR): O quantil negativo da distribuição empírica Skew-t
            # O VaR representa a perda (valor positivo) que não deve ser superada com 95% de confiança
            var_portfolio <- -quantile(ret_port_cenarios, probs = 1 - confianca)

            # Retorno esperado do portfólio
            ret_medio <- sum(pesos * ret_esperados)

            # Função Objetivo: Minimizar o VaR e Maximizar o Retorno Esperado
            return(var_portfolio - lambda * ret_medio)
          }

          pesos_iniciais <- rep(1/n, n)
          otim <- optim(pesos_iniciais, objetivo, method = "L-BFGS-B", lower = rep(0, n), upper = rep(1, n))

          # Aplicação da esparsidade natural (Filtro LASSO-like por threshold)
          pesos_finais <- otim$par
          pesos_finais[pesos_finais < threshold] <- 0
          pesos_finais <- pesos_finais / sum(pesos_finais)

          # Estatísticas finais da carteira otimizada
          ret_final <- sum(pesos_finais * ret_esperados)
          ret_port_cen <- matriz_ret %*% pesos_finais
          var_final <- -quantile(ret_port_cen, probs = 1 - confianca)

          return(list(pesos = pesos_finais, retorno = ret_final, risco_var = as.numeric(var_final), n_ativos = sum(pesos_finais > 0)))
        }
        # ---- PASSO 4: GERAR AS DUAS CARTEIRAS E A FRONTEIRA CONVEXA À DIREITA ----
        # ANNt_MAX - Agressiva, Maximizacao do retorno sob restricao do VaR Ex. Lambda=2.5
        carteira_1 <- otimizar_mean_var_portfolio(matriz_cenarios, dados_ativos$Retorno_Esperado, lambda = Lambda2)
        # ANNt_PROB - Foco estrito em Segurança / Minimização do Limiar de Perda (VaR) Ex. Lambda=0.05
        carteira_2 <- otimizar_mean_var_portfolio(matriz_cenarios, dados_ativos$Retorno_Esperado, lambda = Lambda1)

        ANNt_weights_Max_Ret =carteira_1$pesos
        Prob_ANNt_weights_Max_Ret = P[ID,1] %*% ANNt_weights_Max_Ret
        Ret_ANNt_weights_Max_Ret = colMeans(R) %*% ANNt_weights_Max_Ret
        ANNt_weights_Max_Ret=t(as.data.frame(ANNt_weights_Max_Ret))
        colnames(ANNt_weights_Max_Ret)=Ativos
        Weight_ANNt_MAX <- ANNt_weights_Max_Ret[, as.logical(ANNt_weights_Max_Ret[1, ] > 0), drop = FALSE]
        rownames(Weight_ANNt_MAX)='Weight'
        #ANNt_weights_Max_Ret
        print(paste('[9] Weights of the ANNt_Max_Ret Portfolio:'))
        #print(ANNt_weights_Max_Ret)
        print(Weight_ANNt_MAX)

        Nomes_Ret = rownames(as.data.frame(ANNt_weights_Max_Ret))
        R_Asset_Max=as.data.frame(R)
        Return_ANNt_Max_Ret = as.matrix(R_Asset_Max)%*%as.vector(ANNt_weights_Max_Ret)

        ANNt_weights_Max_Prob =carteira_2$pesos
        Nomes_Prob = Ativos
        Prob_ANNt_weights_Max_Prob = as.matrix(P[ID,1]) %*% as.vector(ANNt_weights_Max_Prob)
        Prob_ANNt_Max_Prob = P[Nomes_Prob,1]
        Prob_ANNt_Max_Prob_Portfolio = Prob_ANNt_Max_Prob%*% ANNt_weights_Max_Prob
        Ret_ANNt_weights_Max_Prob = colMeans(R) %*% ANNt_weights_Max_Prob
        ANNt_weights_Max_Prob=as.data.frame(ANNt_weights_Max_Prob)
        ANNt_weights_Max_Prob=as.data.frame(t(as.data.frame(ANNt_weights_Max_Prob)))
        colnames(ANNt_weights_Max_Prob)=colnames(R)
        ANNt_weights_Max_Prob <- ANNt_weights_Max_Prob[, as.logical(ANNt_weights_Max_Prob[1, ] > 0), drop = FALSE]
        Nomes_Prob2= colnames(ANNt_weights_Max_Prob)
        Prob_ANNt_Max_Prob = P[Nomes_Prob2,1,drop = FALSE]
        Weight_ANNt_PROB=as.data.frame(ANNt_weights_Max_Prob)
        rownames(Weight_ANNt_PROB)='Weight'
        print(paste('[10] Weights of the ANNt_Max_Prob Portfolio:'))
        #print(ANNt_weights_Max_Prob)
        print(Weight_ANNt_PROB)

        Asset_Prob = colnames(as.data.frame(Weight_ANNt_PROB))
        #Retornos_Asset_Prob = colMeans(R %>% select(all_of(Asset_Prob)))
        #Retornos_Asset_Prob = R %>% select(all_of(Asset_Prob)) %>% rowMeans(na.rm = TRUE)
        R_Asset_Prob = as.data.frame(R[, Asset_Prob])
        Retornos_Asset_Prob <- colMeans(R_Asset_Prob)
        Prob_Asset_Prob = P[match(Asset_Prob, rownames(P)), 2]
        Prob_Asset_Prob = P[rownames(P) %in% Asset_Prob, 2]
        Points_Prob = cbind(Prob_Asset_Prob,Retornos_Asset_Prob)

        Return_ANNt_Max_Prob =as.matrix(R_Asset_Prob)%*%as.vector(t(ANNt_weights_Max_Prob))
        mean_R_Asset_Prob=colMeans(R_Asset_Prob)
        sd_R_Asset_Prob=sapply(as.data.frame(R_Asset_Prob), sd, na.rm = TRUE)

      }



  }
  ############################################################################



































  # Geração da Matriz de comparação dos Retornos
  scenario.set=as.data.frame(scenario.set)
  RM <- colnames(scenario.set[1])
  Comparativo_RETORNOS = matrix(nrow=nrow(C_MFractal), ncol=9)
  #Comparativo_RETORNOS[,6] = RetornoMedioMean_Variance_Mkv
  colnames(Comparativo_RETORNOS)= c(RM,"MARKOWITZ", "SHARPE", "MF_EQ", "MF_MKW", "MF_SHARPE",
                                    "ANNt_EQ", "ANNt_MKW", "ANNt_SHARPE")

  if (ANNt_Prob[1]=='Yes'){
  Comparativo_RETORNOS = matrix(nrow=nrow(C_MFractal), ncol=11)
  colnames(Comparativo_RETORNOS)= c(RM,"MARKOWITZ", "SHARPE", "MF_EQ", "MF_MKW", "MF_SHARPE",
                                      "ANNt_EQ", "ANNt_MKW", "ANNt_SHARPE",
                                      'ANNt_MAX','ANNt_PROB')
  Comparativo_RETORNOS[,10] = Return_ANNt_Max_Ret
  Comparativo_RETORNOS[,11] = Return_ANNt_Max_Prob
  }
  Comparativo_RETORNOS[,1] = PosCovidSP500
  Comparativo_RETORNOS[,2] = RetornoMedioMArkovitz
  Comparativo_RETORNOS[,3] = RetornoMedioMaxIS
  Comparativo_RETORNOS[,4] = Ret_C_MFractal_EQ
  Comparativo_RETORNOS[,5] = Ret_C_MFractal
  Comparativo_RETORNOS[,6] = RetornoMedioMaxIS_MFractal
  Comparativo_RETORNOS[,7] = Media_C_Net_T_Comparativa
  Comparativo_RETORNOS[,8] = Ret_Medio_RNA_T_Mkv
  Comparativo_RETORNOS[,9] = RetornoMedioMaxIS_RNAt


  rownames(Comparativo_RETORNOS) = rownames(PosCovidSP500)
  Datas_Comparativo_RETORNOS = rownames(as.data.frame(Comparativo_RETORNOS))
  Comparativos_RETORNOS_Df = mutate(as.data.frame(Datas_Comparativo_RETORNOS),
                                    as.data.frame(Comparativo_RETORNOS))
  View(Comparativo_RETORNOS)
  save(Comparativo_RETORNOS,file='~/Comparativo_RETORNOS.rda')
  write_xlsx(Comparativos_RETORNOS_Df, "~/Portfolio_Returns.xlsx")

  options(warn=-1)
  #
  # Geração da Matriz de comparação dos Retornos Acumulados
  Comparativo = matrix(nrow=length(Ret_C_MFractal), ncol=9)
  colnames(Comparativo)= c(RM,"MARKOWITZ", "SHARPE", "MF_EQ", "MF_MKW", "MF_SHARPE",
                           "ANNt_EQ", "ANNt_MKW", "ANNt_SHARPE")
  if (ANNt_Prob[1]=='Yes'){
    Comparativo = matrix(nrow=length(Ret_C_MFractal), ncol=11)
    colnames(Comparativo)= c(RM,"MARKOWITZ", "SHARPE", "MF_EQ", "MF_MKW", "MF_SHARPE",
                             "ANNt_EQ", "ANNt_MKW", "ANNt_SHARPE", 'ANNt_MAX',
                             'ANNt_PROB')
    Comparativo[1,10] = Return_ANNt_Max_Ret [1,]
    Comparativo[1,11] = Return_ANNt_Max_Prob[1,]

      for(i in 2:length(PosCovidSP500)) {
        Comparativo[i,10] = (as.matrix(Comparativo[i-1,10])+1)*
          (as.matrix(Return_ANNt_Max_Ret[i,])+1)-1
        Comparativo[i,11] = (as.matrix(Comparativo[i-1,11])+1)*
          (as.matrix(Return_ANNt_Max_Prob[i,])+1)-1
      }

  }

  Comparativo[1,1] = PosCovidSP500[1,]
  Comparativo[1,2] = RetornoMedioMArkovitz[1,]
  Comparativo[1,3] = RetornoMedioMaxIS[1,]
  Comparativo[1,4] = Ret_C_MFractal_EQ[1,]
  Comparativo[1,5] = Ret_C_MFractal[1,]
  Comparativo[1,6] = RetornoMedioMaxIS_MFractal[1,]
  Comparativo[1,7] = Media_C_Net_T_Comparativa[1,]
  Comparativo[1,8] = Ret_Medio_RNA_T_Mkv [1,]
  Comparativo[1,9] = RetornoMedioMaxIS_RNAt[1,]


  for(i in 2:length(PosCovidSP500)) {
    Comparativo[i,1] = (Comparativo[i-1,1]+1)*(PosCovidSP500[i,]+1)-1
    Comparativo[i,2] = (as.matrix(Comparativo[i-1,2])+1)*
      (as.matrix(RetornoMedioMArkovitz[i,])+1)-1
    Comparativo[i,3] = (as.matrix(Comparativo[i-1,3])+1)*
      (as.matrix(RetornoMedioMaxIS[i,])+1)-1
    Comparativo[i,4] = (as.matrix(Comparativo[i-1,4])+1)*
      (as.matrix(Ret_C_MFractal_EQ[i,])+1)-1
    Comparativo[i,5] = (as.matrix(Comparativo[i-1,5])+1)*
      (as.matrix(Ret_C_MFractal[i,])+1)-1
    Comparativo[i,6] = (as.matrix(Comparativo[i-1,6])+1)*
      (as.matrix(RetornoMedioMaxIS_MFractal[i,])+1)-1
    Comparativo[i,7] = (as.matrix(Comparativo[i-1,7])+1)*
      (as.matrix(Media_C_Net_T_Comparativa[i,])+1)-1
    Comparativo[i,8] = (as.matrix(Comparativo[i-1,8])+1)*
      (as.matrix(Ret_Medio_RNA_T_Mkv[i,])+1)-1
    Comparativo[i,9] = (as.matrix(Comparativo[i-1,9])+1)*
      (as.matrix(RetornoMedioMaxIS_RNAt[i,])+1)-1

  }


  rownames(Comparativo) = rownames(as.data.frame(PosCovidSP500))

  save(Comparativo,file='~/Comparativo.rda')
  save(Rf,file='~/Rf.rda')

  Comparativo_Df = mutate(as.data.frame(Datas_Comparativo_RETORNOS),
                          as.data.frame(Comparativo))
  write_xlsx(as.data.frame(Comparativo_Df), "~/Cumulative_Portfolio_Retuns.xlsx")

  #### Matrix of weights
  Weights_All <- matrix(ncol=60, nrow=22)
  if (ANNt_Prob[1]=='Yes'){
    Weights_All <- matrix(ncol=60, nrow=26)
  }
  Weights_All <- as.data.frame((Weights_All))
  Weights_All [1,1] <- 'PORTFOLIOS'
  Weights_All [1,2] <- 'Initial_Date_ Generate'
  Weights_All [1,3] <- Initial_Date_Testing
  Weights_All [1,4] <- 'Final_Date_Generate'
  Weights_All [1,3] <- Final_Date_Testing
  Weights_All [1,2] <- 'ASSETS'
  Weights_All [2,1] <- 'MARKOWITZ'
  for(k in (1:ncol(Pesos_C_Markov2))){
    Weights_All[2,k+1]=data.frame(colnames(Pesos_C_Markov2))[k,]
    Weights_All[3,k+1]=round(data.frame(Pesos_C_Markov2)[k],2)
  }
  Weights_All [4,1] <- 'MF_EQ'
  for(k in (1:ncol(Pesos_MFractal_2))){
    Weights_All[4,k+1]=data.frame(colnames(Pesos_MFractal_2))[k,]
    Weights_All[5,k+1]=round(data.frame(Pesos_MFractal_2)[k],2)
  }
  Weights_All [6,1] <- 'MF_MKW'
  for(k in (1:ncol(Pesos_MFractal_Mkv2))){
    Weights_All[6,k+1]=data.frame(colnames(Pesos_MFractal_Mkv2))[k,]
    Weights_All[7,k+1]=round(data.frame(Pesos_MFractal_Mkv2)[k],2)
  }
  Weights_All [8,1] <- 'ANNt_EQ'
  for(k in (1:ncol(Pesos_ANNt_Eq2))){
    Weights_All[8,k+1]=data.frame(colnames(Pesos_ANNt_Eq2))[k,]
    Weights_All[9,k+1]=round(data.frame(Pesos_ANNt_Eq2)[k],2)
  }
  Weights_All [10,1] <- 'ANNt_MKW'
  for(k in (1:ncol(Pesos_ANNt_Mkv2))){
    Weights_All[10,k+1]=data.frame(colnames(Pesos_ANNt_Mkv2))[k,]
    Weights_All[11,k+1]=round(data.frame(Pesos_ANNt_Mkv2)[k],2)
  }
  Weights_All [12,1] <- 'SHARPE'
  for(k in (1:ncol(Weight_Sharpe_1))){
    Weights_All[12,k+1]=data.frame(colnames(Weight_Sharpe_1))[k,]
    Weights_All[13,k+1]=round(data.frame(Weight_Sharpe_1)[k],2)
  }
  Weights_All [14,1] <- 'MF_SHARPE'
  for(k in (1:ncol(Weight_Sharpe_MF))){
    Weights_All[14,k+1]=data.frame(colnames(Weight_Sharpe_MF))[k,]
    Weights_All[15,k+1]=round(data.frame(Weight_Sharpe_MF)[k],2)
  }
  Weights_All [16,1] <- 'ANNt_SHARPE'
  for(k in (1:ncol(Weight_ANNt_Sharpe))){
    Weights_All[16,k+1]=data.frame(colnames(Weight_ANNt_Sharpe))[k,]
    Weights_All[17,k+1]=round(data.frame(Weight_ANNt_Sharpe)[k],2)
  }
  if (ANNt_Prob[1]=='Yes'){
    Weights_All [18,1] <- 'ANNt_MAX'
    for(k in (1:ncol(Weight_ANNt_MAX))){
      Weights_All[18,k+1]=data.frame(colnames(Weight_ANNt_MAX))[k,]
      Weights_All[19,k+1]=round(data.frame(Weight_ANNt_MAX)[k],2)
    }
    Weights_All [20,1] <- 'ANNt_PROB'
    for(k in (1:ncol(Weight_ANNt_PROB))){
      Weights_All[20,k+1]=data.frame(colnames(Weight_ANNt_PROB))[k,]
      Weights_All[21,k+1]=round(data.frame(Weight_ANNt_PROB)[k],2)
    }
  }



  Rf=Rf*100

  save(mean_sharpe,file="~/mean_sharpe.rda")
  save(sd_sharpe,file="~/sd_sharpe.rda")
  save(weight_test,file="~/weight_test.rda")
  save(Initial_Date_Testing,file='~/Initial_Date_Testing.rda')
  save(Classificacao_MFractal, file='~/Classificacao_MFractal.rda')
  save(Rf,file='~/Rf.rda')
  save(pesos_todosPredict,file='~/pesos_todosPredict.rda')
  save(weight_Sharpe,file='~/weight_Sharpe.rda')
  save(Weights_All,file='~/Weights_All.rda')
  save(N_Assets,file='~/N_Assets.rda')
  save(Final_Date_Testing,file='~/Final_Date_Testing.rda')
  save(GMV_Return,file='~/GMV_Return.rda')
  save(GMV_sd,file='~/GMV_sd.rda')

  #### Weights
  save(Pesos_MFractal_2,file='~/Pesos_MFractal_2.rda')
  save(Pesos_MFractal_Mkv,file='~/Pesos_MFractal_Mkv.rda')
  save(Pesos_MFractal_Mkv2,file='~/Pesos_MFractal_Mkv2.rda')
  save(Pesos_C_Markov2,file='~/Pesos_C_Markov2.rda')
  save(Pesos_ANNt_Eq2,file='~/Pesos_ANNt_Eq2.rda')
  save(Pesos_ANNt_Mkv2,file='~/Pesos_ANNt_Mkv2.rda')
  save(Weight_Sharpe_1,file='~/Weight_Sharpe_1.rda')
  save(Weight_Sharpe_MF,file='~/Weight_Sharpe_MF.rda')
  save(Weight_ANNt_Sharpe,file='~/Weight_ANNt_Sharpe.rda')
  if(ANNt_Prob[1]=='Yes'){
  save(Retornos_Asset_Prob, file='~/Retornos_Asset_Prob.rda')
  save(Prob_ANNt_Max_Prob_Portfolio, file='~/Prob_ANNt_MAx_Prob_Portfolio.rda')
  save(Prob_ANNt_weights_Max_Ret, file='~/Prob_ANNt_weights_Max_Ret.rda')
  save(Prob_ANNt_Max_Prob, file='~/Prob_ANNt_Max_Prob.rda')
  save(mean_R_Asset_Prob, file='~/mean_R_Asset_Prob.rda')
  save(sd_R_Asset_Prob, file='~/sd_R_Asset_Prob.rda')
  save(R_Asset_Prob, file='~/R_Asset_Prob.rda')
  save(Weight_ANNt_MAX,file='~/Weight_ANNt_MAX.rda')
  save(Weight_ANNt_PROB,file='~/Weight_ANNt_PROB.rda')
  }
  save(sd_MKW, file='~/sd_MKW.rda')
  save(mean_MKW, file='~/mean_MKW.rda')

  write_xlsx(as.data.frame(Weights_All), "~/Weights_All.xlsx")

  View(Weights_All)
  View(Comparativo_RETORNOS)

}

