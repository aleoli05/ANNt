#' Investment Horizon
#'@description
#' Analyzes the return of portfolios with different investment horizons

#'@param Tickers Name of the assets or "Current_SP500_Tickers" for all S&P 500 assets.
#'@param RM Proxy of the market.
#'@param Rf Risk free rate.
#'@param Initial_Date Series start Date, format ('Year-Month-Day'). Assets with values not observed in the series are excluded.
#'@param Initial_Date_Training Training series start Date.
#'@param Final_Date End date of the treatment series.
#'@param Frequency How many times simulate the investiment horizon.
#'@param Periodicity should be one of “daily”, “weekly”, “monthly”.
#' @param N_Lags Number of lags used in the input layer
#'@param Hidden Number of hidden neurons (If ” is the length series). For a good performance use '' to form a square input x hidden matrix of neurons.
#'@param Stepmax Number of replications per asset to train the ANN. For a good performance, use 7500.
#' @param Loss Function: "MSE" for Mean Square Error, "MAE" for Mean Absolute Error,
#' "MADL" for Mean Absolute Directional Loss, and "GMADL" for Generalized Mean Absolute Directional Loss
#' @param Early_Stopping = 'No' or 'Yes'. Default is 'No'. If 'Yes' is necessary inform the value
#' @param Learning_Rate is the Artificial Neural Network learning rate
#' @param Decay L2 regularization or weight decay, add a penalty term to the loss function. "Yes" or "No.
#' No" is default. If  "Yes" is necessary inform the lambda or rate of regularization
#'@param Asymmetry "Negative" or "Positive". Shifts the probability of the return being greater than the proxy to the right or left, "Negative" or "Positive". Default is to the right, "Negative"
#'@param Type_ANNt Select type ANNt: "T1"= NNet_Signal_Traning; "T2"= NNet_t_Training; "T3"= MC_Signal_Training; "T4"= MC_t_Training; "T5"= NNet_Signal_Test; "T6"= NNet_t_Test; "T7"= MC_Signal_Test; "T8"= Type_ANNt: MC_t_Test.
#'@param N_Assets Limit of asset numbers in the portfolio.
#'@param Base Database to use: "yahoo" or "Rus".
#'@param Fun Which technique to apply to generate portfolios:
#' 'S_Out' uses the ANNt_Oliveira_Ceretta_S_Out function, this is the standard;
#' 'Out' uses the ANNt_Oliveira_Cereta_Out function;
#' 'S' uses the ANNt_Oliveira_Cereta_S function;
#' 'Original' uses the ANNt_Oliveira_Ceretta function.
#'@param Specific_Date Specific dates for the end of training. Used to define
#'the investment horizon of portfolios from specific dates.
#'@param Download Download asset prices for external data set or local data set. "Yes" or "No". "Yes" is the standard.
#'@param Import Import dates from external data base after first import in each re balance. "Yes"
#'or "No". "No" is the standard.
#' @param Exclude_ticket Deletes any ticket from the ticket list that you want to remove for some reason
#' @param Type_ANN Select the network type: 'ANNt', 'LSTMt' in RNN from ANNt, or 'SKEWt' to raw excess return data
#' @param Order If "Yes" processes the asset selection, if "No" uses the already processed assets available in the database
#' @param Continue_from Determine if continue from a Specific_Date in the data
#' @param Skew_t Incorporate skew parameter in the probability: "Yes" or "No". Default is "No".
#' @param Bias include Bias, Yes or No, with auto learning
#' @param Return_Cumulative 'Total' for all period off investment or "Rebalanced" if estimated only within the rebalancing.
#' @param Order_Only disability the ANN and only order the historic probability to outperformed the benchmark
#' @param Convolution addresses the bearish/bullish tendency or inverse tendency in the neural input (Trend, Neutral, Reverse)
#' @param ANNt_Prob generate the portfolios with ANNt probability only. Default is "No". Alternative inform: "Yes, Lambda, Num_Assets, nd nPoints, and Type_ANNt_Prob Technique utilized to solve the Probability: "Cov" is standard; 'Skew-t" use parameters of skewness and kurtose; "Omega": Use the Omega ratio;
#' "VaR" use the Value at Risk; "Semi-Var" use semi-variance.
#' @param Delay in portfolio formation or rebalancing. Considers the number of days lag between portfolio creation and investment execution.The default is Delay="No", alternative example: Delay=c('Yes', 5)
#' @param Initialization define the parameters of weights initialization:
#' 1) Original: Define the first configuration. Uniform distribution and weights from 0 to 1;
#' 2) Xavier_N: Define the Normal distribution with variance of Xavier;
#' 3) Xavier_U: Define the Uniform distribution with limit's Xavier;
#' 4) Xavier_H: Define HeLu limit's Xavier;
#' 5) Xavier_Leaky: Define Leaky HeLU limit's Xavier
#' 6) Normal_D: Define the Normal distribution with mean=0 and Variance=1;
#' 7) Uniform_D: Define the Uniform distribution with minimum=-0.5 and maximum=0.5 for stability.
#'
#' @param Activation_Function Define the Activation Function
#' 1) Tangent: Define the Tangent Function Activation
#' 2) Sigmoid: Define the Sigmoid Function Activation
#' 3) Leaky_ReLU: Define the Leaky ReLU Function Activation
#'
#' @param Activation_F_Out Define the Activation Function:
#' 1) Original: Define the Tangent function activation and Sigmoid Derivate Backpropagation
#' 2) Linear: Define the linear function activation in the output layer
#' 3) Activation: Define the Activation function in the output layer specified in the hidden layers
#' @param Batch_Size Define the length of Batch. Standard is full batch size (Batch gradient descent)
#' @param Cost Percentual of cost transactions consider. This number will be multiplied for 2 because we need sell and buy.
#' @param HHi_Cut is the cut number to determine the Concentration (HH Index)
#' @param RRR_Cut is the cut number to determine the diversification
#' @param Type_Test "t-Test", "Wilcox", or "NeweyWest". The "NeweyWest" is the standard.
#'
#' @author Alexandre Silva de Oliveira
#' @examples
#' # Specify the assets or "Current_SP500_Tickers" for all S&P 500 assets
#' ####### Example 1 #######
#' Specific_Dates=c('2025-09-30','2025-06-30',
#' '2025-03-31','2024-12-31',
#' '2024-09-30','2024-06-30',
#' '2024-03-31','2023-12-31',
#' '2023-09-30','2023-06-30',
#' '2023-03-31','2022-12-31'
#' )
#' #######
#' Investment_Horizon(
#' Tickers =c('Current_SP500_Tickers'),
#' RM =c('^GSPC'),
#' Rf = 0,
#' Initial_Date =c('2018-01-03'),
#' Final_Date_Training =c('2019-12-31'),
#' Final_Date ='',
#' Frequency = 2,
#' Periodicity = c('daily'),
#' N_Lags = 5,
#' Hidden = 5,
#' Stepmax = 300,
#' Loss="GMADL",
#' Learning_Rate=0.3,
#' Decay=c('Yes',0.1),
#' Early_Stopping = c('Yes',0.002),
#' Asymmetry='Positive',
#' Type_ANNt = 'T2',
#' N_Assets = 20,
#' Base = 'yahoo',
#' Fun = 'S_Out',
#' Specific_Dates = Specific_Dates,
#' Type_ANN = 'ANNt',
#' Import = 'No',
#' Download = 'No',
#' Skew_t='Yes',
#' Bias='No',
#' Return_Cumulative='Total',
#' Order_Only='No',
#' Cost=0,
#' HHI_Cut=0.15,
#' RRR_Cut=1.222
#' )
#' ####### Example 2 #######
#' Investment_Horizon (c('AAPL','XOM','TSLA','KO', 'F'), '^GSPC', Rf, '2024-01-03', '2024-06-03', '', 2,'daily', Hidden= 5, Stepmax = 7500, Type_ANNt='T8', N_Assets = 3)
#'

#' @export
Investment_Horizon <- function(Tickers,
                               RM,
                               Rf,
                               Initial_Date,
                               Final_Date_Training,
                               Final_Date, Frequency,
                               Periodicity,
                               N_Lags=5,
                               Hidden,
                               Stepmax,
                               Loss="MSE",
                               Learning_Rate=0.3,
                               Decay='No',
                               Early_Stopping = 'No',
                               Asymmetry='Negative',
                               Type_ANNt,
                               N_Assets,Base='yahoo',
                               Fun='S_Out',
                               Specific_Dates=Sys.Date(),
                               Download='Yes',
                               Import='No',
                               Exclude_ticket='',
                               Type_ANN='ANNt',
                               Order='Yes',
                               Continue_from='1900-01-01',
                               Skew_t='No',
                               Bias='No',
                               Return_Cumulative='Total',
                               Order_Only='No',
                               Convolution='Neutral',
                               Initialization = 'Original',
                               Activation_Function='Tangent',
                               Activation_F_Out='Original',
                               Batch_Size='',
                               ANNt_Prob='No',
                               Delay='No',
                               Cost=0,
                               HHI_Cut=0.15,
                               RRR_Cut=1.222,
                               Type_Test='NeweyWest'
                               )
{
  ydev=dev.list()
  if(class(ydev)!="NULL"){
    dev.off()
  }else{print('Starting Investment_Horizon Command')}
  dev.capabilities()

  library (readxl)
  library(writexl)

  save(Specific_Dates, file="~/Specific_Dates.rda")
  save(Type_ANNt, file='~/Type_ANNt.rda')
  save(N_Assets, file='~/N_Assets.rda')
  save(Download, file="~/Download.rda")
  save(Skew_t, file='~/Skew_t.rda')
  save(Bias, file='~/Bias.rda')
  save(Import, file="~/Import.rda")
  save(Exclude_ticket, file="~/Exclude_ticket.rda")
  save(Type_ANN, file="~/Type_ANN.rda")
  save(ANNt_Prob, file="~/ANNt_Prob.rda")
  save(Order, file="~/Order.rda")
Horizon=Import
Exclude = Exclude_ticket
unico_caractere <- paste(ANNt_Prob, collapse = ",")
unico_caractere2 <- paste(Decay, collapse=",")
RM_Nome_Backup=paste(RM,Loss,Type_ANNt,Fun,Type_ANN,Hidden,Learning_Rate,unico_caractere2,Stepmax,unico_caractere,sep='_')
save(RM_Nome_Backup,file='~/RM_Nome_Backup.rda')
save(Return_Cumulative,file='~/Return_Cumulative.rda')
save(ANNt_Prob, file='~/ANNt_Prob.rda')
save(Rf, file='~/Rf.rda')
save(Learning_Rate,file='~/Learning_Rate.rda')
save(Decay, file='~/Decay.rda')
#load('~/Horizon.rda')
if(Download=='Yes'){
if (Import =='No'){
  if(Order=='Yes'){

  if (Base=='yahoo'){
    Assets_series (Tickers,RM, Initial_Date, Final_Date,'daily', Exclude_ticket = Exclude)
  }
  if(Base=='Rus'){
    Assets_series_Rus (Tickers,RM, Initial_Date, Final_Date,'daily', Exclude_ticket = Exclude)
  }
  if(Base=='Rus_2'){
    Assets_series_Rus_2 (Tickers,RM, Initial_Date, Final_Date,'daily', Exclude_ticket = Exclude)
  }
  }
  load('~/scenario.set.rda')
  scenario_ajustado=scenario.set
  save(scenario_ajustado,file='~/scenario_ajustado.rda')
}}else{
  load('~/scenario.set.rda')
  load('~/scenario_ajustado.rda')
}

if(Import=='No'){
  Horizon='No'
  save(Horizon,file='~/Horizon.rda')
}
save(Type_ANN, file='~/Type_ANN.rda')
save(Horizon,file='~/Horizon.rda')
Tickers_1=Tickers
save(Tickers_1, file='~/Tickers_1.rda')
X = Final_Date
BS= Base
Specifies_Dates=Specific_Dates
RM=RM
if(length(Specific_Dates)!=1){
  Frequency=length((Specific_Dates))
    }

 if(X==as.character('')){
   Final_Date=as.character(Sys.Date())
   }

data0 = as.Date.character(Initial_Date)
data1 = as.Date.character(Final_Date_Training)
treino = as.numeric(data1-data0)
data2 = as.Date.character(Final_Date)
diferenca_dias = as.numeric(data2-data1)
Interval = round(diferenca_dias/Frequency,0)

#print(paste("Test0:",Final_Date, "If Continue_from"))
if (Continue_from=='1900-01-01'){
  C_from=1
  Tempo = c(1:Frequency)
# Geração da Matriz de comparação dos Retornos
Comparativo_Rm_Horizon_Anual = matrix(nrow=Frequency, ncol=9)
Comparativo_RETORNOS_Horizon_Anual = matrix(nrow=Frequency, ncol=9)
Comparativo_RCum_Horizon_Anual = matrix(nrow=Frequency, ncol=9)
Comparativo_Volatility_Horizon_Anual = matrix(nrow=Frequency, ncol=9)
Comparativo_Var_Horizon_Anual = matrix(nrow=Frequency, ncol=9)
Comparativo_CVar_Horizon_Anual = matrix(nrow=Frequency, ncol=9)
Comparativo_Sharpe_Horizon_Anual = matrix(nrow=Frequency, ncol=9)
Comparativo_Sortino_Horizon_Anual = matrix(nrow=Frequency, ncol=9)
Comparativo_Beta_Horizon_Anual = matrix(nrow=Frequency, ncol=9)
Comparativo_Alpha_Horizon_Anual = matrix(nrow=Frequency, ncol=9)
Comparativo_Treynor_Horizon_Anual = matrix(nrow=Frequency, ncol=9)

# Geração da Matriz de comparação dos Retornos
if(ANNt_Prob[1]=='Yes'){
#  print(paste("Test1:",Final_Date, "Start if ANNt_Prob is Yes"))
Comparativo_Rm_Horizon_Anual = matrix(nrow=Frequency, ncol=11)
Comparativo_RETORNOS_Horizon_Anual = matrix(nrow=Frequency, ncol=11)
Comparativo_RCum_Horizon_Anual = matrix(nrow=Frequency, ncol=11)
Comparativo_Volatility_Horizon_Anual = matrix(nrow=Frequency, ncol=11)
Comparativo_Var_Horizon_Anual = matrix(nrow=Frequency, ncol=11)
Comparativo_CVar_Horizon_Anual = matrix(nrow=Frequency, ncol=11)
Comparativo_Sharpe_Horizon_Anual = matrix(nrow=Frequency, ncol=11)
Comparativo_Sortino_Horizon_Anual = matrix(nrow=Frequency, ncol=11)
Comparativo_Beta_Horizon_Anual = matrix(nrow=Frequency, ncol=11)
Comparativo_Alpha_Horizon_Anual = matrix(nrow=Frequency, ncol=11)
Comparativo_Treynor_Horizon_Anual = matrix(nrow=Frequency, ncol=11)
}

#### Matrix of weights

Weights_MF_EQ_Horizon <- matrix(ncol=60, nrow=(Frequency*2+2))
Weights_MF_EQ_Horizon <- as.data.frame((Weights_MF_EQ_Horizon))
Weights_MF_EQ_Horizon [1,1] <- 'MF_EQ PORTFOLIOS'
Weights_MF_EQ_Horizon [1,2] <- 'ASSETS'
Weights_MF_EQ_Horizon [2,1] <- 'Initial_Date_Testing'
Weights_MF_EQ_Horizon [2,2] <- 'Final_Date_Testing'
Weights_MF_EQ_Horizon [3,2] <- 'Days'

Weights_MF_MKW_Horizon <- matrix(ncol=60, nrow=(Frequency*2+2))
Weights_MF_MKW_Horizon <- as.data.frame((Weights_MF_MKW_Horizon))
Weights_MF_MKW_Horizon [1,1] <- 'MF_MKW PORTFOLIOS'
Weights_MF_MKW_Horizon [1,2] <- 'ASSETS'
Weights_MF_MKW_Horizon [2,1] <- 'Initial_Date_Testing'
Weights_MF_MKW_Horizon [2,2] <- 'Final_Date_Testing'
Weights_MF_MKW_Horizon [3,2] <- 'Days'

Weights_MKW_Horizon <- matrix(ncol=60, nrow=(Frequency*2+2))
Weights_MKW_Horizon <- as.data.frame((Weights_MKW_Horizon))
Weights_MKW_Horizon [1,1] <- 'MARKOWITZ PORTFOLIOS'
Weights_MKW_Horizon [1,2] <- 'ASSETS'
Weights_MKW_Horizon [2,1] <- 'Initial_Date_Testing'
Weights_MKW_Horizon [2,2] <- 'Final_Date_Testing'
Weights_MKW_Horizon [3,2] <- 'Days'

Weights_ANNt_EQ_Horizon <- matrix(ncol=60, nrow=(Frequency*2+2))
Weights_ANNt_EQ_Horizon <- as.data.frame((Weights_ANNt_EQ_Horizon))
Weights_ANNt_EQ_Horizon [1,1] <- 'ANNt_EQ PORTFOLIOS'
Weights_ANNt_EQ_Horizon [1,2] <- 'ASSETS'
Weights_ANNt_EQ_Horizon [2,1] <- 'Initial_Date_Testing'
Weights_ANNt_EQ_Horizon [2,2] <- 'Final_Date_Testing'
Weights_ANNt_EQ_Horizon [3,2] <- 'Days'

Weights_ANNt_MKW_Horizon <- matrix(ncol=60, nrow=(Frequency*2+2))
Weights_ANNt_MKW_Horizon <- as.data.frame((Weights_ANNt_MKW_Horizon))
Weights_ANNt_MKW_Horizon [1,1] <- 'ANNt_MKW PORTFOLIOS'
Weights_ANNt_MKW_Horizon [1,2] <- 'ASSETS'
Weights_ANNt_MKW_Horizon [2,1] <- 'Initial_Date_Testing'
Weights_ANNt_MKW_Horizon [2,2] <- 'Final_Date_Testing'
Weights_ANNt_MKW_Horizon [3,2] <- 'Days'

Weights_Sharpe_Horizon <- matrix(ncol=60, nrow=(Frequency*2+2))
Weights_Sharpe_Horizon <- as.data.frame((Weights_Sharpe_Horizon))
Weights_Sharpe_Horizon [1,1] <- 'SHARPE PORTFOLIOS'
Weights_Sharpe_Horizon [1,2] <- 'ASSETS'
Weights_Sharpe_Horizon [2,1] <- 'Initial_Date_Testing'
Weights_Sharpe_Horizon [2,2] <- 'Final_Date_Testing'
Weights_Sharpe_Horizon [3,2] <- 'Days'

Weights_MF_Sharpe_Horizon <- matrix(ncol=60, nrow=(Frequency*2+2))
Weights_MF_Sharpe_Horizon <- as.data.frame((Weights_MF_Sharpe_Horizon))
Weights_MF_Sharpe_Horizon [1,1] <- 'MF_SHARPE PORTFOLIOS'
Weights_MF_Sharpe_Horizon [1,2] <- 'ASSETS'
Weights_MF_Sharpe_Horizon [2,1] <- 'Initial_Date_Testing'
Weights_MF_Sharpe_Horizon [2,2] <- 'Final_Date_Testing'
Weights_MF_Sharpe_Horizon [3,2] <- 'Days'

Weights_ANNt_Sharpe_Horizon <- matrix(ncol=60, nrow=(Frequency*2+2))
Weights_ANNt_Sharpe_Horizon <- as.data.frame((Weights_ANNt_Sharpe_Horizon))
Weights_ANNt_Sharpe_Horizon [1,1] <- 'ANNt_SHARPE PORTFOLIOS'
Weights_ANNt_Sharpe_Horizon [1,2] <- 'ASSETS'
Weights_ANNt_Sharpe_Horizon [2,1] <- 'Initial_Date_Testing'
Weights_ANNt_Sharpe_Horizon [2,2] <- 'Final_Date_Testing'
Weights_ANNt_Sharpe_Horizon [3,2] <- 'Days'

if (ANNt_Prob[1]=='Yes'){
  Weights_ANNt_MAX_Horizon <- matrix(ncol=60, nrow=(Frequency*2+2))
  Weights_ANNt_MAX_Horizon <- as.data.frame((Weights_ANNt_MAX_Horizon))
  Weights_ANNt_MAX_Horizon [1,1] <- 'ANNt_MAX PORTFOLIOS'
  Weights_ANNt_MAX_Horizon [1,2] <- 'ASSETS'
  Weights_ANNt_MAX_Horizon [2,1] <- 'Initial_Date_Testing'
  Weights_ANNt_MAX_Horizon [2,2] <- 'Final_Date_Testing'
  Weights_ANNt_MAX_Horizon [3,2] <- 'Days'

  Weights_ANNt_PROB_Horizon <- matrix(ncol=60, nrow=(Frequency*2+2))
  Weights_ANNt_PROB_Horizon <- as.data.frame((Weights_ANNt_PROB_Horizon))
  Weights_ANNt_PROB_Horizon [1,1] <- 'ANNt_PROB PORTFOLIOS'
  Weights_ANNt_PROB_Horizon [1,2] <- 'ASSETS'
  Weights_ANNt_PROB_Horizon [2,1] <- 'Initial_Date_Testing'
  Weights_ANNt_PROB_Horizon [2,2] <- 'Final_Date_Testing'
  Weights_ANNt_PROB_Horizon [3,2] <- 'Days'
}


}else{
  C_from=which(Specific_Dates==Continue_from)
  load('~/Weights_MF_EQ_Horizon.rda')
  load('~/Weights_MF_MKW_Horizon.rda')
  load('~/Weights_MKW_Horizon.rda')
  load('~/Weights_ANNt_EQ_Horizon.rda')
  load('~/Weights_ANNt_MKW_Horizon.rda')
  load('~/Weights_Sharpe_Horizon.rda')
  load('~/Weights_MF_Sharpe_Horizon.rda')
  load('~/Weights_ANNt_Sharpe_Horizon.rda')
  if (ANNt_Prob[1]=='Yes'){
    load('~/Weights_ANNt_MAX_Horizon.rda')
    load('~/Weights_ANNt_PROB_Horizon.rda')
  }
  load('~/Comparativo_Rm_Horizon_Anual.rda')
  load('~/Comparativo_RETORNOS_Horizon_Anual.rda')
  load('~/Comparativo_RCum_Horizon_Anual.rda')
  load('~/Comparativo_Volatility_Horizon_Anual.rda')
  load('~/Comparativo_Var_Horizon_Anual.rda')
  load('~/Comparativo_CVar_Horizon_Anual.rda')
  load('~/Comparativo_Sharpe_Horizon_Anual.rda')
  load('~/Comparativo_Sortino_Horizon_Anual.rda')
  load('~/Comparativo_Beta_Horizon_Anual.rda')
  load('~/Comparativo_Alpha_Horizon_Anual.rda')
  load('~/Comparativo_Treynor_Horizon_Anual.rda')
  y=which(Specific_Dates==Continue_from)
  x=y+1
  Comparativo_RETORNOS_Horizon_Anual=as.data.frame(Comparativo_RETORNOS_Horizon_Anual)
  Tempo=as.character(rownames(Comparativo_RETORNOS_Horizon_Anual))
}
######################################
if(Specific_Dates[1]==Final_Date){
stop(paste("Specifi_Date not can to be the same Final Date:",Final_Date,", please change"))

}
for (i in (C_from:Frequency)){
  if (length(Specific_Dates)!=1){
    Fim_Train= as.Date.character(Specific_Dates[i])
    Inicio = as.character(Fim_Train-treino)
    Inicio_Test = as.character(Fim_Train+1)


    if(length(which(rownames(as.data.frame(scenario.set))==Inicio_Test))==0){
      while(length(which(rownames(as.data.frame(scenario.set))==Inicio_Test))==0){
        dia=as.Date(Inicio_Test)
        new_day=dia+1
        Inicio_Test = as.character(new_day)
      }}

    Fim_Train= as.character(Fim_Train)
     }
  if (length(Specific_Dates)==1){
        Fim_Train= (data2-Interval*i)
        Inicio = as.character(Fim_Train-treino)
        Inicio_Test = as.character(Fim_Train+1)

        if(length(which(rownames(as.data.frame(scenario.set))==Inicio_Test))==0){
          while(length(which(rownames(as.data.frame(scenario.set))==Inicio_Test))==0){
            dia=as.Date(Inicio_Test)
            new_day=dia+1
            Inicio_Test = as.character(new_day)
          }}

        Fim_Train= as.character(Fim_Train)
  }

  #if ((Return_Cumulative=='Rebalanced' & i>C_from)==TRUE){
#  print(paste("Test3:",Final_Date, "Start Rebalance and i>1"))
  if ((Return_Cumulative=='Rebalanced'& i>1)==TRUE){
    #if(i>1){
    Final_Date=Specific_Dates[i-1]
    save(Final_Date,file='~/Final_Date_new.rda')
  #}
  }
#  print(paste("Test4:",Final_Date, "Start Import No"))
  if (Import =='No'){
    if(length(which(rownames(scenario_ajustado)==Inicio))==0){
      while(length(which(rownames(scenario_ajustado)==Inicio))==0){
        dia=as.Date(Inicio)
        new_day=dia+1
        Inicio = as.character(new_day)
      }}
    D = 1+ which(rownames(scenario_ajustado)==Inicio)
    D1 = nrow(scenario_ajustado)
  scenario.set = scenario_ajustado[D:D1,]
  save(scenario.set,file='~/scenario.set.rda')
  }

load('~/Tickers_1.rda')
if(Fun=='S_Out'){
  ANNt_Oliveira_Ceretta_S_Out(Tickers=Tickers_1, RM, Rf, Initial_Date=Inicio, Final_Date_Training=Fim_Train,
                              Final_Date=Final_Date, Periodicity, N_Lags=N_Lags, Hidden=Hidden, Stepmax,
                              Loss=Loss, Learning_Rate=Learning_Rate, Decay=Decay,
                              Early_Stopping = Early_Stopping,
                              Asymmetry=Asymmetry, Type_ANNt,
                              N_Assets, Base=BS, Import=Horizon, Exclude_ticket=Exclude,
                              Type_ANN=Type_ANN, Order=Order, Skew_t=Skew_t, Bias=Bias,
                              Order_Only='No', Convolution=Convolution,
                              Initialization = Initialization,
                              Activation_Function=Activation_Function,
                              Activation_F_Out=Activation_F_Out,
                              Batch_Size=Batch_Size,
                              ANNt_Prob=ANNt_Prob,
                              Delay=Delay)
  {
    load('~/Initial_Date_Out.rda')
    load('~/Final_Date_Out.rda')
    Initial_Date_Testing=as.Date(Initial_Date_Out)
    Initial_Date_Testing=as.character(Initial_Date_Testing)
    Final_Date_Testing=Final_Date_Out
    data3 = as.Date.character(Initial_Date_Out)
    data4 = as.Date.character(Final_Date_Out)
    teste_dias = as.numeric(data4-data3)
    Weights_MF_EQ_Horizon [2,1] <- 'Initial_Date_Out'
    Weights_MF_EQ_Horizon [2,2] <- 'Final_Date_Out'
    Weights_MF_MKW_Horizon [2,1] <- 'Initial_Date_Out'
    Weights_MF_MKW_Horizon [2,2] <- 'Final_Date_Out'
    Weights_MKW_Horizon [2,1] <- 'Initial_Date_Out'
    Weights_MKW_Horizon [2,2] <- 'Final_Date_Out'
    Weights_ANNt_EQ_Horizon [2,1] <- 'Initial_Date_Out'
    Weights_ANNt_EQ_Horizon [2,2] <- 'Final_Date_Out'
    Weights_ANNt_MKW_Horizon [2,1] <- 'Initial_Date_Out'
    Weights_ANNt_MKW_Horizon [2,2] <- 'Final_Date_Out'
    Weights_Sharpe_Horizon [2,1] <- 'Initial_Date_Out'
    Weights_Sharpe_Horizon [2,2] <- 'Final_Date_Out'
    Weights_MF_Sharpe_Horizon [2,1] <- 'Initial_Date_Out'
    Weights_MF_Sharpe_Horizon [2,2] <- 'Final_Date_Out'
    Weights_ANNt_Sharpe_Horizon [2,1] <- 'Initial_Date_Out'
    Weights_ANNt_Sharpe_Horizon [2,2] <- 'Final_Date_Out'
  }
}
if(Fun=='Out'){
 # print(paste("Test:",Final_Date, "Start ANNt_Oliveira_Ceretta_Out"))
  ANNt_Oliveira_Ceretta_Out(Tickers=Tickers_1, RM, Rf, Initial_Date=Inicio, Fim_Train,
                            Final_Date=Final_Date, Periodicity, N_Lags=N_Lags,Hidden=Hidden, Stepmax,
                            Loss=Loss, Learning_Rate=Learning_Rate, Decay=Decay,
                            Early_Stopping = Early_Stopping,
                            Asymmetry=Asymmetry, Type_ANNt,
                            N_Assets, Base=BS, Import=Horizon, Exclude_ticket=Exclude,
                            Type_ANN=Type_ANN, Order=Order, Skew_t=Skew_t, Bias=Bias,
                            Order_Only='No', Convolution=Convolution,
                            Initialization = Initialization,
                            Activation_Function=Activation_Function,
                            Activation_F_Out=Activation_F_Out,
                            Batch_Size=Batch_Size,
                            ANNt_Prob=ANNt_Prob,
                            Delay=Delay)
  {
    load('~/Initial_Date_Out.rda')
    load('~/Final_Date_Out.rda')
    Initial_Date_Testing=as.Date(Initial_Date_Out)
    Initial_Date_Testing=as.character(Initial_Date_Testing)
    Final_Date_Testing=Final_Date_Out
    data3 = as.Date.character(Initial_Date_Out)
    data4 = as.Date.character(Final_Date_Out)
    teste_dias = as.numeric(data4-data3)
    Weights_MF_EQ_Horizon [2,1] <- 'Initial_Date_Out'
    Weights_MF_EQ_Horizon [2,2] <- 'Final_Date_Out'
    Weights_MF_MKW_Horizon [2,1] <- 'Initial_Date_Out'
    Weights_MF_MKW_Horizon [2,2] <- 'Final_Date_Out'
    Weights_MKW_Horizon [2,1] <- 'Initial_Date_Out'
    Weights_MKW_Horizon [2,2] <- 'Final_Date_Out'
    Weights_ANNt_EQ_Horizon [2,1] <- 'Initial_Date_Out'
    Weights_ANNt_EQ_Horizon [2,2] <- 'Final_Date_Out'
    Weights_ANNt_MKW_Horizon [2,1] <- 'Initial_Date_Out'
    Weights_ANNt_MKW_Horizon [2,2] <- 'Final_Date_Out'
    Weights_Sharpe_Horizon [2,1] <- 'Initial_Date_Out'
    Weights_Sharpe_Horizon [2,2] <- 'Final_Date_Out'
    Weights_MF_Sharpe_Horizon [2,1] <- 'Initial_Date_Out'
    Weights_MF_Sharpe_Horizon [2,2] <- 'Final_Date_Out'
    Weights_ANNt_Sharpe_Horizon [2,1] <- 'Initial_Date_Out'
    Weights_ANNt_Sharpe_Horizon [2,2] <- 'Final_Date_Out'
    if(ANNt_Prob[1]=='Yes'){
      Weights_ANNt_MAX_Horizon [2,1] <- 'Initial_Date_Out'
      Weights_ANNt_MAX_Horizon [2,2] <- 'Final_Date_Out'
      Weights_ANNt_PROB_Horizon [2,1] <- 'Initial_Date_Out'
      Weights_ANNt_PROB_Horizon [2,2] <- 'Final_Date_Out'
    }
  }
}
if(Fun=='S'){
  ANNt_Oliveira_Ceretta_S(Tickers=Tickers_1, RM, Rf, Initial_Date=Inicio, Fim_Train,
                          Final_Date=Final_Date, Periodicity, N_Lags=N_Lags,Hidden=Hidden, Stepmax,
                          Loss=Loss, Learning_Rate=Learning_Rate, Decay=Decay,
                          Early_Stopping = Early_Stopping,
                          Asymmetry=Asymmetry, Type_ANNt,
                          N_Assets, Base=BS, Import=Horizon, Exclude_ticket=Exclude,
                          Type_ANN=Type_ANN, Order=Order, Skew_t=Skew_t, Bias=Bias,
                          Order_Only='No', Convolution=Convolution,
                          Initialization = Initialization,
                          Activation_Function=Activation_Function,
                          Activation_F_Out=Activation_F_Out,
                          Batch_Size=Batch_Size,
                          ANNt_Prob=ANNt_Prob,
                          Delay=Delay)
  load('~/Initial_Date_Testing.rda')
  load('~/Final_Date_Testing.rda')
  data3 = as.Date.character(Initial_Date_Testing)
  data4 = as.Date.character(Final_Date_Testing)
  teste_dias = as.numeric(data4-data3)
}
if(Fun=='Original'){
  ANNt_Oliveira_Ceretta(Tickers=Tickers_1, RM, Rf, Initial_Date=Inicio, Fim_Train,
                        Final_Date=Final_Date, Periodicity, N_Lags=N_Lags,Hidden=Hidden, Stepmax,
                        Loss=Loss, Learning_Rate=Learning_Rate, Decay=Decay,
                        Early_Stopping = Early_Stopping,
                        Asymmetry=Asymmetry, Type_ANNt,
                        N_Assets, Base=BS, Import=Horizon, Exclude_ticket=Exclude,
                        Type_ANN=Type_ANN, Order=Order, Skew_t=Skew_t, Bias=Bias,
                        Order_Only='No', Convolutio=Convolution,
                        Initialization = Initialization,
                        Activation_Function=Activation_Function,
                        Activation_F_Out=Activation_F_Out,
                        Batch_Size=Batch_Size,
                        ANNt_Prob=ANNt_Prob,
                        Delay=Delay)
  load('~/Initial_Date_Testing.rda')
  load('~/Final_Date_Testing.rda')
  data3 = as.Date.character(Initial_Date_Testing)
  data4 = as.Date.character(Final_Date_Testing)
  teste_dias = as.numeric(data4-data3)
}


load('~/Pesos_MFractal_2.rda')
load('~/Pesos_MFractal_Mkv2.rda')
load('~/Pesos_C_Markov2.rda')
load('~/Pesos_ANNt_Eq2.rda')
load('~/Pesos_ANNt_Mkv2.rda')
load('~/Weight_Sharpe_1.rda')
load('~/Weight_Sharpe_MF.rda')
load('~/Weight_ANNt_Sharpe.rda')
if(ANNt_Prob[1]=='Yes'){
  load('~/Weight_ANNt_MAX.rda')
  load('~/Weight_ANNt_PROB.rda')
}
load('~/Summary_Backtest.rda')

Comparativo_Rm_Horizon_Anual[i,] = Summary_Backtest[,1]
Comparativo_RETORNOS_Horizon_Anual[i,] = Summary_Backtest[,2]
Comparativo_RCum_Horizon_Anual[i,] = Summary_Backtest[,3]
Comparativo_Volatility_Horizon_Anual[i,] = Summary_Backtest[,4]
Comparativo_Var_Horizon_Anual[i,] = Summary_Backtest[,5]
Comparativo_CVar_Horizon_Anual[i,] = Summary_Backtest[,6]
Comparativo_Sharpe_Horizon_Anual[i,] = Summary_Backtest[,7]
Comparativo_Sortino_Horizon_Anual[i,] = Summary_Backtest[,8]
Comparativo_Beta_Horizon_Anual[i,] = Summary_Backtest[,9]
Comparativo_Alpha_Horizon_Anual[i,] = Summary_Backtest[,10]
Comparativo_Treynor_Horizon_Anual[i,] = Summary_Backtest[,11]
Tempo[i]=Inicio_Test



#######
if (i==1){
  x=2
}

for(k in (1:ncol(Pesos_MFractal_2))){
  Weights_MF_EQ_Horizon[x+i,1]=Initial_Date_Testing
  Weights_MF_EQ_Horizon[x+i,2]=Final_Date_Testing
  Weights_MF_EQ_Horizon[1+x+i,1]=teste_dias
  Weights_MF_EQ_Horizon[1+x+i,2]='Days'
  Weights_MF_EQ_Horizon[x+i,k+2]=data.frame(colnames(Pesos_MFractal_2))[k,]
  Weights_MF_EQ_Horizon[1+x+i,k+2]=round(data.frame(Pesos_MFractal_2)[k],2)

}

for(k in (1:ncol(Pesos_MFractal_Mkv2))){
  Weights_MF_MKW_Horizon[x+i,1]=Initial_Date_Testing
  Weights_MF_MKW_Horizon[x+i,2]=Final_Date_Testing
  Weights_MF_MKW_Horizon[1+x+i,1]=teste_dias
  Weights_MF_MKW_Horizon[1+x+i,2]='Days'
  Weights_MF_MKW_Horizon[x+i,k+2]=data.frame(colnames(Pesos_MFractal_Mkv2))[k,]
  Weights_MF_MKW_Horizon[1+x+i,k+2]=round(data.frame(Pesos_MFractal_Mkv2)[k],2)
}

for(k in (1:ncol(Pesos_C_Markov2))){
  Weights_MKW_Horizon[x+i,1]=Initial_Date_Testing
  Weights_MKW_Horizon[x+i,2]=Final_Date_Testing
  Weights_MKW_Horizon[1+x+i,1]=teste_dias
  Weights_MKW_Horizon[1+x+i,2]='Days'
  Weights_MKW_Horizon[x+i,k+2]=data.frame(colnames(Pesos_C_Markov2))[k,]
  Weights_MKW_Horizon[1+x+i,k+2]=round(data.frame(Pesos_C_Markov2)[k],2)
}

for(k in (1:ncol(Pesos_ANNt_Eq2))){
  Weights_ANNt_EQ_Horizon[x+i,1]=Initial_Date_Testing
  Weights_ANNt_EQ_Horizon[x+i,2]=Final_Date_Testing
  Weights_ANNt_EQ_Horizon[1+x+i,1]=teste_dias
  Weights_ANNt_EQ_Horizon[1+x+i,2]='Days'
  Weights_ANNt_EQ_Horizon[x+i,k+2]=data.frame(colnames(Pesos_ANNt_Eq2))[k,]
  Weights_ANNt_EQ_Horizon[1+x+i,k+2]=round(data.frame(Pesos_ANNt_Eq2)[k],2)
}

for(k in (1:ncol(Pesos_ANNt_Mkv2))){
  Weights_ANNt_MKW_Horizon[x+i,1]=Initial_Date_Testing
  Weights_ANNt_MKW_Horizon[x+i,2]=Final_Date_Testing
  Weights_ANNt_MKW_Horizon[1+x+i,1]=teste_dias
  Weights_ANNt_MKW_Horizon[1+x+i,2]='Days'
  Weights_ANNt_MKW_Horizon[x+i,k+2]=data.frame(colnames(Pesos_ANNt_Mkv2))[k,]
  Weights_ANNt_MKW_Horizon[1+x+i,k+2]=round(data.frame(Pesos_ANNt_Mkv2)[k],2)
}

for(k in (1:ncol(Weight_Sharpe_1))){
  Weights_Sharpe_Horizon[x+i,1]=Initial_Date_Testing
  Weights_Sharpe_Horizon[x+i,2]=Final_Date_Testing
  Weights_Sharpe_Horizon[1+x+i,1]=teste_dias
  Weights_Sharpe_Horizon[1+x+i,2]='Days'
  Weights_Sharpe_Horizon[x+i,k+2]=data.frame(colnames(Weight_Sharpe_1))[k,]
  Weights_Sharpe_Horizon[1+x+i,k+2]=round(data.frame(Weight_Sharpe_1)[k],2)
}

for(k in (1:ncol(Weight_Sharpe_MF))){
  Weights_MF_Sharpe_Horizon[x+i,1]=Initial_Date_Testing
  Weights_MF_Sharpe_Horizon[x+i,2]=Final_Date_Testing
  Weights_MF_Sharpe_Horizon[1+x+i,1]=teste_dias
  Weights_MF_Sharpe_Horizon[1+x+i,2]='Days'
  Weights_MF_Sharpe_Horizon[x+i,k+2]=data.frame(colnames(Weight_Sharpe_MF))[k,]
  Weights_MF_Sharpe_Horizon[1+x+i,k+2]=round(data.frame(Weight_Sharpe_MF)[k],2)
}

for(k in (1:ncol(Weight_ANNt_Sharpe))){
  Weights_ANNt_Sharpe_Horizon[x+i,1]=Initial_Date_Testing
  Weights_ANNt_Sharpe_Horizon[x+i,2]=Final_Date_Testing
  Weights_ANNt_Sharpe_Horizon[1+x+i,1]=teste_dias
  Weights_ANNt_Sharpe_Horizon[1+x+i,2]='Days'
  Weights_ANNt_Sharpe_Horizon[x+i,k+2]=data.frame(colnames(Weight_ANNt_Sharpe))[k,]
  Weights_ANNt_Sharpe_Horizon[1+x+i,k+2]=round(data.frame(Weight_ANNt_Sharpe)[k],2)
}
if (ANNt_Prob[1]=='Yes'){
  for(k in (1:ncol(Weight_ANNt_MAX))){
    Weights_ANNt_MAX_Horizon[x+i,1]=Initial_Date_Testing
    Weights_ANNt_MAX_Horizon[x+i,2]=Final_Date_Testing
    Weights_ANNt_MAX_Horizon[1+x+i,1]=teste_dias
    Weights_ANNt_MAX_Horizon[1+x+i,2]='Days'
    Weights_ANNt_MAX_Horizon[x+i,k+2]=data.frame(colnames(Weight_ANNt_MAX))[k,]
    Weights_ANNt_MAX_Horizon[1+x+i,k+2]=round(data.frame(Weight_ANNt_MAX)[k],2)
  }
  for(k in (1:ncol(Weight_ANNt_PROB))){
    Weights_ANNt_PROB_Horizon[x+i,1]=Initial_Date_Testing
    Weights_ANNt_PROB_Horizon[x+i,2]=Final_Date_Testing
    Weights_ANNt_PROB_Horizon[1+x+i,1]=teste_dias
    Weights_ANNt_PROB_Horizon[1+x+i,2]='Days'
    Weights_ANNt_PROB_Horizon[x+i,k+2]=data.frame(colnames(Weight_ANNt_PROB))[k,]
    Weights_ANNt_PROB_Horizon[1+x+i,k+2]=round(data.frame(Weight_ANNt_PROB)[k],2)
  }
}


x=x+1


save(Weights_MF_EQ_Horizon,file='~/Weights_MF_EQ_Horizon.rda')
write_xlsx(as.data.frame(Weights_MF_EQ_Horizon), "~/Weights_MF_EQ_Horizon.xlsx")

save(Weights_MF_MKW_Horizon,file='~/Weights_MF_MKW_Horizon.rda')
write_xlsx(as.data.frame(Weights_MF_MKW_Horizon), "~/Weights_MF_MKW_Horizon.xlsx")

save(Weights_MKW_Horizon,file='~/Weights_MKW_Horizon.rda')
write_xlsx(as.data.frame(Weights_MKW_Horizon), "~/Weights_MKW_Horizon.xlsx")

save(Weights_ANNt_EQ_Horizon,file='~/Weights_ANNt_EQ_Horizon.rda')
write_xlsx(as.data.frame(Weights_ANNt_EQ_Horizon), "~/Weights_ANNt_EQ_Horizon.xlsx")

save(Weights_ANNt_MKW_Horizon,file='~/Weights_ANNt_MKW_Horizon.rda')
write_xlsx(as.data.frame(Weights_ANNt_MKW_Horizon), "~/Weights_ANNt_MKW_Horizon.xlsx")

save(Weights_Sharpe_Horizon,file='~/Weights_Sharpe_Horizon.rda')
write_xlsx(as.data.frame(Weights_Sharpe_Horizon), "~/Weights_Sharpe_Horizon.xlsx")

save(Weights_MF_Sharpe_Horizon,file='~/Weights_MF_Sharpe_Horizon.rda')
write_xlsx(as.data.frame(Weights_MF_Sharpe_Horizon), "~/Weights_MF_Sharpe_Horizon.xlsx")

save(Weights_ANNt_Sharpe_Horizon,file='~/Weights_ANNt_Sharpe_Horizon.rda')
write_xlsx(as.data.frame(Weights_ANNt_Sharpe_Horizon), "~/Weights_ANNt_Sharpe_Horizon.xlsx")

if (ANNt_Prob[1]=='Yes'){
  save(Weights_ANNt_MAX_Horizon,file='~/Weights_ANNt_MAX_Horizon.rda')
  write_xlsx(as.data.frame(Weights_ANNt_MAX_Horizon), "~/Weights_ANNt_MAX_Horizon.xlsx")

  save(Weights_ANNt_PROB_Horizon,file='~/Weights_ANNt_PROB_Horizon.rda')
  write_xlsx(as.data.frame(Weights_ANNt_PROB_Horizon), "~/Weights_ANNt_PROB_Horizon.xlsx")
}
#############################################
Tempo = gsub('X.','',Tempo)
Inicio_Teste_Datas = Tempo

rownames(Comparativo_Rm_Horizon_Anual)=Inicio_Teste_Datas
colnames(Comparativo_Rm_Horizon_Anual)= rownames(Summary_Backtest)
rownames(Comparativo_RETORNOS_Horizon_Anual)=Inicio_Teste_Datas
colnames(Comparativo_RETORNOS_Horizon_Anual)= rownames(Summary_Backtest)
rownames(Comparativo_RCum_Horizon_Anual)=Inicio_Teste_Datas
colnames(Comparativo_RCum_Horizon_Anual)= rownames(Summary_Backtest)
rownames(Comparativo_Volatility_Horizon_Anual)=Inicio_Teste_Datas
colnames(Comparativo_Volatility_Horizon_Anual)= rownames(Summary_Backtest)
rownames(Comparativo_Var_Horizon_Anual)=Inicio_Teste_Datas
colnames(Comparativo_Var_Horizon_Anual)= rownames(Summary_Backtest)
rownames(Comparativo_CVar_Horizon_Anual)=Inicio_Teste_Datas
colnames(Comparativo_CVar_Horizon_Anual)= rownames(Summary_Backtest)
rownames(Comparativo_Sharpe_Horizon_Anual)=Inicio_Teste_Datas
colnames(Comparativo_Sharpe_Horizon_Anual)= rownames(Summary_Backtest)
rownames(Comparativo_Sortino_Horizon_Anual)=Inicio_Teste_Datas
colnames(Comparativo_Sortino_Horizon_Anual)= rownames(Summary_Backtest)
rownames(Comparativo_Beta_Horizon_Anual)=Inicio_Teste_Datas
colnames(Comparativo_Beta_Horizon_Anual)= rownames(Summary_Backtest)
rownames(Comparativo_Alpha_Horizon_Anual)=Inicio_Teste_Datas
colnames(Comparativo_Alpha_Horizon_Anual)= rownames(Summary_Backtest)
rownames(Comparativo_Treynor_Horizon_Anual)=Inicio_Teste_Datas
colnames(Comparativo_Treynor_Horizon_Anual)= rownames(Summary_Backtest)

Comparativo_Rm_Horizon_Anual[is.na(Comparativo_Rm_Horizon_Anual)]=0
Comparativo_Rm_Horizon_Anual[is.infinite(Comparativo_Rm_Horizon_Anual)]=0
save(Comparativo_Rm_Horizon_Anual, file='~/Comparativo_Rm_Horizon_Anual.rda')
Comparativo_Rm_Horizon_Anual2=data.frame(rownames(as.data.frame(Comparativo_Rm_Horizon_Anual)),as.data.frame(Comparativo_Rm_Horizon_Anual))
write_xlsx(as.data.frame(Comparativo_Rm_Horizon_Anual2), "~/Comparativo_Rm_Horizon_Anual.xlsx")

Comparativo_RETORNOS_Horizon_Anual[is.na(Comparativo_RETORNOS_Horizon_Anual)] = 0
tryCatch(
  expr = {
  Comparativo_RETORNOS_Horizon_Anual=as.matrix(Comparativo_RETORNOS_Horizon_Anual)
  Comparativo_RETORNOS_Horizon_Anual[is.infinite(Comparativo_RETORNOS_Horizon_Anual)]=0
})
save(Comparativo_RETORNOS_Horizon_Anual, file='~/Comparativo_RETORNOS_Horizon_Anual.rda')
Comparativo_RETORNOS_Horizon_Anual2=data.frame(rownames(as.data.frame(Comparativo_RETORNOS_Horizon_Anual)),as.data.frame(Comparativo_RETORNOS_Horizon_Anual))
write_xlsx(as.data.frame(Comparativo_RETORNOS_Horizon_Anual2), "~/Comparativo_RETORNOS_Horizon_Anual.xlsx")

Comparativo_RCum_Horizon_Anual[is.na(Comparativo_RCum_Horizon_Anual)]=0
Comparativo_RCum_Horizon_Anual[is.infinite(Comparativo_RCum_Horizon_Anual)]=0
save(Comparativo_RCum_Horizon_Anual, file='~/Comparativo_RCum_Horizon_Anual.rda')
Comparativo_RCum_Horizon_Anual2=data.frame(rownames(as.data.frame(Comparativo_RCum_Horizon_Anual)),as.data.frame(Comparativo_RCum_Horizon_Anual))
write_xlsx(as.data.frame(Comparativo_RCum_Horizon_Anual2), "~/Comparativo_RCum_Horizon_Anual.xlsx")

Comparativo_Volatility_Horizon_Anual[is.na(Comparativo_Volatility_Horizon_Anual)] = 0
Comparativo_Volatility_Horizon_Anual[is.infinite(Comparativo_Volatility_Horizon_Anual)] = 0
save(Comparativo_Volatility_Horizon_Anual, file='~/Comparativo_Volatility_Horizon_Anual.rda')
Comparativo_Volatility_Horizon_Anual2=data.frame(rownames(as.data.frame(Comparativo_Volatility_Horizon_Anual)),as.data.frame(Comparativo_Volatility_Horizon_Anual))
write_xlsx(as.data.frame(Comparativo_Volatility_Horizon_Anual2), "~/Comparativo_Volatility_Horizon_Anual.xlsx")

Comparativo_Var_Horizon_Anual[is.na(Comparativo_Var_Horizon_Anual)]=0
Comparativo_Var_Horizon_Anual[is.infinite(Comparativo_Var_Horizon_Anual)]=0
save(Comparativo_Var_Horizon_Anual, file='~/Comparativo_Var_Horizon_Anual.rda')
Comparativo_Var_Horizon_Anual2=data.frame(rownames(as.data.frame(Comparativo_Var_Horizon_Anual)),as.data.frame(Comparativo_Var_Horizon_Anual))
write_xlsx(as.data.frame(Comparativo_Var_Horizon_Anual2), "~/Comparativo_Var_Horizon_Anual.xlsx")

Comparativo_CVar_Horizon_Anual[is.na(Comparativo_CVar_Horizon_Anual)]=0
Comparativo_CVar_Horizon_Anual[is.infinite(Comparativo_CVar_Horizon_Anual)]=0
save(Comparativo_CVar_Horizon_Anual, file='~/Comparativo_CVar_Horizon_Anual.rda')
Comparativo_CVar_Horizon_Anual2=data.frame(rownames(as.data.frame(Comparativo_CVar_Horizon_Anual)),as.data.frame(Comparativo_CVar_Horizon_Anual))
write_xlsx(as.data.frame(Comparativo_CVar_Horizon_Anual2), "~/Comparativo_CVar_Horizon_Anual.xlsx")

Comparativo_Sharpe_Horizon_Anual[is.na(Comparativo_Sharpe_Horizon_Anual)]=0
Comparativo_Sharpe_Horizon_Anual[is.infinite(Comparativo_Sharpe_Horizon_Anual)]=0
save(Comparativo_Sharpe_Horizon_Anual, file='~/Comparativo_Sharpe_Horizon_Anual.rda')
Comparativo_Sharpe_Horizon_Anual2=data.frame(rownames(as.data.frame(Comparativo_Sharpe_Horizon_Anual)),as.data.frame(Comparativo_Sharpe_Horizon_Anual))
write_xlsx(as.data.frame(Comparativo_Sharpe_Horizon_Anual2), "~/Comparativo_Sharpe_Horizon_Anual.xlsx")

Comparativo_Sortino_Horizon_Anual[is.na(Comparativo_Sortino_Horizon_Anual)]=0
Comparativo_Sortino_Horizon_Anual[is.infinite(Comparativo_Sortino_Horizon_Anual)]=0
save(Comparativo_Sortino_Horizon_Anual, file='~/Comparativo_Sortino_Horizon_Anual.rda')
Comparativo_Sortino_Horizon_Anual2=data.frame(rownames(as.data.frame(Comparativo_Sortino_Horizon_Anual)),as.data.frame(Comparativo_Sortino_Horizon_Anual))
write_xlsx(as.data.frame(Comparativo_Sortino_Horizon_Anual2), "~/Comparativo_Sortino_Horizon_Anual.xlsx")

Comparativo_Beta_Horizon_Anual[is.na(Comparativo_Beta_Horizon_Anual)]=0
Comparativo_Beta_Horizon_Anual[is.infinite(Comparativo_Beta_Horizon_Anual)]=0
save(Comparativo_Beta_Horizon_Anual, file='~/Comparativo_Beta_Horizon_Anual.rda')
Comparativo_Beta_Horizon_Anual2=data.frame(rownames(as.data.frame(Comparativo_Beta_Horizon_Anual)),as.data.frame(Comparativo_Beta_Horizon_Anual))
write_xlsx(as.data.frame(Comparativo_Beta_Horizon_Anual2), "~/Comparativo_Beta_Horizon_Anual.xlsx")

Comparativo_Alpha_Horizon_Anual[is.na(Comparativo_Alpha_Horizon_Anual)]=0
Comparativo_Alpha_Horizon_Anual[is.infinite(Comparativo_Alpha_Horizon_Anual)]=0
save(Comparativo_Alpha_Horizon_Anual, file='~/Comparativo_Alpha_Horizon_Anual.rda')
Comparativo_Alpha_Horizon_Anual2=data.frame(rownames(as.data.frame(Comparativo_Alpha_Horizon_Anual)),as.data.frame(Comparativo_Alpha_Horizon_Anual))
write_xlsx(as.data.frame(Comparativo_Alpha_Horizon_Anual2), "~/Comparativo_Alpha_Horizon_Anual.xlsx")

Comparativo_Treynor_Horizon_Anual[is.na(Comparativo_Treynor_Horizon_Anual)]=0
Comparativo_Treynor_Horizon_Anual[is.infinite(Comparativo_Treynor_Horizon_Anual)]=0
save(Comparativo_Treynor_Horizon_Anual, file='~/Comparativo_Treynor_Horizon_Anual.rda')
Comparativo_Treynor_Horizon_Anual2=data.frame(rownames(as.data.frame(Comparativo_Treynor_Horizon_Anual)),as.data.frame(Comparativo_Treynor_Horizon_Anual))
write_xlsx(as.data.frame(Comparativo_Treynor_Horizon_Anual2), "~/Comparativo_Treynor_Horizon_Anual.xlsx")

save(i,file='~/i.rda')
Continue_from=Specific_Dates[i+1]
save(Continue_from,file='~/Continue_from.rda')
}
View(Comparativo_RETORNOS_Horizon_Anual)
################################################################################

#########################
Weights_Investment_Horizon(Portfolio='MF_EQ')
Weights_Investment_Horizon(Portfolio='MF_MKW')
Weights_Investment_Horizon(Portfolio='MKW')
Weights_Investment_Horizon(Portfolio='ANNt_EQ')
Weights_Investment_Horizon(Portfolio='ANNt_MKW')
Weights_Investment_Horizon(Portfolio='MF_Sharpe')
Weights_Investment_Horizon(Portfolio='ANNt_Sharpe')
Weights_Investment_Horizon(Portfolio='Sharpe')
if(ANNt_Prob[1]=='Yes'){
  Weights_Investment_Horizon(Portfolio='ANNt_MAX')
  Weights_Investment_Horizon(Portfolio='ANNt_PROB')
}
t_Test_Diff_Mean_Portfolios(Ratio="Sortino", Ratio2="Var", Model=1,
                            Type_Test=Type_Test)
t_Test_Diff_Mean_Portfolios(Ratio="RCum", Ratio2="Annualized_Volatility", Model=1,
                            Type_Test=Type_Test)
t_Test_Diff_Mean_Portfolios(Ratio="Annualized_Returns", Ratio2="Var", Model=1,
                            Type_Test=Type_Test)
t_Test_Diff_Mean_Portfolios(Ratio="Sharpe", Ratio2="Var", Model=1,
                            Type_Test=Type_Test)
t_Test_Diff_Mean_Portfolios(Ratio="Sharpe", Ratio2="Var", Model=2,
                            Type_Test=Type_Test)
t_Test_Diff_Mean_Portfolios(Ratio="Sharpe", Ratio2="Var", Model=1,
                            Type_Test=Type_Test)
t_Test_Diff_Mean_Portfolios(Ratio="Alpha", Ratio2="Beta", Model=1,
                            Type_Test=Type_Test)
t_Test_Diff_Mean_Portfolios(Ratio="Treynor", Ratio2="CVar", Model=1,
                            Type_Test=Type_Test)
t_Test_Diff_Mean_Portfolios(Ratio="Rm", Ratio2="CVar", Model=1,
                            Type_Test=Type_Test)

t_Sharpe_Ledoit_Wolf_Portfolios(Model=1)

Plot_Ratio_Horizon(Ratio="Annualized_Returns")
Plot_Ratio_Horizon(Ratio="Annualized_Volatility")
Plot_Ratio_Horizon(Ratio="Rm")
Plot_Ratio_Horizon(Ratio="RCum")
Plot_Ratio_Horizon(Ratio="CVar")
Plot_Ratio_Horizon(Ratio="Var")
Plot_Ratio_Horizon(Ratio="Beta")
Plot_Ratio_Horizon(Ratio="Alpha")
Plot_Ratio_Horizon(Ratio="Sharpe")
Plot_Ratio_Horizon(Ratio="Sortino")
Plot_Ratio_Horizon(Ratio="Treynor")
Turnovers('Alls', ANNt_Prob=ANNt_Prob)



#########################
###Gráfico Comparativo dos Retornos Acumulados das Carteiras

Plot_Returns_Annualized_Horizon <-function(ANNt_Prob){
  load('~/Comparativo_RETORNOS_Horizon_Anual.rda')
  Comparativo_RETORNOS_Horizon_Anual=as.data.frame(Comparativo_RETORNOS_Horizon_Anual)

  options(warn=-1)
  Eixo_X = rownames(Comparativo_RETORNOS_Horizon_Anual[,1])
  nline = nrow(Comparativo_RETORNOS_Horizon_Anual)
  Comparativo_RETORNOS_Horizon_Anual = Comparativo_RETORNOS_Horizon_Anual[rev(seq_len(nrow(Comparativo_RETORNOS_Horizon_Anual))),]
  Comparativo_RETORNOS_Horizon_Anual = as.data.frame(Comparativo_RETORNOS_Horizon_Anual)
  nline = nrow(Comparativo_RETORNOS_Horizon_Anual)


Until_Date=rownames(Comparativo_RETORNOS_Horizon_Anual)[nrow(Comparativo_RETORNOS_Horizon_Anual)]
#Comparativo_RETORNOS_Horizon_Anual=Comparativo_RETORNOS_Horizon_Anual
#  Corte=as.numeric(nrow(as.data.frame(Comparativo_RETORNOS_Horizon_Anual)))

if(Until_Date ==('')){
  #Until_Date = Final_Date_Testing
  Until_Date = rownames(Comparativo_RETORNOS_Horizon_Anual[nrow(Comparativo_RETORNOS_Horizon_Anual),])
}

if(length(which(rownames(Comparativo_RETORNOS_Horizon_Anual)==Until_Date))==0){
  while(length(which(rownames(Comparativo_RETORNOS_Horizon_Anual)==Until_Date))==0){
    dia=as.Date(Until_Date)
    new_day=dia-1
    Until_Date = as.character(new_day)
  }
}

Corte= which(rownames(as.data.frame(Comparativo_RETORNOS_Horizon_Anual))==as.Date(Until_Date))
Coparativo_Backup = Comparativo_RETORNOS_Horizon_Anual
Comparativo_RETORNOS_Horizon_Anual=Comparativo_RETORNOS_Horizon_Anual[1:Corte,]

load('~/RM.rda')
if (ANNt_Prob[1]=='No'){
png(file="~/Graphic_Cumuative_Returns_Inv.png", width=1920, height=1920, res=296, family = "A")
par(#mfrow=c(2,2),
  #mar=c(2,2,2,2),
  oma=c(1,2,1,1))

library("ggplot2")
windowsFonts(A=windowsFont("Times New Roman"))
par(family="A", cex=0.8)

Eixo = c(1:nrow(Comparativo_RETORNOS_Horizon_Anual))
Eixo_X = rownames(as.data.frame(Comparativo_RETORNOS_Horizon_Anual))
Comparativo_RETORNOS_Horizon_Anual2 = as.data.frame(Comparativo_RETORNOS_Horizon_Anual)
#Eixo_X2 = c(1,
#            round(nrow(Comparativo_RETORNOS_Horizon_Anual)/4,0),
#            round(nrow(Comparativo_RETORNOS_Horizon_Anual)/2,0),
#            round(nrow(Comparativo_RETORNOS_Horizon_Anual)*3/4,0),
#            nrow(Comparativo_RETORNOS_Horizon_Anual))
if(nrow(Comparativo_RETORNOS_Horizon_Anual)>12) {Eixo_X2 = c(1, 5, 10, 15, 20, 25, 30)
#} else{Eixo_X2 = c(1, 50, 100, 149)}
} else{
  if(nrow(Comparativo_RETORNOS_Horizon_Anual)>6) {Eixo_X2 = c(1, 3, 5, 7, 9, 11, 13)
  }else{Eixo_X2 = c(1:nrow(Comparativo_RETORNOS_Horizon_Anual))}}
Eixo_X3 = rownames(Comparativo_RETORNOS_Horizon_Anual2[Eixo_X2,])
Eixo_X3 = str_replace(Eixo_X3,"NA","")
Inicio_data = rownames(Comparativo_RETORNOS_Horizon_Anual2[1,])
Fim_data = rownames(Comparativo_RETORNOS_Horizon_Anual2[nrow(Comparativo_RETORNOS_Horizon_Anual2),])
#Fim_data = "2023-03-16"
TestComparativo_RETORNOS_Horizon_Anual = cbind(as.data.frame(Comparativo_RETORNOS_Horizon_Anual), Eixo)

Retornos=TestComparativo_RETORNOS_Horizon_Anual[,1]
Periodos=TestComparativo_RETORNOS_Horizon_Anual$Eixo
s = TestComparativo_RETORNOS_Horizon_Anual$MARKOWITZ
u = TestComparativo_RETORNOS_Horizon_Anual$SHARPE
h = TestComparativo_RETORNOS_Horizon_Anual$MF_EQ
z = TestComparativo_RETORNOS_Horizon_Anual$MF_MKW
p = TestComparativo_RETORNOS_Horizon_Anual$MF_SHARPE
w = TestComparativo_RETORNOS_Horizon_Anual$ANNt_EQ
t = TestComparativo_RETORNOS_Horizon_Anual$ANNt_MKW
q = TestComparativo_RETORNOS_Horizon_Anual$ANNt_SHARPE
plot(Periodos, Retornos,
     type ="l",
     xaxt = "n",
     ylab = "Annualized Returns",
     xlab = "Period",
     las =1,
     #xaxp = c(1,nline, 5),
     ylim = c(min(Comparativo_RETORNOS_Horizon_Anual), max(Comparativo_RETORNOS_Horizon_Anual)))
lines(s, col = c("brown"))
lines(u, col = c("gray"))
lines(h, col = c("yellow"))
lines(z, col = c("red"))
lines(p, col = c("purple"))
lines(w, col = c("blue"))
lines(t, col = c("green"))
lines(q, col = c("darkgreen"))
axis(1, at=(Eixo_X2), label = Eixo_X3)
axis(4, las=1)
#abline(h=-0.4, lty=3)
#abline(h=-0.2, lty=3)
#abline(h= 0.0, lty=3)
#abline(h= 0.2, lty=3)
#abline(h= 0.4, lty=3)
#abline(h= 0.6, lty=3)
#abline(h= 0.8, lty=3)
#abline(v=nline/1, lty=3)
#abline(v=nline/2, lty=3)
#abline(v=nline*3/4, lty=3)
#abline(v=nline/4, lty=3)
#abline(v=1, lty=3)
grid(nx = NULL, ny = NULL, lty =3, lwd = 1, col = "gray")
#title(main = "Carteiras RNAt e MF-DFA com 5 Ativos", font.main = 1, line = 1.5)
#title(main = paste("Comparativo_RETORNOS_Horizon_Anual           ",
#                 xlab= Inicio_data,"/", xlab= Fim_data), font.main=1, line=1.5)
title(paste("Annualized Returns over the ",RM," Investment Horizon:", N_Assets, "Assets"))
#title(main = paste(
# xlab= Inicio_data,"/", xlab= Fim_data),
#line = 0.5,
#cex = 0.5,
#font.main = 1)


## Contador de vit?rias Buffet
Contador_MF_DFA = matrix(nrow=149)
legend("topleft",
       #"bottomright",
       legend = c(RM, "MARKOWITZ", "SHARPE", "MF_EQ", "MF_MKW", "MF_SHARPE",
                  "ANNt_EQ",
                  "ANNt_MKW", "ANNt_SHARPE"),
       cex = 0.8,
       lty = 1,
       #bty = "o",
       bty = "n",
       lwd = 3,
       col = c("black", "brown", "gray", "yellow", "red",
               "purple","blue",
               "green",
               "darkgreen"))


dev.off()
################################################################################
#Presentation
par(#mfrow=c(2,2),
  #mar=c(2,2,2,2),
  oma=c(1,1,1,1))

library("ggplot2")
windowsFonts(A=windowsFont("Times New Roman"))
par(family="A", cex=0.8)

Eixo = c(1:nrow(Comparativo_RETORNOS_Horizon_Anual))
Eixo_X = rownames(as.data.frame(Comparativo_RETORNOS_Horizon_Anual))
Comparativo_RETORNOS_Horizon_Anual2 = as.data.frame(Comparativo_RETORNOS_Horizon_Anual)
#Eixo_X2 = c(1,
#            round(nrow(Comparativo_RETORNOS_Horizon_Anual)/4,0),
#            round(nrow(Comparativo_RETORNOS_Horizon_Anual)/2,0),
#            round(nrow(Comparativo_RETORNOS_Horizon_Anual)*3/4,0),
#            nrow(Comparativo_RETORNOS_Horizon_Anual))
if(nrow(Comparativo_RETORNOS_Horizon_Anual)>12) {Eixo_X2 = c(1, 5, 10, 15, 20, 25, 30)
#} else{Eixo_X2 = c(1, 50, 100, 149)}
} else{
  if(nrow(Comparativo_RETORNOS_Horizon_Anual)>6) {Eixo_X2 = c(1, 3, 5, 7, 9, 11, 13)
  }else{Eixo_X2 = c(1:nrow(Comparativo_RETORNOS_Horizon_Anual))}}
Eixo_X3 = rownames(Comparativo_RETORNOS_Horizon_Anual2[Eixo_X2,])
Eixo_X3 = str_replace(Eixo_X3,"NA","")
Inicio_data = rownames(Comparativo_RETORNOS_Horizon_Anual2[1,])
Fim_data = rownames(Comparativo_RETORNOS_Horizon_Anual2[nrow(Comparativo_RETORNOS_Horizon_Anual2),])
#Fim_data = "2023-03-16"
TestComparativo_RETORNOS_Horizon_Anual = cbind(as.data.frame(Comparativo_RETORNOS_Horizon_Anual), Eixo)
Retornos=TestComparativo_RETORNOS_Horizon_Anual[,1]
Periodos=TestComparativo_RETORNOS_Horizon_Anual$Eixo
s = TestComparativo_RETORNOS_Horizon_Anual$MARKOWITZ
u = TestComparativo_RETORNOS_Horizon_Anual$SHARPE
h = TestComparativo_RETORNOS_Horizon_Anual$MF_EQ
z = TestComparativo_RETORNOS_Horizon_Anual$MF_MKW
p = TestComparativo_RETORNOS_Horizon_Anual$MF_SHARPE
w = TestComparativo_RETORNOS_Horizon_Anual$ANNt_EQ
t = TestComparativo_RETORNOS_Horizon_Anual$ANNt_MKW
q = TestComparativo_RETORNOS_Horizon_Anual$ANNt_SHARPE
plot(Periodos, Retornos,
     type ="l",
     xaxt = "n",
     ylab = "Annualized Returns",
     xlab = "Period",
     las =1,
     lwd =2,
     #xaxp = c(1,nline, 5),
     ylim = c(min(Comparativo_RETORNOS_Horizon_Anual), max(Comparativo_RETORNOS_Horizon_Anual)))
lines(s, col = c("brown"), lwd=2)
lines(u, col = c("gray"), lwd=2)
lines(h, col = c("yellow"), lwd=2)
lines(z, col = c("red"), lwd=2)
lines(p, col = c("purple"), lwd=2)
lines(w, col = c("blue"), lwd=2)
lines(t, col = c("green"), lwd=2)
lines(q, col = c("darkgreen"), lwd=2)
axis(1, at=(Eixo_X2), label = Eixo_X3)
axis(4, las=1)
#abline(h=-0.4, lty=3)
#abline(h=-0.2, lty=3)
#abline(h= 0.0, lty=3)
#abline(h= 0.2, lty=3)
#abline(h= 0.4, lty=3)
#abline(h= 0.6, lty=3)
#abline(h= 0.8, lty=3)
#abline(v=nline/1, lty=3)
#abline(v=nline/2, lty=3)
#abline(v=nline*3/4, lty=3)
#abline(v=nline/4, lty=3)
#abline(v=1, lty=3)
grid(nx = NULL, ny = NULL, lty =3, lwd = 1, col = "gray")
#title(main = "Carteiras RNAt e MF-DFA com 5 Ativos", font.main = 1, line = 1.5)
#title(main = paste("Comparativo_RETORNOS_Horizon_Anual           ",
#                 xlab= Inicio_data,"/", xlab= Fim_data), font.main=1, line=1.5)
title(paste("Annualized Returns over the ",RM," Investment Horizon:", N_Assets, "Assets"))
#title(main = paste(
# xlab= Inicio_data,"/", xlab= Fim_data),
#line = 0.5,
#cex = 0.5,
#font.main = 1)


## Contador de vit?rias Buffet
Contador_MF_DFA = matrix(nrow=149)
legend("topleft",
       #"bottomright",
       legend = c(RM, "MARKOWITZ", "SHARPE","MF_EQ", "MF_MKW", "MF_SHARPE",
                  "ANNt_EQ",
                  "ANNt_MKW", "ANNt_SHARPE"),
       cex = 0.6,
       lty = 1,
       #bty = "o",
       bty = "n",
       lwd = 3,
       col = c("black", "brown", "gray", "yellow", "red",
               "purple",
               "blue",
               "green",
               "darkgreen"))

} else {
  ##########################################################################
  ### With ANNt_Prob
  ##########################################################################
  load('~/Type_ANN.rda')
  Legend_position=c('topleft')
  ANN_EQ = paste(Type_ANN,'_EQ', sep='')
  ANN_MKW = paste(Type_ANN,'_MKW', sep='')
  ANN_SHARPE = paste(Type_ANN,'_SHARPE', sep='')
  ANN_MAX = paste(Type_ANN,'_MAX', sep='')
  ANN_PROB = paste(Type_ANN,'_PROB', sep='')
  png(file="~/Graphic_Cumulative_Returns_Inv.png", width=1920, height=1920, res=296, family = "A")
  par(#mfrow=c(2,2),
    #mar=c(2,2,2,2),
    oma=c(1,2,1,1))

  library("ggplot2")
  windowsFonts(A=windowsFont("Times New Roman"))
  par(family="A", cex=0.8)

  Eixo = c(1:nrow(Comparativo_RETORNOS_Horizon_Anual))
  Eixo_X = rownames(as.data.frame(Comparativo_RETORNOS_Horizon_Anual))
  Comparativo_RETORNOS_Horizon_Anual2 = as.data.frame(Comparativo_RETORNOS_Horizon_Anual)
  #Eixo_X2 = c(1,
  #            round(nrow(Comparativo_RETORNOS_Horizon_Anual)/4,0),
  #            round(nrow(Comparativo_RETORNOS_Horizon_Anual)/2,0),
  #            round(nrow(Comparativo_RETORNOS_Horizon_Anual)*3/4,0),
  #            nrow(Comparativo_RETORNOS_Horizon_Anual))
  if(nrow(Comparativo_RETORNOS_Horizon_Anual)>12) {Eixo_X2 = c(1, 5, 10, 15, 20, 25, 30)
  #} else{Eixo_X2 = c(1, 50, 100, 149)}
  } else{
    if(nrow(Comparativo_RETORNOS_Horizon_Anual)>6) {Eixo_X2 = c(1, 3, 5, 7, 9, 11, 13)
    }else{Eixo_X2 = c(1:nrow(Comparativo_RETORNOS_Horizon_Anual))}}
  Eixo_X3 = rownames(Comparativo_RETORNOS_Horizon_Anual2[Eixo_X2,])
  Eixo_X3 = str_replace(Eixo_X3,"NA","")
  Inicio_data = rownames(Comparativo_RETORNOS_Horizon_Anual2[1,])
  Fim_data = rownames(Comparativo_RETORNOS_Horizon_Anual2[nrow(Comparativo_RETORNOS_Horizon_Anual2),])
  #Fim_data = "2023-03-16"
  TestComparativo_RETORNOS_Horizon_Anual = cbind(as.data.frame(Comparativo_RETORNOS_Horizon_Anual), Eixo)
  Retornos=TestComparativo_RETORNOS_Horizon_Anual[,1]
  Periodos=TestComparativo_RETORNOS_Horizon_Anual$Eixo
  s = TestComparativo_RETORNOS_Horizon_Anual$MARKOWITZ
  u = TestComparativo_RETORNOS_Horizon_Anual$SHARPE
  h = TestComparativo_RETORNOS_Horizon_Anual$MF_EQ
  z = TestComparativo_RETORNOS_Horizon_Anual$MF_MKW
  p = TestComparativo_RETORNOS_Horizon_Anual$MF_SHARPE
  w = TestComparativo_RETORNOS_Horizon_Anual$ANNt_EQ
  t = TestComparativo_RETORNOS_Horizon_Anual$ANNt_MKW
  q = TestComparativo_RETORNOS_Horizon_Anual$ANNt_SHARPE
  b = TestComparativo_RETORNOS_Horizon_Anual$ANNt_MAX
  c = TestComparativo_RETORNOS_Horizon_Anual$ANNt_PROB
  plot(Periodos, Retornos,
       family="A",
       type ="l",
       xaxt = "n",
       ylab = "Cumulative Returns",
       xlab = "Period",
       las =1,
       #xaxp = c(1,nline, 5),
       ylim = c(min(Comparativo_RETORNOS_Horizon_Anual), max(Comparativo_RETORNOS_Horizon_Anual)))
  lines(s, col = c("brown"))
  lines(u, col = c("gray"))
  lines(h, col = c("yellow"))
  lines(z, col = c("red"))
  lines(p, col = c("purple"))
  lines(w, col = c("blue"))
  lines(t, col = c("green"))
  lines(q, col = c("darkgreen"))
  lines(b, col = c("black"), lty=3, lwd=2)
  lines(c, col = c("black"), lty=5, lwd=2)
  axis(1, at=(Eixo_X2), label = Eixo_X3)
  axis(4, las=1)
  #abline(h=-0.4, lty=3)
  #abline(h=-0.2, lty=3)
  #abline(h= 0.0, lty=3)
  #abline(h= 0.2, lty=3)
  #abline(h= 0.4, lty=3)
  #abline(h= 0.6, lty=3)
  #abline(h= 0.8, lty=3)
  #abline(v=nline/1, lty=3)
  #abline(v=nline/2, lty=3)
  #abline(v=nline*3/4, lty=3)
  #abline(v=nline/4, lty=3)
  #abline(v=1, lty=3)
  grid(nx = NULL, ny = NULL, lty =3, lwd = 1, col = "gray")
  #title(main = "Carteiras RNAt e MF-DFA com 5 Ativos", font.main = 1, line = 1.5)
  #title(main = paste("Comparativo           ",
  #                 xlab= Inicio_data,"/", xlab= Fim_data), font.main=1, line=1.5)
  title(paste("ANNt and Others Portfolios for the ",RM,":", N_Assets, "Assets"))
  #title(main = paste(
  # xlab= Inicio_data,"/", xlab= Fim_data),
  #line = 0.5,
  #cex = 0.5,
  #font.main = 1)


  ## Contador de vit?rias Buffet
  Contador_MF_DFA = matrix(nrow=149)
  legend(paste(Legend_position),
         #"bottomright",
         legend = c(RM, "MARKOWITZ", "SHARPE", "MF_EQ", "MF_MKW", "MF_SHARPE",
                    ANN_EQ,
                    ANN_MKW, ANN_SHARPE, ANN_MAX, ANN_PROB),
         cex = 0.6,
         lty = c(1,1,1,1,1,1,1,1,1,3,5),
         #bty = "o",
         bty = "n",
         lwd = 3,
         col = c("black", "brown", "gray", "yellow", "red",
                 "purple",
                 "blue",
                 "green",
                 "darkgreen", "black",'black'))


  dev.off()
  ################################################################################
  #Presentation
  par(#mfrow=c(2,2),
    #mar=c(2,2,2,2),
    oma=c(1,1,1,1))

  library("ggplot2")
  windowsFonts(A=windowsFont("Times New Roman"))
  par(family="A", cex=0.8)

  Eixo = c(1:nrow(Comparativo_RETORNOS_Horizon_Anual))
  Eixo_X = rownames(as.data.frame(Comparativo_RETORNOS_Horizon_Anual))
  Comparativo_RETORNOS_Horizon_Anual2 = as.data.frame(Comparativo_RETORNOS_Horizon_Anual)
  #Eixo_X2 = c(1,
  #            round(nrow(Comparativo_RETORNOS_Horizon_Anual)/4,0),
  #            round(nrow(Comparativo_RETORNOS_Horizon_Anual)/2,0),
  #            round(nrow(Comparativo_RETORNOS_Horizon_Anual)*3/4,0),
  #            nrow(Comparativo_RETORNOS_Horizon_Anual))
  if(nrow(Comparativo_RETORNOS_Horizon_Anual)>12) {Eixo_X2 = c(1, 5, 10, 15, 20, 25, 30)
  #} else{Eixo_X2 = c(1, 50, 100, 149)}
  } else{
    if(nrow(Comparativo_RETORNOS_Horizon_Anual)>6) {Eixo_X2 = c(1, 3, 5, 7, 9, 11, 13)
    }else{Eixo_X2 = c(1:nrow(Comparativo_RETORNOS_Horizon_Anual))}}
  Eixo_X3 = rownames(Comparativo_RETORNOS_Horizon_Anual2[Eixo_X2,])
  Eixo_X3 = str_replace(Eixo_X3,"NA","")
  Inicio_data = rownames(Comparativo_RETORNOS_Horizon_Anual2[1,])
  Fim_data = rownames(Comparativo_RETORNOS_Horizon_Anual2[nrow(Comparativo_RETORNOS_Horizon_Anual2),])
  #Fim_data = "2023-03-16"
  TestComparativo_RETORNOS_Horizon_Anual = cbind(as.data.frame(Comparativo_RETORNOS_Horizon_Anual), Eixo)
  Retornos=TestComparativo_RETORNOS_Horizon_Anual[,1]
  Periodos=TestComparativo_RETORNOS_Horizon_Anual$Eixo
  s = TestComparativo_RETORNOS_Horizon_Anual$MARKOWITZ
  u = TestComparativo_RETORNOS_Horizon_Anual$SHARPE
  h = TestComparativo_RETORNOS_Horizon_Anual$MF_EQ
  z = TestComparativo_RETORNOS_Horizon_Anual$MF_MKW
  p = TestComparativo_RETORNOS_Horizon_Anual$MF_SHARPE
  w = TestComparativo_RETORNOS_Horizon_Anual$ANNt_EQ
  t = TestComparativo_RETORNOS_Horizon_Anual$ANNt_MKW
  q = TestComparativo_RETORNOS_Horizon_Anual$ANNt_SHARPE
  b = TestComparativo_RETORNOS_Horizon_Anual$ANNt_MAX
  c = TestComparativo_RETORNOS_Horizon_Anual$ANNt_PROB
  plot(Periodos, Retornos,
       family="A",
       type ="l",
       xaxt = "n",
       ylab = "Cumulative Returns",
       xlab = "Period",
       las =1,
       #xaxp = c(1,nline, 5),
       ylim = c(min(Comparativo_RETORNOS_Horizon_Anual), max(Comparativo_RETORNOS_Horizon_Anual)))
  lines(s, col = c("brown"))
  lines(u, col = c("gray"))
  lines(h, col = c("yellow"))
  lines(z, col = c("red"))
  lines(p, col = c("purple"))
  lines(w, col = c("blue"))
  lines(t, col = c("green"))
  lines(q, col = c("darkgreen"))
  lines(b, col = c("black"), lty=3, lwd=2)
  lines(c, col = c("black"), lty=5, lwd=2)
  axis(1, at=(Eixo_X2), label = Eixo_X3)
  axis(4, las=1)
  #abline(h=-0.4, lty=3)
  #abline(h=-0.2, lty=3)
  #abline(h= 0.0, lty=3)
  #abline(h= 0.2, lty=3)
  #abline(h= 0.4, lty=3)
  #abline(h= 0.6, lty=3)
  #abline(h= 0.8, lty=3)
  #abline(v=nline/1, lty=3)
  #abline(v=nline/2, lty=3)
  #abline(v=nline*3/4, lty=3)
  #abline(v=nline/4, lty=3)
  #abline(v=1, lty=3)
  grid(nx = NULL, ny = NULL, lty =3, lwd = 1, col = "gray")
  #title(main = "Carteiras RNAt e MF-DFA com 5 Ativos", font.main = 1, line = 1.5)
  #title(main = paste("Comparativo           ",
  #                 xlab= Inicio_data,"/", xlab= Fim_data), font.main=1, line=1.5)
  title(paste("ANNt and Others Portfolios for the ",RM,":", N_Assets, "Assets"))
  #title(main = paste(
  # xlab= Inicio_data,"/", xlab= Fim_data),
  #line = 0.5,
  #cex = 0.5,
  #font.main = 1)


  ## Contador de vit?rias Buffet
  Contador_MF_DFA = matrix(nrow=149)
  legend(paste(Legend_position),
         #"bottomright",
         legend = c(RM, "MARKOWITZ", "SHARPE", "MF_EQ", "MF_MKW", "MF_SHARPE",
                    ANN_EQ,
                    ANN_MKW, ANN_SHARPE, ANN_MAX, ANN_PROB),
         cex = 0.6,
         lty = c(1,1,1,1,1,1,1,1,1,3,5),
         #bty = "o",
         bty = "n",
         lwd = 3,
         col = c("black", "brown", "gray", "yellow", "red",
                 "purple",
                 "blue",
                 "green",
                 "darkgreen", "black",'black'))
  save(Until_Date, file="~/Until_Date.rda")

  ##########################################################################
}

save(Until_Date, file="~/Until_Date.rda")
}
load('~/ANNt_Prob.rda')
Plot_Returns_Annualized_Horizon(ANNt_Prob=ANNt_Prob)
Plot_Cumulative_Returns_Horizon(From_Date='',Until_Date='', ANNt_Prob=ANNt_Prob[1])
Portfolio_backtesting_Inv('', '', ANNt_Prob=ANNt_Prob[1])
###############################################################################
Cost_transactions(Cost=Cost, ANNt_Prob=ANNt_Prob[1])
Concentration_Diversification(
  Bench_mark=RM,
  Fixed_N=length(Tickers),
  HHI_Cut=HHI_Cut,
  RRR_Cut=RRR_Cut,
  ANNt_Prob=ANNt_Prob[1]
)
Backup_ANNt(Investment='Yes')

}
