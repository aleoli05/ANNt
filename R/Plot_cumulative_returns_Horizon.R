#' Plot_Cumulative_Returns_Horizon
#' Present Cumulative Returns Graph for all investment horizon
#'@param Until_Date if '' is the sys.Date()
#'@param From_Date if '' is the Initial_Date
#'@param Legend_position:
#'topleft;
#'topright;
#'bottomleft;
#'bottomrigh;
#'bottom;
#'top;
#'left;
#'right.
#' @param ANNt_Prob Estimate the ANNt_Prob portfolios. "Yes" or "No". Default is "No".
#'@examples
#'Until_Date <- '2023-09-15'
#'Plot_Cumulative_Returns_Horizon('')


#'@export
Plot_Cumulative_Returns_Horizon <- function(From_Date, Until_Date, Legend_position="topleft", ANNt_Prob='Yes') {

##############################################################################
library (readxl)
library(writexl)
library(stringr)
  load('~/Comparativo_RCum_Horizon_Anual.rda')
  load('~/Return_Cumulative.rda')
  load('~/N_Assets.rda')
  load('~/Final_Date_Testing.rda')
  load('~/RM.rda')
  load('~/Type_ANN.rda')
  ANN_EQ = paste(Type_ANN,'_EQ', sep='')
  ANN_MKW = paste(Type_ANN,'_MKW', sep='')
  ANN_SHARPE = paste(Type_ANN,'_SHARPE', sep='')
  ANN_MAX = paste(Type_ANN,'_MAX', sep='')
  ANN_PROB = paste(Type_ANN,'_PROB', sep='')

  Comparativo_inverso=Comparativo_RCum_Horizon_Anual[nrow(Comparativo_RCum_Horizon_Anual):1,]
  Comparativo=Comparativo_inverso

  if(Until_Date ==('')){
    #Until_Date = Final_Date_Testing
    Comparativo = as.data.frame(Comparativo)
    Until_Date = as.character(rownames(Comparativo[nrow(Comparativo),]))
  }

  if(length(which(rownames(Comparativo)==Until_Date))==0){
    while(length(which(rownames(Comparativo)==Until_Date))==0){
      dia=as.Date(Until_Date)
      new_day=dia-1
      Until_Date = as.character(new_day)
    }
  }
  if(From_Date ==('')){
    #Until_Date = Final_Date_Testing
    Comparativo = as.data.frame(Comparativo)
    From_Date = as.character(rownames(Comparativo[1,]))
  }

  if(length(which(rownames(Comparativo)==From_Date))==0){
    while(length(which(rownames(Comparativo)==From_Date))==0){
      dia=as.Date(From_Date)
      new_day=dia+1
      From_Date = as.character(new_day)
    }
  }

  Corte= which(rownames(as.data.frame(Comparativo))==From_Date)
  Corte2= which(rownames(as.data.frame(Comparativo))==Until_Date)
  Coparativo_Backup = Comparativo
  Comparativo_inverso=Comparativo_inverso[Corte:Corte2,]
  Comparativo=Comparativo[Corte:Corte2,]
#View(Comparativo)
  for (i in (2:nrow(Comparativo))){
    if (Return_Cumulative=='Rebalanced'){
    Comparativo[i,]=((1+Comparativo_inverso[i,]/100)*(1+Comparativo[i-1,]/100)-1)*100
    } else{
    Comparativo[i,]=((1+Comparativo_inverso[i,]/100)^(1/2)*(1+Comparativo[i-1,]/100)-1)*100
    }
  }
Comparativo_inverso = as.data.frame(Comparativo_inverso)
Comparativo_inverso$BEST = colnames(Comparativo_inverso)[max.col(Comparativo_inverso)]
Comparativo_inverso$CUM_BEST = colnames(Comparativo)[max.col(Comparativo)]
View(Comparativo_inverso)

attach(as.data.frame(Comparativo))

  ydev=dev.list()
  if(class(ydev)!="NULL"){
    dev.off()
  }else{print('Starting Plot_Cumulative_Returns_Horizon Command')}
  dev.capabilities()
###Gráfico Comparativo dos Retornos Acumulados das Carteiras

options(warn=-1)
Eixo_X = rownames(Comparativo[,1])
nline = nrow(Comparativo)
Comparativo = as.data.frame(Comparativo)
nline = nrow(Comparativo)



#########################
  #Until_Date=rownames(Comparativo[nrow(Comparativo),])
  #Comparativo=Comparativo
#  Corte=as.numeric(nrow(as.data.frame(Comparativo)))


if (ANNt_Prob[1]=='No'){

png(file="~/Graphic_Cumulative_Returns_Horizon.png", width=1920, height=1920, res=296, family = "A")
par(#mfrow=c(2,2),
  #mar=c(2,2,2,2),
  oma=c(1,2,1,1))

library("ggplot2")
windowsFonts(A=windowsFont("Times New Roman"))
par(family="A", cex=0.8)

Eixo = c(1:nrow(Comparativo))
Eixo_X = rownames(as.data.frame(Comparativo))
Comparativo2 = as.data.frame(Comparativo)
#Eixo_X2 = c(1,
#            round(nrow(Comparativo)/4,0),
#            round(nrow(Comparativo)/2,0),
#            round(nrow(Comparativo)*3/4,0),
#            nrow(Comparativo))
if(nrow(Comparativo)>=600) {Eixo_X2 = c(1, 200, 400, 600, 800, 1000, 1200)
#} else{Eixo_X2 = c(1, 50, 100, 149)}
 }else{
  if(nrow(Comparativo)<600 & nrow(Comparativo)>=300) {Eixo_X2 = c(1, 100, 200, 300, 400, 500, 600)
  }else{
  if(nrow(Comparativo)<300 & nrow(Comparativo)>=100) {Eixo_X2 = c(1, 50, 100, 150, 200, 250, 300)
  }else{
  if(nrow(Comparativo)<100 & nrow(Comparativo)>=50) {Eixo_X2 = c(1, 20, 40, 60, 80, 100)
  }else{
  if(nrow(Comparativo)<50 & nrow(Comparativo)>=25) {Eixo_X2 = c(1, 10, 20, 30, 40, 50)
  }else{
  if(nrow(Comparativo)<25 & nrow(Comparativo)>=10) {Eixo_X2 = c(1,5,10,15,20,25)
  }else{
  if(nrow(Comparativo)<10 & nrow(Comparativo)>=5) {Eixo_X2 = c(1,2,4,6,8,10)
  }else{
        Eixo_X2 = c(1,2,3,4)
  }}}}}}}
Eixo_X3 = rownames(Comparativo2[Eixo_X2,])
Eixo_X3 = str_replace(Eixo_X3,"NA",rownames(Comparativo2[nrow(Comparativo2),]))
Inicio_data = rownames(Comparativo2[1,])
Fim_data = rownames(Comparativo2[nrow(Comparativo2),])
#Fim_data = "2023-03-16"
TestComparativo = cbind(as.data.frame(Comparativo), Eixo)
Retornos=TestComparativo[,1]
Periodos=TestComparativo$Eixo
s = TestComparativo$MARKOWITZ
u = TestComparativo$SHARPE
v = TestComparativo$MF_EQ
z = TestComparativo$MF_MKW
p = TestComparativo$MF_SHARPE
w = TestComparativo$ANNt_EQ
t = TestComparativo$ANNt_MKW
q = TestComparativo$ANNt_SHARPE
plot(Periodos, Retornos,
     family="A",
     type ="l",
     xaxt = "n",
     ylab = "Cumulative Returns",
     xlab = "Period",
     las =1,
     #xaxp = c(1,nline, 5),
     ylim = c(min(Comparativo), max(Comparativo)))
lines(s, col = c("brown"))
lines(u, col = c("gray"))
lines(v, col = c("yellow"))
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
                  ANN_MKW, ANN_SHARPE),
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

Eixo = c(1:nrow(Comparativo))
Eixo_X = rownames(as.data.frame(Comparativo))
Comparativo2 = as.data.frame(Comparativo)
#Eixo_X2 = c(1,
#            round(nrow(Comparativo)/4,0),
#            round(nrow(Comparativo)/2,0),
#            round(nrow(Comparativo)*3/4,0),
#            nrow(Comparativo))
if(nrow(Comparativo)>=600) {Eixo_X2 = c(1, 200, 400, 600, 800, 1000, 1200)
#} else{Eixo_X2 = c(1, 50, 100, 149)}
}else{
  if(nrow(Comparativo)<600 & nrow(Comparativo)>=300) {Eixo_X2 = c(1, 100, 200, 300, 400, 500, 600)
  }else{
    if(nrow(Comparativo)<300 & nrow(Comparativo)>=100) {Eixo_X2 = c(1, 50, 100, 150, 200, 250, 300)
    }else{
      if(nrow(Comparativo)<100 & nrow(Comparativo)>=50) {Eixo_X2 = c(1, 20, 40, 60, 80, 100)
      }else{
        if(nrow(Comparativo)<50 & nrow(Comparativo)>=25) {Eixo_X2 = c(1, 10, 20, 30, 40, 50)
        }else{
          if(nrow(Comparativo)<25 & nrow(Comparativo)>=10) {Eixo_X2 = c(1,5,10,15,20,25)
          }else{
            if(nrow(Comparativo)<10 & nrow(Comparativo)>=5) {Eixo_X2 = c(1,2,4,6,8,10)
            }else{
              Eixo_X2 = c(1,2,3,4)
            }}}}}}}
Eixo_X3 = rownames(Comparativo2[Eixo_X2,])
Eixo_X3 = str_replace(Eixo_X3,"NA",rownames(Comparativo2[nrow(Comparativo2),]))
Inicio_data = rownames(Comparativo2[1,])
Fim_data = rownames(Comparativo2[nrow(Comparativo2),])
#Fim_data = "2023-03-16"
TestComparativo = cbind(as.data.frame(Comparativo), Eixo)
Retornos=TestComparativo[,1]
Periodos=TestComparativo$Eixo
s = TestComparativo$MARKOWITZ
u = TestComparativo$SHARPE
v = TestComparativo$MF_EQ
z = TestComparativo$MF_MKW
p = TestComparativo$MF_SHARPE
w = TestComparativo$ANNt_EQ
t = TestComparativo$ANNt_MKW
q = TestComparativo$ANNt_SHARPE
plot(Periodos, Retornos,
     family="A",
     type ="l",
     xaxt = "n",
     ylab = "Cumulative Returns",
     xlab = "Period",
     las =1,
     #xaxp = c(1,nline, 5),
     ylim = c(min(Comparativo), max(Comparativo)))
lines(s, col = c("brown"))
lines(u, col = c("gray"))
lines(v, col = c("yellow"))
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
                  ANN_MKW, ANN_SHARPE),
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
  png(file="~/Graphic_Cumulative_Returns_Horizon.png", width=1920, height=1920, res=296, family = "A")
  par(#mfrow=c(2,2),
    #mar=c(2,2,2,2),
    oma=c(1,2,1,1))

  library("ggplot2")
  windowsFonts(A=windowsFont("Times New Roman"))
  par(family="A", cex=0.8)

  Eixo = c(1:nrow(Comparativo))
  Eixo_X = rownames(as.data.frame(Comparativo))
  Comparativo2 = as.data.frame(Comparativo)
  #Eixo_X2 = c(1,
  #            round(nrow(Comparativo)/4,0),
  #            round(nrow(Comparativo)/2,0),
  #            round(nrow(Comparativo)*3/4,0),
  #            nrow(Comparativo))
  if(nrow(Comparativo)>=600) {Eixo_X2 = c(1, 200, 400, 600, 800, 1000, 1200)
  #} else{Eixo_X2 = c(1, 50, 100, 149)}
  }else{
    if(nrow(Comparativo)<600 & nrow(Comparativo)>=300) {Eixo_X2 = c(1, 100, 200, 300, 400, 500, 600)
    }else{
      if(nrow(Comparativo)<300 & nrow(Comparativo)>=100) {Eixo_X2 = c(1, 50, 100, 150, 200, 250, 300)
      }else{
        if(nrow(Comparativo)<100 & nrow(Comparativo)>=50) {Eixo_X2 = c(1, 20, 40, 60, 80, 100)
        }else{
          Eixo_X2 = c(1,10,20,30,40,50)
          if(nrow(Comparativo)<50 & nrow(Comparativo)>=25) {Eixo_X2 = c(1, 10, 20, 30, 40, 50)
          }else{
            Eixo_X2 = c(1,5,10,15,20,25)
          }}}}}
  Eixo_X3 = rownames(Comparativo2[Eixo_X2,])
  Eixo_X3 = str_replace(Eixo_X3,"NA",rownames(Comparativo2[nrow(Comparativo2),]))
  Inicio_data = rownames(Comparativo2[1,])
  Fim_data = rownames(Comparativo2[nrow(Comparativo2),])
  #Fim_data = "2023-03-16"
  TestComparativo = cbind(as.data.frame(Comparativo), Eixo)
  Retornos=TestComparativo[,1]
  Periodos=TestComparativo$Eixo
  s = TestComparativo$MARKOWITZ
  u = TestComparativo$SHARPE
  v = TestComparativo$MF_EQ
  z = TestComparativo$MF_MKW
  p = TestComparativo$MF_SHARPE
  w = TestComparativo$ANNt_EQ
  t = TestComparativo$ANNt_MKW
  q = TestComparativo$ANNt_SHARPE
  b = TestComparativo$ANNt_MAX
  c = TestComparativo$ANNt_PROB
  plot(Periodos, Retornos,
       family="A",
       type ="l",
       xaxt = "n",
       ylab = "Cumulative Returns",
       xlab = "Period",
       las =1,
       #xaxp = c(1,nline, 5),
       ylim = c(min(Comparativo), max(Comparativo)))
  lines(s, col = c("brown"))
  lines(u, col = c("gray"))
  lines(v, col = c("yellow"))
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

  Eixo = c(1:nrow(Comparativo))
  Eixo_X = rownames(as.data.frame(Comparativo))
  Comparativo2 = as.data.frame(Comparativo)
  #Eixo_X2 = c(1,
  #            round(nrow(Comparativo)/4,0),
  #            round(nrow(Comparativo)/2,0),
  #            round(nrow(Comparativo)*3/4,0),
  #            nrow(Comparativo))
  if(nrow(Comparativo)>=600) {Eixo_X2 = c(1, 200, 400, 600, 800, 1000, 1200)
  #} else{Eixo_X2 = c(1, 50, 100, 149)}
  }else{
    if(nrow(Comparativo)<600 & nrow(Comparativo)>=300) {Eixo_X2 = c(1, 100, 200, 300, 400, 500, 600)
    }else{
      if(nrow(Comparativo)<300 & nrow(Comparativo)>=100) {Eixo_X2 = c(1, 50, 100, 150, 200, 250, 300)
      }else{
        if(nrow(Comparativo)<100 & nrow(Comparativo)>=50) {Eixo_X2 = c(1, 20, 40, 60, 80, 100)
        }else{
          Eixo_X2 = c(1,10,20,30,40,50)
          if(nrow(Comparativo)<50 & nrow(Comparativo)>=25) {Eixo_X2 = c(1, 10, 20, 30, 40, 50)
          }else{
            Eixo_X2 = c(1,5,10,15,20,25)
          }}}}}
  Eixo_X3 = rownames(Comparativo2[Eixo_X2,])
  Eixo_X3 = str_replace(Eixo_X3,"NA",rownames(Comparativo2[nrow(Comparativo2),]))
  Inicio_data = rownames(Comparativo2[1,])
  Fim_data = rownames(Comparativo2[nrow(Comparativo2),])
  #Fim_data = "2023-03-16"
  TestComparativo = cbind(as.data.frame(Comparativo), Eixo)
  Retornos=TestComparativo[,1]
  Periodos=TestComparativo$Eixo
  s = TestComparativo$MARKOWITZ
  u = TestComparativo$SHARPE
  v = TestComparativo$MF_EQ
  z = TestComparativo$MF_MKW
  p = TestComparativo$MF_SHARPE
  w = TestComparativo$ANNt_EQ
  t = TestComparativo$ANNt_MKW
  q = TestComparativo$ANNt_SHARPE
  b = TestComparativo$ANNt_MAX
  c = TestComparativo$ANNt_PROB
  plot(Periodos, Retornos,
       family="A",
       type ="l",
       xaxt = "n",
       ylab = "Cumulative Returns",
       xlab = "Period",
       las =1,
       #xaxp = c(1,nline, 5),
       ylim = c(min(Comparativo), max(Comparativo)))
  lines(s, col = c("brown"))
  lines(u, col = c("gray"))
  lines(v, col = c("yellow"))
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
detach(as.data.frame(Comparativo))
Comparativo_Acumulado_Inv= Comparativo
Comparativo_Periodico_Inv = Comparativo_inverso
print(round(Comparativo_Acumulado_Inv,2))

Comparativo_Acumulado_Inv2=data.frame(rownames(as.data.frame(Comparativo_Acumulado_Inv)),as.data.frame(Comparativo_Acumulado_Inv))
write_xlsx(as.data.frame(Comparativo_Acumulado_Inv2), "~/Comparativo_Acumulado_Inv.xlsx")
save(Comparativo_Acumulado_Inv, file='~/Comparativo_Acumulado_Inv.rda')

Comparativo_Periodico_Inv2=data.frame(rownames(as.data.frame(Comparativo_Periodico_Inv)),as.data.frame(Comparativo_Periodico_Inv))
write_xlsx(as.data.frame(Comparativo_Periodico_Inv2), "~/Comparativo_Periodico_Inv.xlsx")
save(Comparativo_Periodico_Inv, file='~/Comparativo_Periodico_Inv.rda')

}
