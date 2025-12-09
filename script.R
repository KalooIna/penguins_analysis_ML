library( palmerpenguins )
library( ggplot2 )
library( viridis )
library( plotly )
library( dplyr )
library( nnet )
library( caret )

# url = "https://allisonhorst.github.io/palmerpenguins/"

data( "penguins" )
summary( penguins )
names( penguins )
dim( penguins )
penguins <- na.omit( penguins )
penguins$species <- as.factor( penguins$species )
penguins$island <- as.factor( penguins$island )
penguins$sex <- as.factor( penguins$sex )
# computation of bill_lenxdep_mm
penguins$bill_lenxdep_mm <- penguins$bill_length_mm * penguins$bill_depth_mm

mean( penguins$body_mass_g )
median( penguins$body_mass_g )
penguins[ penguins$body_mass_g > 6000 , ]

# aggregations
aggregate( penguins$body_mass_g ~ penguins$species , data = penguins , mean )
table( penguins$species ,
       penguins$sex )
agg1 <- aggregate( cbind( penguins$bill_length_mm ,
                          penguins$bill_depth_mm )
                   ~ penguins$species ,
                   data = penguins ,
                   FUN = function( x ) c( mean = mean( x ), sd = sd( x )))
names( agg1 ) <- c( "species" , "flipper" , "mass" )
agg1

var( penguins$bill_length_mm )
var( penguins$bill_depth_mm )

# plots
boxplot( penguins$flipper_length_mm )
hist( penguins$body_mass_g )
plot( penguins$bill_length_mm , penguins$flipper_length_mm )
## histogram of body_mass_g
plot_ly(
  data = penguins ,
  x = ~ body_mass_g ,
  type = "histogram" ,
  nbinsx = 10 ,
  marker = list( opacity = 0.75 )
)
## histogram of flipper_length_mm
plot_ly(
  data = penguins ,
  x = ~ flipper_length_mm ,
  type = "histogram" ,
  nbinsx = 10 ,
  marker = list( opacity = 0.75 )
)
## histogram of bill_length_mm
plot_ly(
  data = penguins ,
  x = ~ bill_length_mm ,
  type = "histogram" ,
  nbinsx = 10 ,
  marker = list( opacity = 0.75 )
)
## histogram of bill_depth_mm
plot_ly(
  data = penguins ,
  x = ~ bill_depth_mm ,
  type = "histogram" ,
  nbinsx = 10 ,
  marker = list( opacity = 0.75 )
)
## histogram of bill_lenxdep_mm
plot_ly(
  data = penguins ,
  x = ~ bill_lenxdep_mm ,
  type = "histogram" ,
  nbinsx = 10 ,
  marker = list( opacity = 0.75 )
)
## scatter plot of flipper_length_mm
plot_ly(
  data = penguins ,
  x = ~ body_mass_g ,
  y = ~ flipper_length_mm ,
  type = "scatter" ,
  mode = "markers" ,
  color = ~ species ,
  colors = viridis( 100 ) ,
  symbol = ~ sex ,
  symbols = c( "circle" , "square" ) ,
  marker = list( size = 10 , opacity = 0.7 )
)
## scatter plot of bill_length_mm
plot_ly(
  data = penguins ,
  x = ~ body_mass_g ,
  y = ~ bill_length_mm ,
  type = "scatter" ,
  mode = "markers" ,
  color = ~ species ,
  colors = viridis( 100 ) ,
  symbol = ~ sex ,
  symbols = c( "circle" , "diamond" ) ,
  marker = list( size = 10 , opacity = 0.7 )
)
## scatter plot of bill_depth_mm
plot_ly(
  data = penguins ,
  x = ~ body_mass_g ,
  y = ~ bill_depth_mm ,
  type = "scatter" ,
  mode = "markers" ,
  color = ~ species ,
  colors = viridis( 100 ) ,
  symbol = ~ sex ,
  symbols = c( "circle" , "diamond" ) ,
  marker = list( size = 10 , opacity = 0.7 )
)
## scatter plot of bill_lenxdep_mm
plot_ly(
  data = penguins ,
  x = ~ body_mass_g ,
  y = ~ bill_lenxdep_mm ,
  type = "scatter" ,
  mode = "markers" ,
  color = ~ species ,
  colors = viridis( 100 ) ,
  symbol = ~ sex ,
  symbols = c( "circle" , "diamond" ) ,
  marker = list( size = 10 , opacity = 0.7 )
)
## heatmap of correlation
penguins_num <- penguins %>% select( where( is.numeric ))
corrmat <- cor( penguins_num , use = "complete.obs" )
corr_fig <- plot_ly(
  z = corrmat,
  x = colnames( corrmat ),
  y = rownames( corrmat ),
  type = "heatmap",
  colors = viridis( 100 ) ,
  zmin = -1 ,
  zmax = 1 ,
  text = round( corrmat , 2 ) ,
  texttemplate = "%{text}" ,
  textfont = list( color = "white" )
)
corr_fig <- corr_fig %>% layout(
  title = list( text = "Correlation matrix heatmap" ),
  xaxis = list( title = "", tickangle = - 45 ),
  yaxis = list( title = "" )
)
corr_fig
## heatmap of covariance
covmat <- cov( penguins_num, use = "complete.obs" )
cov_fig <- plot_ly(
  z = covmat,
  x = colnames( covmat ),
  y = rownames( covmat ),
  type = "heatmap",
  colors = viridis( 100 ) ,
  zmin = -1 ,
  zmax = 1 ,
  text = round( covmat , 2 ) ,
  texttemplate = "%{text}" ,
  textfont = list( color = "white" )
)
cov_fig <- cov_fig %>% layout(
  title = list( text = "Covariance matrix heatmap" ),
  xaxis = list( title = "" , tickangle = - 45 ),
  yaxis = list( title = "" )
)
cov_fig


# modelling
set.seed( 0 )
train_index <- createDataPartition( penguins$species , p = 0.7 , list = FALSE )
train_data <- penguins[ train_index , ]
test_data <- penguins[ - train_index , ]
mod1 <- multinom( species ~ island + sex + bill_length_mm + bill_depth_mm + flipper_length_mm + body_mass_g ,
                   data = train_data )
summary( mod1 )
mod2 <- multinom( species ~ island + sex + bill_lenxdep_mm + flipper_length_mm + body_mass_g ,
                   data = train_data )
summary( mod2 )
pred1 <- predict( mod1 , newdata = test_data )
pred2 <- predict( mod2 , newdata = test_data )
confmat1 <- confusionMatrix( pred1 , test_data$species )
confmat1
confmat2 <- confusionMatrix( pred2 , test_data$species )
confmat2



