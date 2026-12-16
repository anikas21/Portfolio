Seismic Activity in Fiji
================

Classifying 1,000 Fiji earthquakes (R’s built-in `quakes` dataset) into
low, medium and high magnitude using depth, location and the number of
stations that recorded each quake.

## Load libraries

``` r
# Run once if you don't have these packages yet:
# install.packages(c("klaR", "naivebayes", "rpart", "rpart.plot", "caret"))

library(naivebayes)
```

    ## naivebayes 1.0.0 loaded

    ## For more information please visit:

    ## https://majkamichal.github.io/naivebayes/

``` r
library(klaR)
```

    ## Loading required package: MASS

``` r
library(rpart)
library(rpart.plot)
library(caret)
```

    ## Loading required package: ggplot2

    ## Loading required package: lattice

## Load the data

``` r
set.seed(1234)

data(quakes) # built-in dataset
quakes <- data.frame(quakes)

summary(quakes)
```

    ##       lat              long           depth            mag      
    ##  Min.   :-38.59   Min.   :165.7   Min.   : 40.0   Min.   :4.00  
    ##  1st Qu.:-23.47   1st Qu.:179.6   1st Qu.: 99.0   1st Qu.:4.30  
    ##  Median :-20.30   Median :181.4   Median :247.0   Median :4.60  
    ##  Mean   :-20.64   Mean   :179.5   Mean   :311.4   Mean   :4.62  
    ##  3rd Qu.:-17.64   3rd Qu.:183.2   3rd Qu.:543.0   3rd Qu.:4.90  
    ##  Max.   :-10.72   Max.   :188.1   Max.   :680.0   Max.   :6.40  
    ##     stations     
    ##  Min.   : 10.00  
    ##  1st Qu.: 18.00  
    ##  Median : 27.00  
    ##  Mean   : 33.42  
    ##  3rd Qu.: 42.00  
    ##  Max.   :132.00

``` r
str(quakes)
```

    ## 'data.frame':    1000 obs. of  5 variables:
    ##  $ lat     : num  -20.4 -20.6 -26 -18 -20.4 ...
    ##  $ long    : num  182 181 184 182 182 ...
    ##  $ depth   : int  562 650 42 626 649 195 82 194 211 622 ...
    ##  $ mag     : num  4.8 4.2 5.4 4.1 4 4 4.8 4.4 4.7 4.3 ...
    ##  $ stations: int  41 15 43 19 11 12 43 15 35 19 ...

``` r
head(quakes)
```

    ##      lat   long depth mag stations
    ## 1 -20.42 181.62   562 4.8       41
    ## 2 -20.62 181.03   650 4.2       15
    ## 3 -26.00 184.10    42 5.4       43
    ## 4 -17.97 181.66   626 4.1       19
    ## 5 -20.42 181.96   649 4.0       11
    ## 6 -19.68 184.31   195 4.0       12

## Explore the magnitudes

``` r
#BARPLOT 
magnitude <- quakes$mag
table_of_mags <- table(magnitude)

barplot(table_of_mags,
col = "skyblue",
main = "Earthquake Magnitudes",
xlab = "Magnitude",
ylab = "Number of Earthquakes")
```

![](fiji_files/figure-gfm/unnamed-chunk-3-1.png)<!-- -->

``` r
#PIECHART
proportion_table <- prop.table(table_of_mags)

pie(proportion_table,
col = rainbow(length(proportion_table)),
main = "Proportions of Earthquakes")
```

![](fiji_files/figure-gfm/unnamed-chunk-3-2.png)<!-- -->

``` r
#DOTPLOT
plot(magnitude,
xlab = "Earthquake (row in dataset)",
ylab = "Magnitude",
main = "Magnitude of Each Earthquake")
```

![](fiji_files/figure-gfm/unnamed-chunk-3-3.png)<!-- -->

``` r
#BOXPLOT
boxplot(quakes$mag,
col = "lightblue",
main = "Boxplot of Earthquake Magnitudes",
ylab = "Magnitude")
```

![](fiji_files/figure-gfm/unnamed-chunk-3-4.png)<!-- -->

## Decision tree

Magnitudes are grouped into Low (4.5 and under), Medium (4.5 to 5.0) and
High (over 5.0). The data is split 70/30 into training and test sets.

``` r
set.seed(123) 
data(quakes) 

#target variable
quakes$mag_cat <- cut(quakes$mag,breaks = c(-Inf, 4.5, 5.0, Inf), labels = c("Low", "Medium", "High"))

train_idx <- sample(seq_len(nrow(quakes)), size = 0.7 * nrow(quakes))
train_data <- quakes[train_idx, ]
test_data <- quakes[-train_idx, ]

#classification tree
quake_tree <- rpart(mag_cat ~ lat + long + depth + stations, data = train_data, method = "class")
rpart.plot(quake_tree)
```

![](fiji_files/figure-gfm/unnamed-chunk-4-1.png)<!-- -->

``` r
pred_tree <- predict(quake_tree, test_data, type = "class")

#Confusion matrix 
confusionMatrix(pred_tree, test_data$mag_cat)
```

    ## Confusion Matrix and Statistics
    ## 
    ##           Reference
    ## Prediction Low Medium High
    ##     Low    133     40    1
    ##     Medium  18     54   14
    ##     High     0      6   34
    ## 
    ## Overall Statistics
    ##                                          
    ##                Accuracy : 0.7367         
    ##                  95% CI : (0.683, 0.7856)
    ##     No Information Rate : 0.5033         
    ##     P-Value [Acc > NIR] : < 2.2e-16      
    ##                                          
    ##                   Kappa : 0.5542         
    ##                                          
    ##  Mcnemar's Test P-Value : 0.005732       
    ## 
    ## Statistics by Class:
    ## 
    ##                      Class: Low Class: Medium Class: High
    ## Sensitivity              0.8808        0.5400      0.6939
    ## Specificity              0.7248        0.8400      0.9761
    ## Pos Pred Value           0.7644        0.6279      0.8500
    ## Neg Pred Value           0.8571        0.7850      0.9423
    ## Prevalence               0.5033        0.3333      0.1633
    ## Detection Rate           0.4433        0.1800      0.1133
    ## Detection Prevalence     0.5800        0.2867      0.1333
    ## Balanced Accuracy        0.8028        0.6900      0.8350

## Pruned decision tree

``` r
printcp(quake_tree)
```

    ## 
    ## Classification tree:
    ## rpart(formula = mag_cat ~ lat + long + depth + stations, data = train_data, 
    ##     method = "class")
    ## 
    ## Variables actually used in tree construction:
    ## [1] depth    long     stations
    ## 
    ## Root node error: 367/700 = 0.52429
    ## 
    ## n= 700 
    ## 
    ##         CP nsplit rel error  xerror     xstd
    ## 1 0.408719      0   1.00000 1.00000 0.036003
    ## 2 0.174387      1   0.59128 0.59128 0.033342
    ## 3 0.021798      2   0.41689 0.43869 0.030338
    ## 4 0.012716      3   0.39510 0.43869 0.030338
    ## 5 0.010899      6   0.35695 0.44959 0.030599
    ## 6 0.010000      7   0.34605 0.43597 0.030272

``` r
best_cp <- quake_tree$cptable[which.min(quake_tree$cptable[,"xerror"]),"CP"]

pruned_quake_tree <- prune(quake_tree, cp = best_cp)
rpart.plot(pruned_quake_tree)
```

![](fiji_files/figure-gfm/unnamed-chunk-5-1.png)<!-- -->

``` r
pruned_pred <- predict(pruned_quake_tree, test_data, type = "class")

#Confusion matrix for pruned tree
confusionMatrix(pruned_pred, test_data$mag_cat)
```

    ## Confusion Matrix and Statistics
    ## 
    ##           Reference
    ## Prediction Low Medium High
    ##     Low    133     40    1
    ##     Medium  18     54   14
    ##     High     0      6   34
    ## 
    ## Overall Statistics
    ##                                          
    ##                Accuracy : 0.7367         
    ##                  95% CI : (0.683, 0.7856)
    ##     No Information Rate : 0.5033         
    ##     P-Value [Acc > NIR] : < 2.2e-16      
    ##                                          
    ##                   Kappa : 0.5542         
    ##                                          
    ##  Mcnemar's Test P-Value : 0.005732       
    ## 
    ## Statistics by Class:
    ## 
    ##                      Class: Low Class: Medium Class: High
    ## Sensitivity              0.8808        0.5400      0.6939
    ## Specificity              0.7248        0.8400      0.9761
    ## Pos Pred Value           0.7644        0.6279      0.8500
    ## Neg Pred Value           0.8571        0.7850      0.9423
    ## Prevalence               0.5033        0.3333      0.1633
    ## Detection Rate           0.4433        0.1800      0.1133
    ## Detection Prevalence     0.5800        0.2867      0.1333
    ## Balanced Accuracy        0.8028        0.6900      0.8350

## Decision tree with 10-fold cross-validation

``` r
cv_ctrl <- trainControl(method = "cv", number = 10)

cv_tree <- train(mag_cat ~ lat + long + depth + stations,
                 data = train_data,
                 method = "rpart",
                 trControl = cv_ctrl)

print(cv_tree)
```

    ## CART 
    ## 
    ## 700 samples
    ##   4 predictor
    ##   3 classes: 'Low', 'Medium', 'High' 
    ## 
    ## No pre-processing
    ## Resampling: Cross-Validated (10 fold) 
    ## Summary of sample sizes: 630, 631, 630, 631, 630, 629, ... 
    ## Resampling results across tuning parameters:
    ## 
    ##   cp          Accuracy   Kappa    
    ##   0.02179837  0.7640435  0.6133707
    ##   0.17438692  0.7384304  0.5611759
    ##   0.40871935  0.5693746  0.2098766
    ## 
    ## Accuracy was used to select the optimal model using the largest value.
    ## The final value used for the model was cp = 0.02179837.

``` r
rpart.plot(cv_tree$finalModel)
```

![](fiji_files/figure-gfm/unnamed-chunk-6-1.png)<!-- -->

``` r
cv_pred <- predict(cv_tree, test_data)

#Confusion matrix
confusionMatrix(cv_pred, test_data$mag_cat)
```

    ## Confusion Matrix and Statistics
    ## 
    ##           Reference
    ## Prediction Low Medium High
    ##     Low    124     34    1
    ##     Medium  27     60   14
    ##     High     0      6   34
    ## 
    ## Overall Statistics
    ##                                           
    ##                Accuracy : 0.7267          
    ##                  95% CI : (0.6725, 0.7763)
    ##     No Information Rate : 0.5033          
    ##     P-Value [Acc > NIR] : 2.627e-15       
    ##                                           
    ##                   Kappa : 0.5439          
    ##                                           
    ##  Mcnemar's Test P-Value : 0.1716          
    ## 
    ## Statistics by Class:
    ## 
    ##                      Class: Low Class: Medium Class: High
    ## Sensitivity              0.8212        0.6000      0.6939
    ## Specificity              0.7651        0.7950      0.9761
    ## Pos Pred Value           0.7799        0.5941      0.8500
    ## Neg Pred Value           0.8085        0.7990      0.9423
    ## Prevalence               0.5033        0.3333      0.1633
    ## Detection Rate           0.4133        0.2000      0.1133
    ## Detection Prevalence     0.5300        0.3367      0.1333
    ## Balanced Accuracy        0.7931        0.6975      0.8350

## Naive Bayes

``` r
library(klaR)
library(naivebayes)
library(caret)

nb_model <- NaiveBayes(mag_cat ~ lat + long + depth + stations, data = train_data)

nb_pred <- predict(nb_model, test_data)
```

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 4

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 6

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 7

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 8

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 11

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 13

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 14

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 15

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 21

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 25

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 27

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 28

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 33

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 34

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 36

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 40

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 41

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 45

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 55

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 57

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 59

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 68

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 76

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 89

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 90

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 92

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 93

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 95

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 97

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 99

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 102

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 104

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 111

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 115

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 117

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 118

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 120

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 122

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 127

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 128

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 131

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 132

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 135

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 137

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 139

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 140

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 143

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 146

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 154

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 158

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 160

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 161

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 163

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 164

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 165

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 169

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 171

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 175

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 176

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 178

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 180

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 183

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 186

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 188

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 195

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 196

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 202

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 205

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 209

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 210

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 211

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 217

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 218

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 224

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 225

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 226

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 232

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 233

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 237

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 245

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 253

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 261

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 265

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 273

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 276

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 279

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 280

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 282

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 284

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 289

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 293

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 298

    ## Warning in FUN(X[[i]], ...): Numerical 0 probability for all classes with
    ## observation 299

``` r
confusionMatrix(nb_pred$class, test_data$mag_cat)
```

    ## Confusion Matrix and Statistics
    ## 
    ##           Reference
    ## Prediction Low Medium High
    ##     Low    123     29    0
    ##     Medium  28     65   16
    ##     High     0      6   33
    ## 
    ## Overall Statistics
    ##                                          
    ##                Accuracy : 0.7367         
    ##                  95% CI : (0.683, 0.7856)
    ##     No Information Rate : 0.5033         
    ##     P-Value [Acc > NIR] : < 2.2e-16      
    ##                                          
    ##                   Kappa : 0.563          
    ##                                          
    ##  Mcnemar's Test P-Value : NA             
    ## 
    ## Statistics by Class:
    ## 
    ##                      Class: Low Class: Medium Class: High
    ## Sensitivity              0.8146        0.6500      0.6735
    ## Specificity              0.8054        0.7800      0.9761
    ## Pos Pred Value           0.8092        0.5963      0.8462
    ## Neg Pred Value           0.8108        0.8168      0.9387
    ## Prevalence               0.5033        0.3333      0.1633
    ## Detection Rate           0.4100        0.2167      0.1100
    ## Detection Prevalence     0.5067        0.3633      0.1300
    ## Balanced Accuracy        0.8100        0.7150      0.8248

``` r
nb_cv <- train(mag_cat ~ lat + long + depth + stations, data = train_data, method = "naive_bayes",trControl = cv_ctrl)

print(nb_cv)
```

    ## Naive Bayes 
    ## 
    ## 700 samples
    ##   4 predictor
    ##   3 classes: 'Low', 'Medium', 'High' 
    ## 
    ## No pre-processing
    ## Resampling: Cross-Validated (10 fold) 
    ## Summary of sample sizes: 631, 630, 630, 629, 629, 631, ... 
    ## Resampling results across tuning parameters:
    ## 
    ##   usekernel  Accuracy   Kappa    
    ##   FALSE      0.7741128  0.6237505
    ##    TRUE      0.7798484  0.6321326
    ## 
    ## Tuning parameter 'laplace' was held constant at a value of 0
    ## Tuning
    ##  parameter 'adjust' was held constant at a value of 1
    ## Accuracy was used to select the optimal model using the largest value.
    ## The final values used for the model were laplace = 0, usekernel = TRUE
    ##  and adjust = 1.
