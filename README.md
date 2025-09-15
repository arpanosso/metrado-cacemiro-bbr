
<!-- README.md is generated from README.Rmd. Please edit that file -->

## Análise de variância seguida da comparação de médias (Mortalidade) pelo test t-student (Tubo Germinativo)

## Anova - Mortalidade

### Preparo de dados

``` r
library(tidyverse)
mortalidade <- readxl::read_excel("data-raw/Experimento Principal.xlsx") |> 
  janitor::clean_names()
glimpse(mortalidade)
#> Rows: 48
#> Columns: 30
#> $ tempo      <dbl> 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,…
#> $ tratamento <chr> "C", "C", "C", "C", "Bb", "Bb", "Bb", "Bb", "RD", "RD", "RD…
#> $ mort11_3   <dbl> 0.00000, 0.00000, 0.00000, 0.00000, 0.00000, 0.00000, 0.000…
#> $ mort11_4   <dbl> 0.00000, 0.00000, 0.00000, 0.00000, 0.00000, 0.00000, 0.000…
#> $ mort11_5   <dbl> 0.00000, 0.00000, 0.00000, 0.00000, 0.00000, 0.00000, 0.000…
#> $ mort11_6   <dbl> 11.11111, 0.00000, 0.00000, 0.00000, 11.11111, 0.00000, 0.0…
#> $ mort11_7   <dbl> 11.11111, 0.00000, 0.00000, 0.00000, 22.22222, 0.00000, 0.0…
#> $ mort11_8   <dbl> 11.11111, 0.00000, 0.00000, 0.00000, 22.22222, 0.00000, 11.…
#> $ mort11_9   <dbl> 11.11111, 0.00000, 0.00000, 0.00000, 22.22222, 0.00000, 0.0…
#> $ mort11_10  <dbl> 11.11111, 0.00000, 0.00000, 0.00000, 22.22222, 0.00000, 0.0…
#> $ mort11_11  <dbl> 11.11111, 0.00000, 0.00000, 0.00000, 22.22222, 0.00000, 0.0…
#> $ mort11_12  <dbl> 11.11111, 0.00000, 0.00000, 0.00000, 22.22222, 0.00000, 11.…
#> $ mort11_13  <dbl> 11.11111, 0.00000, 0.00000, 0.00000, 22.22222, 0.00000, 11.…
#> $ mort11_14  <dbl> 11.11111, 0.00000, 0.00000, 11.11111, 33.33333, 0.00000, 22…
#> $ mort11_15  <dbl> 11.11111, 0.00000, 0.00000, 11.11111, 33.33333, 0.00000, 22…
#> $ mort11_16  <dbl> 11.11111, 0.00000, 0.00000, 11.11111, 33.33333, 0.00000, 22…
#> $ mort11_17  <dbl> 11.11111, 0.00000, 0.00000, 11.11111, 33.33333, 22.22222, 2…
#> $ mort11_18  <dbl> 11.11111, 0.00000, 0.00000, 11.11111, 33.33333, 22.22222, 2…
#> $ mort11_19  <dbl> 11.11111, 0.00000, 0.00000, 11.11111, 33.33333, 22.22222, 2…
#> $ mort11_20  <dbl> 22.22222, 0.00000, 0.00000, 11.11111, 33.33333, 22.22222, 2…
#> $ mort11_21  <dbl> 22.22222, 0.00000, 0.00000, 11.11111, 33.33333, 22.22222, 2…
#> $ mort11_22  <dbl> 22.22222, 0.00000, 0.00000, 11.11111, 44.44444, 22.22222, 2…
#> $ mort11_23  <dbl> 22.22222, 0.00000, 0.00000, 11.11111, 44.44444, 22.22222, 2…
#> $ mort11_24  <dbl> 22.22222, 0.00000, 0.00000, 11.11111, 44.44444, 22.22222, 2…
#> $ mort11_25  <dbl> 22.22222, 0.00000, 0.00000, 11.11111, 44.44444, 22.22222, 2…
#> $ mort11_26  <dbl> 22.22222, 0.00000, 0.00000, 11.11111, 44.44444, 22.22222, 2…
#> $ mort11_27  <dbl> 22.22222, 0.00000, 0.00000, 11.11111, 44.44444, 22.22222, 2…
#> $ mort11_28  <dbl> 22.22222, 0.00000, 0.00000, 11.11111, 44.44444, 22.22222, 3…
#> $ mort11_29  <dbl> 22.22222, 0.00000, 0.00000, 11.11111, 44.44444, 33.33333, 3…
#> $ mort_final <dbl> 22.22222, 0.00000, 0.00000, 11.11111, 44.44444, 33.33333, 3…
```

``` r
mc <- matrix(
  c(5, -1,-1,-1,-1,-1,
    0, 4, -1, -1, -1,-1,
    0 ,0, 1, 1, -1, -1,
    0, 0, 1, -1, 0, 0,
    0, 0, 0, 0, 1, -1),
  ncol = 5
)
horas <- c(0,6)
for(i in seq_along(horas)){
  bd_aux <- mortalidade |> 
    filter(tempo == horas[i]) 
  trat <- bd_aux |> pull(tratamento)  |>  as_factor()
  y <- bd_aux |> pull(mort_final)
  
  print(paste0("----------------- ANOVA (hora ",horas[i], ")  ---------------"))
  ExpDes.pt::dic(trat,y)
  
  print(paste0("----------------- ANOVA [contraste] (hora ",horas[i], ")  ---------------"))
  contrasts(trat) <- mc
  #Definição do novo modelo para o desdobramento dos graus de liberdade
  modelo_contrastes<-aov(y~trat)

#Desdobramento dos graus de Liberdade
  print(summary(modelo_contrastes, 
        split= list(trat= 
                      list("Controle vs Demais"= 1, 
                           "Bb vs Demais"= 2, 
                           "RD vs EP"= 3, 
                           "RD vs RDBb"= 4,
                           "EP vs EPBb" = 5 ))))
  
  }
#> [1] "----------------- ANOVA (hora 0)  ---------------"
#> ------------------------------------------------------------------------
#> Quadro da analise de variancia
#> ------------------------------------------------------------------------
#>            GL      SQ      QM     Fc      Pr>Fc
#> Tratamento  5  7160.5 1432.10 8.5224 0.00027808
#> Residuo    18  3024.7  168.04                  
#> Total      23 10185.2                          
#> ------------------------------------------------------------------------
#> CV = 31.11 %
#> 
#> ------------------------------------------------------------------------
#> Teste de normalidade dos residuos ( Shapiro-Wilk ) 
#> Valor-p:  0.3594946 
#> De acordo com o teste de Shapiro-Wilk a 5% de significancia, os residuos podem ser considerados normais.
#> ------------------------------------------------------------------------
#> 
#> ------------------------------------------------------------------------
#> Teste de homogeneidade de variancia 
#> valor-p:  0.5947809 
#> De acordo com o teste de bartlett a 5% de significancia, as variancias podem ser consideradas homogeneas.
#> ------------------------------------------------------------------------
#> 
#> Teste de Tukey
#> ------------------------------------------------------------------------
#> Grupos Tratamentos Medias
#> a     RDBb    61.11111 
#> a     EPBb    55.55556 
#> a     EP      47.22222 
#> a     RD      44.44444 
#> ab    Bb      33.33333 
#>  b    C   8.333333 
#> ------------------------------------------------------------------------
#> [1] "----------------- ANOVA [contraste] (hora 0)  ---------------"
#>                            Df Sum Sq Mean Sq F value   Pr(>F)    
#> trat                        5   7160    1432   8.522 0.000278 ***
#>   trat: Controle vs Demais  1   5333    5333  31.739 2.41e-05 ***
#>   trat: Bb vs Demais        1   1125    1125   6.695 0.018583 *  
#>   trat: RD vs EP            1      8       8   0.046 0.832733    
#>   trat: RD vs RDBb          1    556     556   3.306 0.085703 .  
#>   trat: EP vs EPBb          1    139     139   0.827 0.375291    
#> Residuals                  18   3025     168                     
#> ---
#> Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
#> [1] "----------------- ANOVA (hora 6)  ---------------"
#> ------------------------------------------------------------------------
#> Quadro da analise de variancia
#> ------------------------------------------------------------------------
#>            GL     SQ      QM     Fc      Pr>Fc
#> Tratamento  5 6260.3 1252.06 9.4831 0.00014563
#> Residuo    18 2376.5  132.03                  
#> Total      23 8636.8                          
#> ------------------------------------------------------------------------
#> CV = 29.2 %
#> 
#> ------------------------------------------------------------------------
#> Teste de normalidade dos residuos ( Shapiro-Wilk ) 
#> Valor-p:  0.7349336 
#> De acordo com o teste de Shapiro-Wilk a 5% de significancia, os residuos podem ser considerados normais.
#> ------------------------------------------------------------------------
#> 
#> ------------------------------------------------------------------------
#> Teste de homogeneidade de variancia 
#> valor-p:  0.2568592 
#> De acordo com o teste de bartlett a 5% de significancia, as variancias podem ser consideradas homogeneas.
#> ------------------------------------------------------------------------
#> 
#> Teste de Tukey
#> ------------------------------------------------------------------------
#> Grupos Tratamentos Medias
#> a     EP      55.55556 
#> a     EPBb    52.77778 
#> a     RD      50 
#> a     Bb      36.11111 
#> ab    RDBb    33.33333 
#>  b    C   8.333333 
#> ------------------------------------------------------------------------
#> [1] "----------------- ANOVA [contraste] (hora 6)  ---------------"
#>                            Df Sum Sq Mean Sq F value   Pr(>F)    
#> trat                        5   6260    1252   9.483 0.000146 ***
#>   trat: Controle vs Demais  1   4618    4618  34.979 1.34e-05 ***
#>   trat: Bb vs Demais        1    446     446   3.378 0.082639 .  
#>   trat: RD vs EP            1    625     625   4.734 0.043142 *  
#>   trat: RD vs RDBb          1    556     556   4.208 0.055083 .  
#>   trat: EP vs EPBb          1     15      15   0.117 0.736399    
#> Residuals                  18   2377     132                     
#> ---
#> Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
```

## Teste de Médias - tubo germinativo

### Preparo de dados

``` r
tubo_germinativo <- readxl::read_excel("data-raw/Tubo germinativo - 6 horas.xlsx") |> 
  janitor::clean_names()
glimpse(tubo_germinativo)
#> Rows: 643
#> Columns: 3
#> $ tempo       <dbl> 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6…
#> $ tratamento  <chr> "Bb", "Bb", "Bb", "Bb", "Bb", "Bb", "Bb", "Bb", "Bb", "Bb"…
#> $ comprimento <dbl> 47.397987, 19.523741, 28.960338, 12.407569, 28.447803, 23.…
tubo_germinativo |> distinct(tratamento)
#> # A tibble: 3 × 1
#>   tratamento
#>   <chr>     
#> 1 Bb        
#> 2 EPBb      
#> 3 RDBb

print("--------------- Bb vs RDBb ----------------")
#> [1] "--------------- Bb vs RDBb ----------------"
df_aux <- tubo_germinativo |> 
  filter(tratamento != "EPBb")
trat <- df_aux |> pull(tratamento) |>  as_factor()
y <- df_aux |> pull(comprimento) 
print(var.test(y~trat))
#> 
#>  F test to compare two variances
#> 
#> data:  y by trat
#> F = 1.1202, num df = 213, denom df = 217, p-value = 0.4055
#> alternative hypothesis: true ratio of variances is not equal to 1
#> 95 percent confidence interval:
#>  0.8569764 1.4648789
#> sample estimates:
#> ratio of variances 
#>           1.120242
print(t.test(y~trat,var.equal=TRUE))
#> 
#>  Two Sample t-test
#> 
#> data:  y by trat
#> t = 7.6476, df = 430, p-value = 1.353e-13
#> alternative hypothesis: true difference in means between group Bb and group RDBb is not equal to 0
#> 95 percent confidence interval:
#>   7.496093 12.682020
#> sample estimates:
#>   mean in group Bb mean in group RDBb 
#>           32.67334           22.58428

print("--------------- Bb vs EPBb ----------------")
#> [1] "--------------- Bb vs EPBb ----------------"
df_aux <- tubo_germinativo |> 
  filter(tratamento != "RDBb")
trat <- df_aux |> pull(tratamento) |>  as_factor()
y <- df_aux |> pull(comprimento) 
print(var.test(y~trat))
#> 
#>  F test to compare two variances
#> 
#> data:  y by trat
#> F = 1.4125, num df = 213, denom df = 210, p-value = 0.01239
#> alternative hypothesis: true ratio of variances is not equal to 1
#> 95 percent confidence interval:
#>  1.077830 1.850579
#> sample estimates:
#> ratio of variances 
#>           1.412492
print(t.test(y~trat,var.equal=FALSE))
#> 
#>  Welch Two Sample t-test
#> 
#> data:  y by trat
#> t = -1.1812, df = 412.82, p-value = 0.2382
#> alternative hypothesis: true difference in means between group Bb and group EPBb is not equal to 0
#> 95 percent confidence interval:
#>  -3.9746917  0.9909171
#> sample estimates:
#>   mean in group Bb mean in group EPBb 
#>           32.67334           34.16523

print("--------------- RDBb vs EPBb ----------------")
#> [1] "--------------- RDBb vs EPBb ----------------"
df_aux <- tubo_germinativo |> 
  filter(tratamento != "Bb")
trat <- df_aux |> pull(tratamento) |>  as_factor()
y <- df_aux |> pull(comprimento) 
print(var.test(y~trat))
#> 
#>  F test to compare two variances
#> 
#> data:  y by trat
#> F = 0.7931, num df = 210, denom df = 217, p-value = 0.09148
#> alternative hypothesis: true ratio of variances is not equal to 1
#> 95 percent confidence interval:
#>  0.6062039 1.0382308
#> sample estimates:
#> ratio of variances 
#>          0.7930961
print(t.test(y~trat,var.equal=TRUE))
#> 
#>  Two Sample t-test
#> 
#> data:  y by trat
#> t = 9.5002, df = 427, p-value < 2.2e-16
#> alternative hypothesis: true difference in means between group EPBb and group RDBb is not equal to 0
#> 95 percent confidence interval:
#>   9.184918 13.976970
#> sample estimates:
#> mean in group EPBb mean in group RDBb 
#>           34.16523           22.58428
```
