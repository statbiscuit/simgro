## Overview

Simplified version of a tomato growth and yield model for Tomato Trials
<link to come>.

## References

-   [Jones, J. W., Dayan, E., Allen, L. H., Van Keulen, H., & Challa, H.
    (1991). A dynamic tomato growth and yield model (TOMGRO).
    Transactions of the ASAE, 34(2),
    663-0672.](https://www.researchgate.net/profile/Leon-Allen-3/publication/40142875_A_dynamic_tomato_growth_and_yield_model_TOMGRO/links/58911ee9a6fdcc1b41453859/A-dynamic-tomato-growth-and-yield-model-TOMGRO.pdf)
-   [Jones, J. W., Kenig, A., & Vallejos, C. E. (1999). Reduced
    state–variable tomato growth model. Transactions of the ASAE, 42(1),
    255-265.](https://www.researchgate.net/profile/James-Jones-30/publication/274529819_Reduced_state-variable_tomato_growth_model/links/5f3ed116a6fdcccc43db9fb2/Reduced-state-variable-tomato-growth-model.pdf)
-   [GitHub ’@gyosit\` gist of TOMGRO model in
    python](https://gist.github.com/gyosit/abeab4e595d7ddcd65b55c1270d240c8)

## Description

The file `tomgro.r` contains the required functions to simulate tomato
yield based on daily average temperatures (<sup>∘</sup>C),
photosynthetic photon flux density, PPFD (light intensity),

## Tomato Trials examples

    source("tomgro.r")
    ## plant_type and percent_manure are user input 7x7 arrays
    ## where the path indecies (5, 1), (5, 2), (5, 3), (4, 5), (4, 6), (4, 7)
    ## are ignored (maybe set to "path" or NA if numeric)
    ## NOTE
    ## if only a single type of plant is used then there are only 30 seedlings
    ## and the function will pick up on this by IDing NA percent_manure values in the array
    ## example
    plant_type <- matrix(sample(c("cherry", "heirloom"), replace = TRUE, size = 49), nrow = 7)
    percent_manure <- matrix(sample(c(0, 10, 30, 50, 80), replace = TRUE, size = 49), nrow = 7)
    ## path index
    idx <- cbind(c(5, 5, 5, 4, 4, 4,1:7), c(1:3, 5:7, rep(4,7)))
    plant_type[idx] <-  "path"
    plant_type

    ##      [,1]       [,2]       [,3]       [,4]   [,5]       [,6]       [,7]      
    ## [1,] "heirloom" "cherry"   "heirloom" "path" "cherry"   "heirloom" "heirloom"
    ## [2,] "cherry"   "heirloom" "heirloom" "path" "heirloom" "cherry"   "heirloom"
    ## [3,] "heirloom" "heirloom" "cherry"   "path" "cherry"   "heirloom" "heirloom"
    ## [4,] "heirloom" "heirloom" "heirloom" "path" "path"     "path"     "path"    
    ## [5,] "path"     "path"     "path"     "path" "cherry"   "heirloom" "cherry"  
    ## [6,] "heirloom" "cherry"   "cherry"   "path" "heirloom" "heirloom" "cherry"  
    ## [7,] "cherry"   "cherry"   "heirloom" "path" "heirloom" "heirloom" "heirloom"

    percent_manure[idx] <- NA
    percent_manure

    ##      [,1] [,2] [,3] [,4] [,5] [,6] [,7]
    ## [1,]   30   80    0   NA   50   50   10
    ## [2,]   80   80   10   NA   80   50   10
    ## [3,]    0   10    0   NA   10    0    0
    ## [4,]   50   80   80   NA   NA   NA   NA
    ## [5,]   NA   NA   NA   NA    0    0   50
    ## [6,]   80    0    0   NA   10   80   80
    ## [7,]   50   30   10   NA   50   80   30

### Simulation

    ## map recipe names to % values
    recipes <- c("Control" = 0, "Recipe 1" = 10, "Recipe 2" = 30, "Recipe 3" = 50, "Recipe 4" = 80)
    results <- tomgro(plant_type = plant_type, percent_manure = percent_manure, recipes = recipes, prob_die = c(0.5, 0.1))
    results

    ##    row col    plant   recipe percent_manure survived total_plant_weight
    ## 1    1   1 heirloom Recipe 2             30      yes           431.1828
    ## 2    2   1   cherry Recipe 4             80      yes           561.6375
    ## 3    3   1 heirloom  Control              0      yes           400.1120
    ## 4    4   1 heirloom Recipe 3             50      yes           512.5882
    ## 6    6   1 heirloom Recipe 4             80      yes           463.2985
    ## 7    7   1   cherry Recipe 3             50      yes           553.2014
    ## 8    1   2   cherry Recipe 4             80      yes           510.4621
    ## 9    2   2 heirloom Recipe 4             80      yes           518.1177
    ## 10   3   2 heirloom Recipe 1             10      yes           532.8404
    ## 11   4   2 heirloom Recipe 4             80      yes           520.1618
    ## 13   6   2   cherry  Control              0      yes           400.4146
    ## 14   7   2   cherry Recipe 2             30      yes           566.8555
    ## 15   1   3 heirloom  Control              0      yes           361.1094
    ## 16   2   3 heirloom Recipe 1             10      yes           517.2760
    ## 17   3   3   cherry  Control              0       no                 NA
    ## 18   4   3 heirloom Recipe 4             80      yes           544.2436
    ## 20   6   3   cherry  Control              0      yes           430.3372
    ## 21   7   3 heirloom Recipe 1             10      yes           495.3733
    ## 29   1   5   cherry Recipe 3             50      yes           607.5260
    ## 30   2   5 heirloom Recipe 4             80      yes           589.4378
    ## 31   3   5   cherry Recipe 1             10      yes           580.2105
    ## 33   5   5   cherry  Control              0      yes           479.2298
    ## 34   6   5 heirloom Recipe 1             10      yes           571.5670
    ## 35   7   5 heirloom Recipe 3             50      yes           576.2606
    ## 36   1   6 heirloom Recipe 3             50      yes           547.9645
    ## 37   2   6   cherry Recipe 3             50      yes           699.6021
    ## 38   3   6 heirloom  Control              0      yes           483.0195
    ## 40   5   6 heirloom  Control              0      yes           464.1878
    ## 41   6   6 heirloom Recipe 4             80      yes           576.5416
    ## 42   7   6 heirloom Recipe 4             80      yes           560.2970
    ## 43   1   7 heirloom Recipe 1             10      yes           542.6696
    ## 44   2   7 heirloom Recipe 1             10      yes           615.7713
    ## 45   3   7 heirloom  Control              0      yes           499.0251
    ## 47   5   7   cherry Recipe 3             50      yes           770.8353
    ## 48   6   7   cherry Recipe 4             80      yes           705.4815
    ## 49   7   7 heirloom Recipe 2             30      yes           620.8314
    ##    fruit_dry_weight mature_fruit_weight
    ## 1          73.10346            35.08396
    ## 2         175.16143           123.53214
    ## 3         132.78132            59.08014
    ## 4         202.34780            89.19074
    ## 6         212.97088            75.21934
    ## 7         306.67258           176.80577
    ## 8         112.05650            81.95681
    ## 9         135.18673            65.85244
    ## 10        171.63594            76.35399
    ## 11        211.87815            90.66084
    ## 13        232.31486           138.82330
    ## 14        321.25245           182.07382
    ## 15         61.44455            31.19273
    ## 16        132.37888            64.73969
    ## 17               NA                  NA
    ## 18        228.22114            95.18002
    ## 20        249.86265           151.06668
    ## 21        214.10134            70.66990
    ## 29        129.54362            91.70511
    ## 30        156.72464            74.65640
    ## 31        222.24160           152.14903
    ## 33        273.19544           172.83898
    ## 34        263.15294            95.55307
    ## 35        251.60300            84.07761
    ## 36         96.20670            46.29453
    ## 37        188.75993           141.98150
    ## 38        158.87308            69.95920
    ## 40        214.49291            82.02354
    ## 41        260.77583            94.24774
    ## 42        245.27384            79.42476
    ## 43         94.09052            47.20379
    ## 44        149.77552            72.33974
    ## 45        168.04937            75.73577
    ## 47        426.48333           278.13093
    ## 48        405.88808           248.34895
    ## 49        266.94901            86.59650

### The ‘TRUE’ effect of manure

<img src="README_files/figure-markdown_strict/unnamed-chunk-3-1.png" alt="" width="100%" />

## Student plotting code

    ## sample plotting code for students
    library(ggplot2)
    ggplot(data = results, aes(x = recipe, y = fruit_dry_weight)) +
      geom_violin() + geom_dotplot(binaxis = "y", method = "histodot") +
      theme_bw() + xlab("Fertilizer Recipie") + ylab("Fruit Dry Weight (g/m^2)") +
      facet_wrap(~plant) ## omit this bit and + on previous line if just one plant type chosen

<img src="README_files/figure-markdown_strict/unnamed-chunk-4-1.png" alt="" width="100%" />
