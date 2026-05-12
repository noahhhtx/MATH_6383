setwd("~/MATH_6383/data")

load("Apr22.RData")

aov_story = aov(Sale_Price~House_Style, data1)
summary(aov_story)

dummy_mat = matrix(NA, nrow(data1), length(unique(data1$House_Style)))
for(i in 1:nrow(data1)){
  for(j in 1:length(unique(data1$House_Style))){
    if(data1[i,"House_Style"] == unique(data1$House_Style)[j]){
      dummy_mat[i,j] = 1
    } else {
      dummy_mat[i,j] = 0
    }
  }
}

linear_model = lm(data1$Sale_Price~dummy_mat)
summary(linear_model)

data1$Total_rooms = as.factor(data1$Total_rooms)
data1$Year_built = as.factor(data1$Year_built)
data1$Sale_Price = log(data1$Sale_Price)
aov_tw = aov(Sale_Price~(Lot_Area+Neighborhood+Total_rooms)^2, 
             data1)
summary(aov_tw)
