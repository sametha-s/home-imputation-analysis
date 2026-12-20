# Tutorial 4 starter - run from the extracted project folder.
# Install mice before class if needed: install.packages("mice")
library(mice)
d <- read.csv("data/STS4407_Tutorial4_Housing.csv",
              na.strings=c("","NA"),stringsAsFactors=FALSE)
analysis <- d[,c("floor_area_m2","monthly_kwh","occupants")]
miss <- is.na(analysis$floor_area_m2)
# Q1-Q2: write your audit, complete-case and single-fill analyses here.

# Q3(a): the ID is excluded; only floor_area_m2 is imputed.
meth <- c(floor_area_m2="pmm",monthly_kwh="",occupants="")
pred <- matrix(0,3,3,dimnames=list(names(analysis),names(analysis)))
pred["floor_area_m2",c("monthly_kwh","occupants")] <- 1
imp <- mice(analysis,m=20,maxit=10,method=meth,
            predictorMatrix=pred,donors=5,seed=440704,
            printFlag=FALSE)
# Fit monthly_kwh ~ floor_area_m2 + occupants to every completed set.
# Use with(imp, lm(...)), then summary(pool(...), conf.int=TRUE).

# Q3(b): inspect plot(imp), densityplot(imp, ~ floor_area_m2),
# imp$loggedEvents, and complete(imp,1). Explain what the checks show.

# Q3(c): from each fitted model m, extract:
# coef(m)["floor_area_m2"]
# vcov(m)["floor_area_m2","floor_area_m2"]
# Apply the supplied Rubin formulas across the 20 fitted models.

# Q3(d): a starting structure; replace ... with your code.
# delta_fits <- lapply(1:20,function(i) {
#   dd <- complete(imp,i)
#   dd$floor_area_m2[miss] <- dd$floor_area_m2[miss] + 10
#   lm(monthly_kwh ~ floor_area_m2 + occupants,data=dd)
# })
# summary(pool(as.mira(delta_fits)),conf.int=TRUE)
# Calculate the requested slope difference and percentage change.
