install.packages("ISLR2")

library("ISLR2")
library(ggplot2)

# The data set has 5822 records with 86 features/columns.
dim(Caravan)  

# The feature 'purchase' is the target feature.
# The ~94% of the clients haven't purchased the insurance.
count <- prop.table(table(Caravan$Purchase))
barplot(count, names.arg=c("no", "yes"))


# There isn't any missing value inside the data set.
anyNA(Caravan)

# Given the data set, the first 43 variables (all variables that their name start with "M"), are social-demographic ones. 
# They are num type but categorical.
# However they do not keep the social-demographic values of the client, but an average of their neighbourhood (via the zip codes).
# For example, the var $MFGEKIND takes values in {0,1,...,9} and i.e. if a client has MFGEKIND=4, it means that in the neighbourhood
# where that the specific client lives the ~30% of their neighbouring households don't have kids.

# clients living in areas with most Lower class large families have the highest percentage in the data set (>12%)
barplot(prop.table(table(Caravan$MOSTYPE)))

# About the half of the clients live in areas where the average age 40-50 years old.
barplot(prop.table(table(Caravan$MGEMLEEF)))

# Almost 90% of the clients live in neighbourhoods where the single people are a minority.
barplot(prop.table(table(Caravan$MFALLEEN)))