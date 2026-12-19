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


# The next variables, from 44 to 85 are divided in two categories:
#   - The P* variables (they all start with the letter "P") that contain the money contribution of the clients towards some insurance policies. They are categorical, but higher the
#     number, the higher the amount being paid by the client
#   - The A* variables (they all start with the letter "A") that contain the number of the insurance policies they have for 
#     each program. 
# The M* variables are 21, as many as the A* ones. They are correlated because the money a customer spends for a specific insurance policy
# is depended by the number he has of them.
p <- Caravan[, 44:64]
a <- Caravan[, 65:85]
r <- round(mapply(cor, p, a), 2)
df_r <- data.frame(product = names(r), correlation = r)

ggplot(df_r, aes(x = reorder(product, correlation), y = correlation)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  ylim(0, 1) +
  labs(x = "Product (P* column)", y = "Correlation with A*",
       title = "Contribution vs number of policies")


# Most customers have very few insurances
# We check for every 21 of the variables that contain the number of the insurances for every policy
# ABRAND (referring to fire insurance policy)
# APERSAUT (referring to car policies)
# AWAPART (referring to private third party policies)
# are the only ones that they have many customers. All the other policies have a total number of customer less than the 90% of the data set's (5822 clients)

zero_p <- colMeans(p == 0)
zero_a <- colMeans(a == 0)

df_zeros <- data.frame(
  var = c(names(zero_p), names(zero_a)),
  group = rep(c("P* (contribution)", "A* (count)"), each = ncol(p)),
  zero_prop = c(zero_p, zero_a)
)

table(df_zeros$group, df_zeros$zero_prop > 0.90)

df_a <- subset(df_zeros, group == "A* (count)")
ggplot(df_a, aes(x = reorder(var, zero_prop), y = zero_prop)) +
  geom_col(fill = "slategray") +
  coord_flip() +
  scale_y_continuous(labels = scales::percent) +
  labs(x = "Variable (A*)", y = "Share of zeros",
       title = "Share of zero values across A* variables")
