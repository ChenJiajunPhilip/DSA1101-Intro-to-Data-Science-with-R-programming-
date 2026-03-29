install.packages('arules')
install.packages('arulesViz')
library('arules')
library('arulesViz')
data("Groceries")
Groceries
inspect(head(Groceries))