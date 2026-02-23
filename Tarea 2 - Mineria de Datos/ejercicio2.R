library("arules");

my_data = paste("1,2,3,4","1,2,5","3,4","1,4", sep="\n")
write(my_data, file = "my_basket")
trans1 = read.transactions("my_basket", format = "basket", sep=",")
inspect(trans1)
reglas <- apriori(trans,parameter=list(support=0.5, confidence = 0.8))
inspect(reglas)

my_data = paste("2,3,4","1,2,4,5","1,4,5","3,4", sep="\n")
write(my_data, file = "my_basket")
trans2 = read.transactions("my_basket", format = "basket", sep=",")
inspect(trans2)
reglas <- apriori(trans2,parameter=list(support=0.5, confidence = 0.8))
inspect(reglas)

my_data = paste("2,4","3,5","2,3","2,3,5", sep="\n")
write(my_data, file = "my_basket")
trans3 = read.transactions("my_basket", format = "basket", sep=",")
inspect(trans3)
reglas <- apriori(trans3,parameter=list(support=0.5, confidence = 0.8))
inspect(reglas)

my_data = paste("1,2,3,4","1,2,5","3,4","1,4","2,4","3,5","2,3","2,3,5","2,3,4",
                "1,2,4,5","1,4,5","3,4","2,4","3,5","2,3","2,3,5", sep="\n")
write(my_data, file = "my_basket")
trans = read.transactions("my_basket", format = "basket", sep=",")
inspect(trans)
reglas <- apriori(trans,parameter=list(support=0.5, confidence = 0.8))
inspect(reglas)