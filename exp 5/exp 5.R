# 7/12/2026
# Experiment 5: Introduction to NoSQL - MongoDB with R (mongolite)
# Requires a running MongoDB server and: install.packages("mongolite")
library(mongolite)
# Connect to database "college", collection "students"
col <- mongo(collection = "students", db = "college",
             url = "mongodb://localhost:27017")
col$drop()
# Create: insert documents (JSON, flexible schema, array field "skills")
col$insert('{"roll":101,"name":"Asha","dept":"CSE","attendance":92,"marks":81,"skills":["R","SQL"]}')
col$insert('{"roll":102,"name":"Bala","dept":"IT","attendance":78,"marks":55,"skills":["Python"]}')
col$insert('{"roll":103,"name":"Charan","dept":"CSE","attendance":85,"marks":68,"skills":["R","Python"]}')
col$insert('{"roll":104,"name":"Divya","dept":"ECE","attendance":60,"marks":32,"skills":["SQL"]}')
col$insert('{"roll":105,"name":"Eswar","dept":"IT","attendance":95,"marks":90,"skills":["R","SQL","Python"]}')
col$insert(data.frame(roll = 106, name = "Farah", dept = "CSE",
                      attendance = 70, marks = 47))
cat("Documents inserted:", col$count(), "\n\n")
# Read: query with a condition and a projection
cat("CSE students (name and marks):\n")
print(col$find('{"dept":"CSE"}', fields = '{"_id":0,"name":1,"marks":1}'))
cat("\nStudents with marks >= 60, highest first:\n")
print(col$find('{"marks":{"$gte":60}}', sort = '{"marks":-1}',
               fields = '{"_id":0,"name":1,"dept":1,"marks":1}'))
cat("\nStudents who know R:", col$count('{"skills":"R"}'), "\n")
# Update: change the marks of Divya after revaluation
col$update('{"name":"Divya"}', '{"$set":{"marks":40}}')
cat("\nAfter update, Divya's marks:\n")
print(col$find('{"name":"Divya"}', fields = '{"_id":0,"name":1,"marks":1}'))
# Aggregation pipeline: department-wise average marks
cat("\nDepartment-wise average marks:\n")
print(col$aggregate('[{"$group":{"_id":"$dept","avg_marks":{"$avg":"$marks"},
                      "students":{"$sum":1}}},{"$sort":{"_id":1}}]'))
# Delete: remove students with marks below 45
col$remove('{"marks":{"$lt":45}}')
cat("\nDocuments after delete:", col$count(), "\n")
# Move the data into an R data frame for analysis
all <- col$find(fields = '{"_id":0,"name":1,"marks":1}')
cat("Average marks of remaining students:", mean(all$marks), "\n")
