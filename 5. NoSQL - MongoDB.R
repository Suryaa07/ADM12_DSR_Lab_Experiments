install.packages("mongolite")

library(mongolite)

# 1. Connect to MongoDB
con <- mongo(collection="students", db="college")

# 2. Insert 6 student documents
con$insert('[
 {"name":"Arun","dept":"CSE","marks":85,"skills":["R","Python"]},
 {"name":"Ravi","dept":"ECE","marks":75,"skills":["Java","R"]},
 {"name":"Priya","dept":"CSE","marks":90,"skills":["Python","SQL"]},
 {"name":"Kumar","dept":"IT","marks":40,"skills":["R","Java"]},
 {"name":"Anu","dept":"ECE","marks":65,"skills":["C","R"]},
 {"name":"Ram","dept":"IT","marks":35,"skills":["Python"]}
]')

# Insert one document using data frame
df <- data.frame(name="John", dept="CSE", marks=80)
con$insert(df)

# Display document count
con$count()

# 3. Retrieve with condition, projection and sorting
con$find('{"marks":{"$gt":60}}',
         fields='{"name":1,"marks":1,"_id":0}',
         sort='{"marks":-1}')

# 4. Count students knowing R
con$count('{"skills":"R"}')

# 5. Update student marks
con$update('{"name":"Arun"}',
           '{"$set":{"marks":95}}')

# 6. Department-wise average marks
con$aggregate('[
 {"$group":{"_id":"$dept","avg_marks":{"$avg":"$marks"}}}
]')

# Delete students with marks below 45
con$remove('{"marks":{"$lt":45}}')

# 7. Load remaining documents into data frame
result <- con$find('{}')
print(result)

# Calculate average marks
mean(result$marks)