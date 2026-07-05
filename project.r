# Create student dataset
students <- data.frame(
  Name = c("Rahul", "Amit", "Sneha", "Priya", "Karan", "Neha", "Rohit", "Pooja"),
  Math = c(85, 78, 92, 88, 60, 75, 80, 95),
  Science = c(90, 70, 85, 92, 65, 80, 78, 89),
  English = c(88, 75, 90, 85, 70, 82, 76, 91)
)

print("Student Data:")
print(students)


# Function to assign grade
assign_grade <- function(avg) {
  if (avg >= 90) {
    return("A+")
  } else if (avg >= 80) {
    return("A")
  } else if (avg >= 70) {
    return("B")
  } else if (avg >= 60) {
    return("C")
  } else {
    return("Fail")
  }
}

# Add Total and Average
students$Total <- students$Math + students$Science + students$English
students$Average <- students$Total / 3

# Assign Grades using loop
grades <- c()
for (i in 1:nrow(students)) {
  grades[i] <- assign_grade(students$Average[i])
}

students$Grade <- grades

print("Updated Data:")
print(students)




# Average marks of each subject
cat("Average Math:", mean(students$Math), "\n")
cat("Average Science:", mean(students$Science), "\n")
cat("Average English:", mean(students$English), "\n")

# Highest and Lowest scorer
topper <- students[which.max(students$Total), ]
low <- students[which.min(students$Total), ]

cat("Topper:", topper$Name, "\n")
cat("Lowest Scorer:", low$Name, "\n")




barplot(students$Total,
        names.arg = students$Name,
        main = "Total Marks of Students",
        xlab = "Students",
        ylab = "Marks")
        
        
        
grade_table <- table(students$Grade)

pie(grade_table,
    main = "Grade Distribution")
    
    
    
    
hist(students$Average,
     main = "Distribution of Average Marks",
     xlab = "Average Marks")
     
     
     
boxplot(students$Math,
        students$Science,
        students$English,
        names = c("Math", "Science", "English"),
        main = "Subject-wise Performance")     
        
        
        
write.csv(students, "student_results.csv", row.names = FALSE)
cat("Data saved to CSV file\n")




# Pass/Fail count
pass_count <- sum(students$Grade != "Fail")
fail_count <- sum(students$Grade == "Fail")

cat("Pass:", pass_count, "\n")
cat("Fail:", fail_count, "\n")

# Students above 80 average
high_performers <- subset(students, Average > 80)
print("High Performers:")
print(high_performers)