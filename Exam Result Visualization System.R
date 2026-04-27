
students <- data.frame(
  Name = character(),
  Math = numeric(),
  Science = numeric(),
  English = numeric(),
  stringsAsFactors = FALSE
)

repeat {
  cat("\n===== Exam Result Visualization System =====\n")
  cat("1. Add Student Data\n")
  cat("2. View Data\n")
  cat("3. Show Summary (Average & Topper)\n")
  cat("4. Bar Chart (Subject-wise)\n")
  cat("5. Pie Chart (Average Marks)\n")
  cat("6. Pass/Fail Analysis\n")
  cat("7. Exit\n")
  
  choice <- as.integer(readline("Enter your choice: "))
  
  # ---------------------------
  # Add Student
  # ---------------------------
  if (choice == 1) {
    name <- readline("Enter Name: ")
    math <- as.numeric(readline("Math marks: "))
    sci <- as.numeric(readline("Science marks: "))
    eng <- as.numeric(readline("English marks: "))
    
    new_row <- data.frame(Name=name, Math=math, Science=sci, English=eng)
    students <- rbind(students, new_row)
    
    cat("Student added!\n")
  }
  

  else if (choice == 2) {
    print(students)
  }

  else if (choice == 3) {
    students$Average <- rowMeans(students[,2:4])
    
    print("Average Marks:")
    print(students[, c("Name", "Average")])
    
    topper <- students[which.max(students$Average), ]
    cat("Topper:\n")
    print(topper)
  }
  
  
  else if (choice == 4) {
    if (nrow(students) == 0) {
      cat("No data available!\n")
    } else {
      barplot(
        t(as.matrix(students[,2:4])),
        beside=TRUE,
        legend=colnames(students[,2:4]),
        main="Subject-wise Marks",
        xlab="Students",
        ylab="Marks",
        names.arg=students$Name
      )
    }
  }
  

  else if (choice == 5) {
    if (nrow(students) == 0) {
      cat("No data available!\n")
    } else {
      avg_marks <- colMeans(students[,2:4])
      
      pie(
        avg_marks,
        labels=names(avg_marks),
        main="Average Marks Distribution"
      )
    }
  }
  
  
  else if (choice == 6) {
    students$Result <- ifelse(rowMeans(students[,2:4]) >= 40, "Pass", "Fail")
    
    print(students[, c("Name", "Result")])
    
    result_count <- table(students$Result)
    
    barplot(result_count, main="Pass vs Fail", ylab="Count")
  }
  

  else if (choice == 7) {
    cat("Exiting...\n")
    break
  }
  
  else {
    cat("Invalid choice!\n")
  }
}

