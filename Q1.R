#1. You are given six text files, 
#   Q1_CCS592.txt, Q1_CDS501.txt, Q1_CDS506.txt, Q1_CDS512.txt, Q1_CDS521.txt, and Q1_CDS523.txt. 
#   These six text files contain student’s names who register for six different courses offered by the CS USM. 
#   Answer the following questions using R commands:
#    a. Identify the courses which have the highest and the lowest number of students.
#    b. How many distinct students can be identified from these six courses?
#    c. Write a R function that receives a student’s name as parameter, and list all the courses
#       registered by that student.
#    d. List all the students who register for CDS512, and CDS521.
#    e. List all the students who register for CDS512, but not CDS521.
#    f. List all the students who register for CDS521, but not CDS512.
#    g. List of the students who do not register for CDS512 nor CDS521.
#    h. Identify the student(s) who register for three courses.

setwd("C:/Users/hp/Downloads/Q1")

ccs592 <- read.table("Q1_CCS592.txt", header = FALSE, stringsAsFactors = FALSE)[,1]
cds501 <- read.table("Q1_CDS501.txt", header = FALSE, stringsAsFactors = FALSE)[,1]
cds506 <- read.table("Q1_CDS506.txt", header = FALSE, stringsAsFactors = FALSE)[,1]
cds512 <- read.table("Q1_CDS512.txt", header = FALSE, stringsAsFactors = FALSE)[,1]
cds521 <- read.table("Q1_CDS521.txt", header = FALSE, stringsAsFactors = FALSE)[,1]
cds523 <- read.table("Q1_CDS523.txt", header = FALSE, stringsAsFactors = FALSE)[,1]

courses <- list(
  CCS592 = ccs592,
  CDS501 = cds501,
  CDS506 = cds506,
  CDS512 = cds512,
  CDS521 = cds521,
  CDS523 = cds523
)

# a. Count the number of students in each course
course_counts <- sapply(courses, length)
course_counts

# Course(s) with the most students
max_course <- names(course_counts[course_counts == max(course_counts)])

# Course(s) with the fewest students
min_course <- names(course_counts[course_counts == min(course_counts)])

cat("Course that have maximum number of students: ", max_course, "\n")
cat("Course that have minimum number of students: ", min_course, "\n")

# b. How many distinct students can be identified from these six courses?
all_students <- unlist(courses)
distinct_students <- unique(all_students)
num_distinct_students <- length(distinct_students)
cat("Number of distinct students across all courses:", num_distinct_students, "\n")
     
#c. Write a R function that receives a student’s name as parameter, and list all the courses registered by that student.
getCoursesByStudent <- function(name) {
  enrolled <- names(courses)[sapply(courses, function(course) name %in% course)]
  
  if (length(enrolled) == 0) {
    cat(name, "did not register for any course.\n")
  } else {
    cat(name, "registered for:", paste(enrolled, collapse = ", "), "\n")
  }
}
                                    
getCoursesByStudent("NAME111")

# d. List all the students who register for CDS512, and CDS521.
both_512_521 <- intersect(cds512, cds521)
cat("Students who register for both CDS512 and CDS521:\n")
print(both_512_521)

# e. List all the students who register for CDS512, but not CDS521.
only_512 <- setdiff(cds512, cds521)
cat("Students who register for CDS512 but not CDS521:\n")
print(only_512) 

# f. List all the students who register for CDS521, but not CDS512.
only_521 <- setdiff(cds521, cds512)
cat("Students who register for CDS521 but not CDS512:\n")
print(only_521)

# g. List of the students who do not register for CDS512 nor CDS521.
in_512_or_521 <- union(cds512, cds521)
not_512_521 <- setdiff(all_students, in_512_or_521)
cat("Students who did not register for CDS512 nor CDS521:\n")
print(not_512_521)    

# h. Identify the student(s) who register for three courses.
student_course_count <- table(all_students)
students_3_courses <- names(student_course_count[student_course_count == 3])
cat("Students registered for exactly three courses:\n")
print(students_3_courses)