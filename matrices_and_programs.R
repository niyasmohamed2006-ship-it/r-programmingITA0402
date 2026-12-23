# ==============================================================================
# Statistics with R Programming - Assignment (Matrices, Control Flow & Stats)
# ==============================================================================

# ------------------------------------------------------------------------------
# Question 1: Matrix Construction and Labeling
# ------------------------------------------------------------------------------
cat("=== QUESTION 1: MATRIX OPERATIONS ===\n\n")

# 1(a) 3x5 matrix filled column-wise (1 to 15), rows labeled A, B, C
m1 <- matrix(1:15, nrow = 3, ncol = 5, byrow = FALSE)
rownames(m1) <- c("A", "B", "C")
cat("1(a) 3x5 Matrix (column-wise, rows A, B, C):\n")
print(m1)

# 1(b) 2x4 matrix using even numbers only, filled row-wise
even_nums <- seq(2, 16, by = 2)
m2 <- matrix(even_nums, nrow = 2, ncol = 4, byrow = TRUE)
rownames(m2) <- c("R1", "R2")
colnames(m2) <- c("C1", "C2", "C3", "C4")
cat("\n1(b) 2x4 Even Numbers Matrix (row-wise):\n")
print(m2)

# 1(c) 5x5 square matrix filled column-wise, rows & cols labeled X1 to X5
m3 <- matrix(1:25, nrow = 5, ncol = 5, byrow = FALSE)
labels_x <- paste0("X", 1:5)
rownames(m3) <- labels_x
colnames(m3) <- labels_x
cat("\n1(c) 5x5 Square Matrix (column-wise, X1 to X5):\n")
print(m3)

# 1(d) 3x3 matrix with random numbers (1 to 100), filled row-wise
set.seed(123)
rand_vals <- sample(1:100, 9, replace = FALSE)
m4 <- matrix(rand_vals, nrow = 3, ncol = 3, byrow = TRUE)
rownames(m4) <- c("R1", "R2", "R3")
colnames(m4) <- c("C1", "C2", "C3")
cat("\n1(d) 3x3 Random Matrix (1 to 100, row-wise):\n")
print(m4)

# ------------------------------------------------------------------------------
# Question 2: Palindrome, Leap Year & Uniform Distribution Intervals
# ------------------------------------------------------------------------------
cat("\n=== QUESTION 2: NUMBERS, LEAP YEAR & RANDOM DISTRIBUTION ===\n\n")

# 2(a) Reverse a given number and check if it is a palindrome
check_palindrome <- function(num) {
  original <- num
  reversed <- 0
  while (num > 0) {
    digit <- num %% 10
    reversed <- reversed * 10 + digit
    num <- num %/% 10
  }
  is_pal <- (original == reversed)
  cat("Original:", original, "| Reversed:", reversed,
      "| Palindrome:", ifelse(is_pal, "YES", "NO"), "\n")
}

cat("2(a) Palindrome Check:\n")
check_palindrome(12321)
check_palindrome(12345)

# 2(b) Check whether a given year is a leap year or not
check_leap_year <- function(year) {
  is_leap <- (year %% 4 == 0 && year %% 100 != 0) || (year %% 400 == 0)
  cat("Year", year, "->", ifelse(is_leap, "Leap Year", "Not a Leap Year"), "\n")
}

cat("\n2(b) Leap Year Check:\n")
check_leap_year(2024)
check_leap_year(1900)
check_leap_year(2000)
check_leap_year(2026)

# 2(c) 100 random numbers from Uniform(1, 50) & count per interval of size 10
set.seed(42)
u_nums <- runif(100, min = 1, max = 50)
intervals <- cut(u_nums, breaks = seq(0, 50, by = 10),
                 right = TRUE, include.lowest = TRUE)
interval_counts <- table(intervals)
cat("\n2(c) Frequency Count of 100 Uniform(1, 50) Numbers (size 10):\n")
print(interval_counts)
cat("Total Count:", sum(interval_counts), "\n")

# ------------------------------------------------------------------------------
# Question 3: Matrix Addition, Multiplication, Transpose & Determinant
# ------------------------------------------------------------------------------
cat("\n=== QUESTION 3: MATRIX ALGEBRA ===\n\n")

A <- matrix(c(2, 1, 3, 4, 0, 5, 1, 2, 6), nrow = 3, ncol = 3, byrow = TRUE)
B <- matrix(c(1, 3, 2, 4, 1, 5, 2, 3, 1), nrow = 3, ncol = 3, byrow = TRUE)
rownames(A) <- colnames(A) <- c("R1", "R2", "R3")
rownames(B) <- colnames(B) <- c("R1", "R2", "R3")

cat("Matrix A:\n"); print(A)
cat("\nMatrix B:\n"); print(B)

# 3(a) Addition and Multiplication
cat("\n3(a) Matrix Addition (A + B):\n"); print(A + B)
cat("\n3(a) Matrix Multiplication (A %*% B):\n"); print(A %*% B)
cat("\n3(a) Element-wise Multiplication (A * B):\n"); print(A * B)

# 3(b) Transpose and Determinant
cat("\n3(b) Transpose of Matrix A:\n"); print(t(A))
cat("\n3(b) Determinant of Matrix A:", det(A), "\n")
