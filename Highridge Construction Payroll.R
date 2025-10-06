# Update installed packages
update.packages()
# Install a new package (replace 'packageName' with the desired package name)
installed.packages("packageName")
# To generate randomnames
if (!require("randomNames")) {
  install.packages("randomNames")
}
library(randomNames)

# To generate number of workers
generate_workers <- function(num_workers) {
  tryCatch({
    workers <- data.frame(
      name = randomNames(num_workers, which.names = "both"),
      gender = sample(c("Male", "Female"), num_workers, replace = TRUE),
      salary = sample(5000:35000, num_workers, replace = TRUE)
    )
    return(workers)
  }, error = function(e) {
    cat("Error generating workers:", conditionMessage(e), "\n")
    return(data.frame())
  })
}

#To generate payment slip
generate_payment_slip <- function(worker) {
  tryCatch({
    name <- worker$name
    salary <- worker$salary
    gender <- worker$gender
    
    # Determine employee level based on conditions
    if (salary > 10000 & salary < 20000) {
      level <- "A1"
    } else if (salary > 7500 & salary < 30000 & gender == "Female") {
      level <- "A5-F"
    } else {
      level <- "Unclassified"
    }
    
    # Create payment slip
    slip <- paste0(
      "\nPayment Slip\n",
      "Name: ", name, "\n",
      "Gender: ", gender, "\n",
      "Salary: $", format(salary, big.mark = ","), "\n",
      "Employee Level: ", level, "\n"
    )
    return(slip)
  }, error = function(e) {
    return(paste("Error generating payment slip for", worker$name, ":", conditionMessage(e)))
  })
}

# To generate payslips for the 400 workers
main <- function() {
  tryCatch({
    # Generate 400 workers
    workers <- generate_workers(400)
    
    if (nrow(workers) == 0) {
      stop("No workers generated")
    }
    
    # Generate and print payment slips
    for (i in 1:nrow(workers)) {
      cat(paste0("\nWorker ", i, ":\n"))
      cat(generate_payment_slip(workers[i, ]))
    }
  }, error = function(e) {
    cat("Error in main program:", conditionMessage(e), "\n")
  })
}

# Script Execution
main()
