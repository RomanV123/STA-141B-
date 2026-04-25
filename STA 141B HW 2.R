# Read the log file
lines <- readLines("C:\\Users\\mothe\\Downloads\\MergedAuth.log", warn = FALSE)

# Regex pattern to match log lines
pattern <- "^(\\w+ +\\d+ \\d+:\\d+:\\d+) (\\S+) (\\S+?)(\\[\\d+\\])?: (.+)$"

# Match lines and inspect non-matching
matches <- grepl(pattern, lines)
non_matching <- lines[!matches]
head(non_matching)
# Looking at non matching we notice that lines 5 and 6 are log lines that are considered non matching.
# They do not have PID so we must tweak our regex to have an optional PID

# Track which log file each line belongs to
log_file <- rep(NA, length(lines))
current_log <- NA
for (i in seq_along(lines)) {
  if (grepl("^# ", lines[i])) {
    current_log <- sub("^# ", "", lines[i])
  }
  log_file[i] <- current_log
}

# Parse matched lines into data frame using regexec and regmatches
m <- regmatches(lines, regexec(pattern, lines))
df <- data.frame(
  date     = sapply(m, '[', 2),
  host     = sapply(m, '[', 3),
  app      = sapply(m, '[', 4),
  PID      = sapply(m, '[', 5),
  message  = sapply(m, '[', 6),
  log_file = log_file
)

# Clean PID column by removing brackets
df$PID <- gsub("\\[|\\]", "", df$PID)

# Remove NA rows (blank lines and header lines that didnt match pattern)
df <- na.omit(df)

# ---- Data Validation ----

# How many log files are there and what are their names?
log_headers <- lines[grepl("^# ", lines)]
length(log_headers)
print(log_headers)

# Verify PIDs are all numbers

sum(df$PID == "")                              # how many empty PIDs
all(grepl("^\\d+$", df$PID[df$PID != ""]))    # are all non-empty PIDs digits?

# How many lines are in each log file?
table(df$log_file)

#Range of date
head(df$date)
df$date = strptime(df$date, format = "%b %d %H:%M:%S")
head(df$date)

range(df$date)
tapply(df$date, df$log_file, range)

tapply(df$date, df$log_file, function(x) {
  difftime(max(x), min(x), units = "days")
})
unique(df$app)
unique(df$app[grepl("\\d", df$app)])

# is the host value constant/the same for all records in each log file?
tapply(df$host, df$log_file, unique)

#What are the most common apps (daemons/programs) that are logging information on each of the different hosts?
table(df$app)
tapply(df$app, df$log_file, table)
tapply(df$app, df$log_file, function(x){
  tail(sort(table(x)), 5)
})

#finding logging hosts

unique(df$host[grepl("\\d+-\\d+", df$host)])
length(unique(df$host[grepl("\\d+-\\d+", df$host)]))
tapply(df$host, df$log_file, function(x) {
  unique(x[grepl("\\d+-\\d+", x)])
})


# see all unique message patterns
head(unique(df$message), 100)
# extract first word of every message
first_words <- gsub("^(\\w+).*", "\\1", df$message)
table(first_words)
df[grepl("Accepted", df$message), ]

successful = df[grepl("Accepted", df$message), ]
pattern_login = "Accepted \\S+ for (\\S+) from (\\S+)"
m_login = regmatches(successful$message, regexec(pattern_login, successful$message))
usernames = sapply(m_login, '[',2)
ips = sapply(m_login, '[', 3)

head(pattern_login)
head(m_login)
head(usernames)
head(ips)
unique(usernames)
unique(ips)


#find the invalid user login/ids

invalid = df[grepl("Invalid", df$message), ]
pattern_login_error = "Invalid user (\\S+) from (\\S+)"
m_login_error = regmatches(invalid$message, regexec(pattern_login_error, invalid$message))
usernames_error = sapply(m_login_error, '[',2)
ips_error = sapply(m_login_error, '[',3)

head(usernames_error)
head(ips_error)

#Question: Were there multiple invalid user logins from the same IP addresses? 
#Yes, using:

table(ips_error)

#we see that there are occasionally dozens of logins using the same ip addresses. 

#Were there valid logins from those IP addresses?

table(ips)
unique(ips_error[ips_error %in% ips])
sort(table(ips_error), decreasing = TRUE)
sort(table(ips), decreasing = TRUE)
sort(table(usernames_error), decreasing = TRUE)

#To check for Ip address networks, we can grab the first 2 octets and check for their host/network bits

network_prefix2 = gsub("^\\d+\\.\\d+).*", "\\1", ips_error)
network_prefix3 = gsub("^\\d+\\.\\d+.\\d+).*", "\\1", ips_error)
sort(table(network_prefix2), decreasing = TRUE)
sort(table(network_prefix3), decreasing = TRUE)


#leaving off the final question

auth_failures <- df[grepl("authentication failures", df$message, ignore.case = TRUE), ]

# verify it's a data frame
class(auth_failures)
nrow(auth_failures)
head(auth_failures)

# get the unique PIDs from auth failures
failure_pids <- unique(auth_failures$PID)
# find all lines with those PIDs that contain an IP address
pid_lines <- df[df$PID %in% failure_pids & grepl("\\d+\\.\\d+\\.\\d+\\.\\d+", df$message), ]
head(pid_lines$message)
pattern_ip = "\\d+\\.\\d+\\.\\d+\\.\\d+"
m_failures = regmatches(pid_lines$message, regexpr(pattern_ip, pid_lines$message))
sort(table(m_failures), decreasing = TRUE)
