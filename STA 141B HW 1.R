lines      <- readLines(gzfile("C:/Users/mothe/OneDrive/Desktop/offline.gz"))
data_lines <- lines[grepl("^t=", lines)]

parse_one_device <- function(device_token) { #parse tokens past 5 and above
  parts        <- strsplit(device_token, "=")[[1]] #this splits the mac address with the rest of the tokens past 5 
  mac          <- parts[1]
  measurements <- strsplit(parts[2], ",")[[1]]
  signal       <- measurements[1]
  channel      <- measurements[2]
  device_type  <- measurements[3]
  data.frame(mac, signal, channel, device_type) #creates a data frame
}

parse_one_line <- function(line)  { #parse first 4 columns
  
  tokens        <- strsplit(line, ";")[[1]]
  t             <- strsplit(tokens[1], "=")[[1]][2]
  id            <- strsplit(tokens[2], "=")[[1]][2]
  pos_raw       <- strsplit(tokens[3], "=")[[1]][2]
  pos           <- strsplit(pos_raw, ",")[[1]]
  pos_x         <- pos[1]
  pos_y         <- pos[2]
  pos_z         <- pos[3]
  degree        <- strsplit(tokens[4], "=")[[1]][2]
  device_tokens <- tokens[5:length(tokens)]
  
  # check if there are no detected devices before trying to parse them
  if(length(tokens) <= 4) {
    return(data.frame(t, id, pos_x, pos_y, pos_z, degree,
                      mac=NA, signal=NA, channel=NA, device_type=NA))
  }
                   
  devices <- lapply(device_tokens, parse_one_device)
  devices_df    <- do.call(rbind, devices) #calls a function using lists as an argument
  cbind(data.frame(t, id, pos_x, pos_y, pos_z, degree), devices_df)
}
#parse_one_line(data_lines[1]) (tester)
#results <- lapply(data_lines[1:10000], parse_one_line)

results <- lapply(data_lines[1:50000], parse_one_line)
df      <- do.call(rbind, results)
print(head(df))

par(mar = c (4,4,2,2))
hist(as.numeric(df$signal),
     main = "Signal Strength Distribution",
     xlab = "Signal")

rows = nrow(df)
col = ncol(df)
summary(as.numeric(df$signal))

print(rows)
print(col)

#Troubleshooting functions, I noticed that my max is 315, it should all be negative.

bad_signal = df[as.numeric(df$signal)>0, ]
print(bad_signal)

# find rows where signal is NA
na_rows <- df[is.na(as.numeric(df$signal)), ]
print(na_rows)

# find the raw line that caused the problem
bad_t <- "1139671993259"
bad_line <- data_lines[grepl(bad_t, data_lines)]
print(bad_line)
     



