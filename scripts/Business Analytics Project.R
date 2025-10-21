#===================================================================================================================
# SPOTIFY API AUTHENTICATION
# NB: You need to set up a Spotify Developer account and app to obtain a client ID and client secret
# Code may take a while to load, depending on playlist and internet connection
#===================================================================================================================


# Install and load required packages
if (!require("httr")) install.packages("httr")
if (!require("jsonlite")) install.packages("jsonlite")
if (!require("dplyr")) install.packages("dplyr")
if (!require("tidyr")) install.packages("tidyr")
if (!require("stringr")) install.packages("stringr")

library(httr)
library(jsonlite)
library(dplyr)
library(tidyr)
library(stringr)


#===================================================================================================================
# AUTHENTICATING SPOTIFY API ACCESS
#===================================================================================================================

# Spotify API authentication
client_id <- "3224b305cccd49fd95b73a958fab5617"                           
client_secret <- "3ea69b44d60d4c59b8f37e3ee9f86719"                   
redirect_uri <- "http://[::1]:8000/callback"        
# Main execution
playlist_id <- "26h4XHTmtWxiwHEumHjBVU"                                       

# Get access token
get_spotify_access_token <- function(client_id, client_secret) {
  response <- POST(
    "https://accounts.spotify.com/api/token",
    authenticate(client_id, client_secret),
    body = list(grant_type = "client_credentials"),
    encode = "form"
  )
  content(response)$access_token
}

access_token <- get_spotify_access_token(client_id, client_secret)

timestamp <- format(Sys.time(), "%Y%m%d_%H%M%S")


#===================================================================================================================
# EXTRACTING PLAYLIST TRACK DATA
#===================================================================================================================

# Function to write matrix to CSV
write_matrix_to_csv <- function(matrix, filename) {
  # Add artist names as the first column
  df <- as.data.frame(cbind(Artist = rownames(matrix), matrix))
  
  # Write to CSV
  write.csv(df, filename, row.names = FALSE)
}

# Function to safely extract information from a track
safe_extract_track_info <- function(item) {
  tryCatch({
    # Print the structure of the item for debugging
    print(str(item))
    
    if (is.atomic(item)) {
      return(list(
        track_name = NA,
        artist_names = NA,
        available_markets = NA
      ))
    }
    
    track_name <- if ("track" %in% names(item) && "name" %in% names(item$track)) {
      item$track$name
    } else {
      NA
    }
    
    artist_names <- if ("track" %in% names(item) && "artists" %in% names(item$track)) {
      paste(sapply(item$track$artists, function(x) x$name), collapse = ", ")
    } else {
      NA
    }
    
    available_markets <- if ("track" %in% names(item) && "available_markets" %in% names(item$track)) {
      paste(item$track$available_markets, collapse = ", ")
    } else {
      NA
    }
    
    list(
      track_name = track_name,
      artist_names = artist_names,
      available_markets = available_markets
    )
  }, error = function(e) {
    message("Error processing track: ", e$message)
    list(
      track_name = NA,
      artist_names = NA,
      available_markets = NA
    )
  })
}

# Function to extract relevant information from a flattened track
extract_track_info <- function(flattened_track) {
  track_name <- flattened_track$track.name
  
  # Extract artist names
  artist_names <- if (!is.null(flattened_track$track.artists)) {
    artists <- flattened_track$track.artists[[1]]  # Access the first element of the list
    if (is.data.frame(artists)) {
      artists$name
    } else {
      "Unknown Artist"
    }
  } else {
    "Unknown Artist"
  }
  
  # Extract available markets
  available_markets <- if (!is.null(flattened_track$track.available_markets)) {
    paste(flattened_track$track.available_markets, collapse = ", ")
  } else {
    "No markets information"
  }
  
  return(list(
    track_name = track_name,
    artist_names = artist_names,
    available_markets = available_markets
  ))
}

# Function to get playlist tracks and create collaboration matrix
get_playlist_tracks <- function(playlist_id, access_token) {
  url <- paste0("https://api.spotify.com/v1/playlists/", playlist_id, "/tracks")
  all_tracks <- list()
  all_artists <- c()
  
  while (!is.null(url)) {
    response <- GET(url, add_headers(Authorization = paste("Bearer", access_token)))
    
    if (status_code(response) != 200) {
      stop("Error in API request: ", content(response, "text"))
    }
    
    content <- fromJSON(content(response, "text"), flatten = TRUE)
    
    if (!"items" %in% names(content)) {
      print("No 'items' found in content. Available fields:")
      print(names(content))
      break
    }
    
    # Extract and process tracks
    tracks <- content$items
    tracks_info <- lapply(1:nrow(tracks), function(i) extract_track_info(tracks[i,]))
    
    all_tracks <- c(all_tracks, tracks_info)
    
    # Extract all artists
    all_artists <- c(all_artists, unlist(lapply(tracks_info, function(x) x$artist_names)))
    
    # Update URL for next page
    url <- content[["next"]]  # Using [[ ]] instead of $
  }
  
  # Get unique artists
  unique_artists <- unique(all_artists)
  
  # Create collaboration matrix
  n_artists <- length(unique_artists)
  collab_matrix <- matrix(0, nrow = n_artists, ncol = n_artists)
  rownames(collab_matrix) <- colnames(collab_matrix) <- unique_artists
  
  # Fill collaboration matrix
  for (track in all_tracks) {
    artists <- track$artist_names
    if (length(artists) > 1) {
      for (i in 1:(length(artists)-1)) {
        for (j in (i+1):length(artists)) {
          collab_matrix[artists[i], artists[j]] <- collab_matrix[artists[i], artists[j]] + 1
          collab_matrix[artists[j], artists[i]] <- collab_matrix[artists[j], artists[i]] + 1
        }
      }
    }
  }
  
  # Convert list of tracks to data frame
  tracks_df <- do.call(rbind, lapply(all_tracks, function(x) {
    data.frame(
      track_name = x$track_name,
      artist_names = paste(x$artist_names, collapse = ", "),
      available_markets = x$available_markets,
      stringsAsFactors = FALSE
    )
  }))
  
  return(list(
    tracks = tracks_df,
    all_artists = unique_artists,
    collaboration_matrix = collab_matrix
  ))
}

# Function to get artist pairs and all artists
get_playlist_artists <- function(tracks) {
  artist_pairs <- list()
  all_artists <- unique(unlist(tracks$artist_names))
  
  for (i in 1:nrow(tracks)) {
    artists <- tracks$artist_names[[i]]
    if (length(artists) > 1) {
      pairs <- combn(artists, 2, simplify = FALSE)
      artist_pairs <- c(artist_pairs, pairs)
    }
  }
  
  return(list(artist_pairs = artist_pairs, all_artists = all_artists))
}




# Get playlist tracks
result <- get_playlist_tracks(playlist_id, access_token)


#===================================================================================================================
# GENERATING A COLLABORATION MATRIX (WHICH ARTISTS HAVE COLLABORATED IN THIS PLAYLIST)
#===================================================================================================================


# Write collaboration matrix to CSV
filename1 <- paste0(timestamp,"_collaboration_matrix",  ".csv")
write_matrix_to_csv(result$collaboration_matrix, filename1)
print("Collaboration matrix has been compiled and written to CSV")


#===================================================================================================================
# COLLECTING PLAYLIST ARTISTS' STATISTICS 
#===================================================================================================================

# Function to get playlist artists and corresponding followers and popularity
get_artist_info <- function(artist_name, access_token) {
  tryCatch({
    # Search for the artist
    search_url <- paste0("https://api.spotify.com/v1/search?q=", URLencode(artist_name), "&type=artist")
    search_response <- GET(search_url, add_headers(Authorization = paste("Bearer", access_token)))
    
    if (status_code(search_response) != 200) {
      message(paste("Error searching for artist:", artist_name, "- Status code:", status_code(search_response)))
      return(data.frame(name = artist_name, followers = NA_integer_, popularity = NA_integer_, genres = NA_character_, stringsAsFactors = FALSE))
    }
    
    search_content <- fromJSON(content(search_response, "text"))
    
    if (length(search_content$artists$items) == 0) {
      message(paste("No artists found for:", artist_name))
      return(data.frame(name = artist_name, followers = NA_integer_, popularity = NA_integer_, genres = NA_character_, stringsAsFactors = FALSE))
    }
    
    artist_id <- search_content$artists$items$id[1]
    
    # Get detailed artist info
    artist_url <- paste0("https://api.spotify.com/v1/artists/", artist_id)
    artist_response <- GET(artist_url, add_headers(Authorization = paste("Bearer", access_token)))
    
    if (status_code(artist_response) != 200) {
      message(paste("Error getting artist details for:", artist_name, "- Status code:", status_code(artist_response)))
      return(data.frame(name = artist_name, followers = NA_integer_, popularity = NA_integer_, genres = NA_character_, stringsAsFactors = FALSE))
    }
    
    artist <- fromJSON(content(artist_response, "text"))
    
    followers <- if (!is.null(artist$followers) && !is.null(artist$followers$total)) {
      as.integer(artist$followers$total)
    } else {
      NA_integer_
    }
    
    popularity <- if (!is.null(artist$popularity)) {
      as.integer(artist$popularity)
    } else {
      NA_integer_
    }
    
    genres <- if (!is.null(artist$genres) && length(artist$genres) > 0) {
      paste(artist$genres, collapse = ", ")
    } else {
      NA_character_
    }
    
    return(data.frame(
      name = artist_name,
      followers = followers,
      popularity = popularity,
      genres = genres,
      stringsAsFactors = FALSE
    ))
  }, error = function(e) {
    message(paste("Error in get_artist_info for", artist_name, ":", e$message))
    return(data.frame(name = artist_name, followers = NA_integer_, popularity = NA_integer_, genres = NA_character_, stringsAsFactors = FALSE))
  })
}
get_all_artists_info <- function(artist_names, access_token) {
  all_info <- lapply(artist_names, function(name) {
    info <- get_artist_info(name, access_token)
    Sys.sleep(0.1)  # Add a small delay between requests
    return(info)
  })
  
  # Combine all data frames
  result <- do.call(rbind, all_info)
  rownames(result) <- NULL
  return(result)
}


# Get artist information
artist_info <- get_all_artists_info(result$all_artists, access_token)


# Save artist info to CSV
filename2 <- paste0(timestamp, "_artist_info", ".csv")
write.csv(artist_info, filename2, row.names = FALSE)
print("Artist information has been compiled and written to CSV")


#===================================================================================================================
# COLLECTING MARKETS (THE COUNTRIES WHERE THE PLAYLIST SONGS ARE MARKETED)
#===================================================================================================================

# Function to get market counts
get_markets_from_tracks <- function(result) {
  # Extract available markets from each track
  all_markets <- lapply(result$tracks$available_markets, function(market_string) {
    # Only process if the market_string is not empty (i.e., not character(0))
    if (length(market_string) > 0 && market_string != "character(0)") {
      # Remove the "c(" at the beginning and ")" at the end, then split by comma
      markets <- strsplit(gsub("^c\\(|\\)$", "", market_string), ", ")[[1]]
      # Remove quotes from each market code
      return(gsub('"', '', markets))
    } else {
      return(NULL)  # Exclude empty entries
    }
  })
  
  # Flatten the list of markets and remove any NULL entries
  all_markets_flat <- unlist(all_markets)
  
  # Count occurrences of each market
  market_counts <- table(all_markets_flat)
  
  # Convert to data frame and sort by frequency
  market_df <- data.frame(
    market = names(market_counts),
    frequency = as.integer(market_counts)
  )
  
  # Sort by frequency in descending order
  market_df <- market_df[order(-market_df$frequency), ]
  
  return(market_df)
}

# Get available market information
market_counts <- get_markets_from_tracks(result)


# Save market counts to CSV
filename3 <- paste0(timestamp, "_market_counts", ".csv")
write.csv(market_counts, filename3, row.names = FALSE)
print("Market counts data have been compiled and written to CSV")
#===================================================================================================================