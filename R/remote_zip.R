# Files from a zip archive on a web server, without downloading the
# archive: the server must support HTTP range requests. The central
# directory at the end of the archive lists the files and where they start;
# only the files asked for are downloaded and inflated (deflate or stored;
# ZIP64 archives over 4 GB included). Used for the MaStR export (3+ GB, of
# which a few MB are needed).

# bytes from to (0-based, inclusive) of a URL
http_range <- function(url, from, to) {
  handle <- curl::new_handle()
  curl::handle_setheaders(handle, Range = sprintf("bytes=%.0f-%.0f", from, to))
  response <- curl::curl_fetch_memory(url, handle = handle)
  if (response$status_code != 206) {
    stop("No range request possible (HTTP ", response$status_code, "): ", url)
  }
  response$content
}

# little-endian unsigned integer of n bytes at position pos (1-based)
read_le <- function(bytes, pos, n) sum(as.numeric(bytes[pos:(pos + n - 1)]) * 256^(0:(n - 1)))

# position (1-based) of the last occurrence of a 4-byte signature
find_signature <- function(bytes, signature) {
  hits <- which(bytes[seq_len(length(bytes) - 3)] == signature[1])
  hits <- hits[map_lgl(hits, \(i) all(bytes[i:(i + 3)] == signature))]
  if (length(hits) == 0) NA_integer_ else max(hits)
}

# files of the archive at url whose names match pattern (regular
# expression), written to dir_out; returns their paths
remote_zip_extract <- function(url, pattern, dir_out) {
  head <- curl::curl_fetch_memory(url, handle = curl::new_handle(nobody = TRUE))
  size <- as.numeric(curl::parse_headers_list(head$headers)[["content-length"]])

  # end of central directory (with a ZIP64 record for archives > 4 GB)
  tail_start <- max(0, size - 65557)
  tail <- http_range(url, tail_start, size - 1)
  eocd <- find_signature(tail, as.raw(c(0x50, 0x4b, 0x05, 0x06)))
  if (is.na(eocd)) stop("Not a zip archive: ", url)
  cd_size <- read_le(tail, eocd + 12, 4)
  cd_offset <- read_le(tail, eocd + 16, 4)
  if (cd_offset == 0xFFFFFFFF || cd_size == 0xFFFFFFFF) {
    locator <- find_signature(tail, as.raw(c(0x50, 0x4b, 0x06, 0x07)))
    z64 <- http_range(url, read_le(tail, locator + 8, 8), read_le(tail, locator + 8, 8) + 55)
    cd_size <- read_le(z64, 41, 8)
    cd_offset <- read_le(z64, 49, 8)
  }
  cd <- http_range(url, cd_offset, cd_offset + cd_size - 1)

  # entries of the central directory
  entries <- list()
  pos <- 1
  while (pos + 46 <= length(cd) && read_le(cd, pos, 4) == 0x02014b50) {
    name_len <- read_le(cd, pos + 28, 2)
    extra_len <- read_le(cd, pos + 30, 2)
    comment_len <- read_le(cd, pos + 32, 2)
    entry <- list(
      name = rawToChar(cd[(pos + 46):(pos + 45 + name_len)]),
      method = read_le(cd, pos + 10, 2),
      crc = cd[(pos + 16):(pos + 19)],
      compressed = read_le(cd, pos + 20, 4),
      size = read_le(cd, pos + 24, 4),
      offset = read_le(cd, pos + 42, 4)
    )
    # ZIP64 extra field: the 64-bit values of the fields set to 0xFFFFFFFF
    extra_pos <- pos + 46 + name_len
    extra_end <- extra_pos + extra_len
    while (extra_pos + 4 <= extra_end) {
      id <- read_le(cd, extra_pos, 2)
      len <- read_le(cd, extra_pos + 2, 2)
      if (id == 1) {
        p <- extra_pos + 4
        for (f in c("size", "compressed", "offset")) {
          if (entry[[f]] == 0xFFFFFFFF) {
            entry[[f]] <- read_le(cd, p, 8)
            p <- p + 8
          }
        }
      }
      extra_pos <- extra_pos + 4 + len
    }
    entries[[length(entries) + 1]] <- entry
    pos <- extra_end + comment_len
  }

  matched <- keep(entries, \(e) str_detect(e$name, pattern))
  if (length(matched) == 0) stop("No file matching ", pattern, " in ", url)
  dir.create(dir_out, showWarnings = FALSE, recursive = TRUE)
  map_chr(matched, \(e) {
    local <- http_range(url, e$offset, e$offset + 29)
    start <- e$offset + 30 + read_le(local, 27, 2) + read_le(local, 29, 2)
    data <- http_range(url, start, start + e$compressed - 1)
    content <- if (e$method == 0) {
      data
    } else if (e$method == 8) {
      # raw deflate wrapped as gzip (header, data, CRC-32, size mod 2^32)
      size_le <- as.raw((e$size %/% 256^(0:3)) %% 256)
      memDecompress(c(as.raw(c(0x1f, 0x8b, 8, 0, 0, 0, 0, 0, 0, 0xff)), data, e$crc, size_le),
                    type = "gzip")
    } else {
      stop("Unsupported compression method ", e$method, " for ", e$name)
    }
    path <- file.path(dir_out, basename(e$name))
    writeBin(content, path)
    path
  })
}
