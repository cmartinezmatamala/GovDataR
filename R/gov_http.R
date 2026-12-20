# Internal read-only transport. No credentials, redirects, cache or arbitrary hosts.
.gov_adapter_hosts <- c(cl_datosgob = "datos.gob.cl",
  cl_mdsf_bidat = "bid-ckan.ministeriodesarrollosocial.gob.cl",
  cl_minsal_deis = "datos.gob.cl", int_worldbank = "api.worldbank.org",
  int_eurostat = "ec.europa.eu", int_oecd = "sdmx.oecd.org")

.gov_fail <- function(code) {
  stop(structure(list(message = code, call = NULL), class = c("gov_fetch_error","error","condition")))
}
.gov_assert <- function(ok, code) if (!isTRUE(ok)) .gov_fail(code)
.gov_scalar <- function(x) if (length(x) == 1L && is.atomic(x) && !is.na(x)) as.character(x) else NA_character_
.gov_string <- function(x, pattern, name) {
  if (!is.character(x) || length(x) != 1L || is.na(x) || !grepl(pattern, x, perl = TRUE))
    stop(paste("Invalid", name), call. = FALSE)
  x
}
.gov_int <- function(x, min, max, name) {
  if (!is.numeric(x) || length(x) != 1L || is.na(x) || !is.finite(x) ||
      x != floor(x) || x < min || x > max)
    stop(paste("Invalid", name), call. = FALSE)
  as.integer(x)
}
.gov_years <- function(x, max_years = 5L) {
  if (!is.numeric(x) || !length(x) || length(x) > max_years || anyNA(x) ||
      any(!is.finite(x) | x != floor(x) | x < 1960 | x > 2100) ||
      anyDuplicated(x) || !identical(sort(as.integer(x)), as.integer(seq.int(min(x),max(x)))))
    stop("Years must be a short contiguous sequence of distinct integer years.",call.=FALSE)
  sort(as.integer(x))
}
.gov_params <- function(params, defaults) {
  if (!is.list(params) || (length(params) &&
      (is.null(names(params)) || anyNA(names(params)) || any(!nzchar(names(params))) ||
       anyDuplicated(names(params)) || !all(names(params) %in% names(defaults)))))
    stop("Unknown, unnamed or duplicate request parameters.",call.=FALSE)
  defaults[names(params)] <- params
  defaults
}
.gov_qs <- function(url, args) {
  encode <- function(x) utils::URLencode(as.character(x), reserved = TRUE)
  paste0(url,"?",paste(paste0(names(args),"=",vapply(args,encode,character(1))),collapse="&"))
}
.gov_url_allowed <- function(url, host) {
  is.character(url) && length(url) == 1L && !is.na(url) &&
    startsWith(url,paste0("https://",host,"/")) &&
    !grepl("[[:space:]#]|\\\\",url) &&
    !grepl("(^|/)\\.\\.(/|$)",sub("\\?.*$","",url))
}
.gov_timestamp <- function() format(Sys.time(),tz="UTC",format="%Y-%m-%dT%H:%M:%SZ")
.gov_log_empty <- function() data.frame(url=character(), time_utc=character(),
  attempt=integer(), http=integer(), bytes=double(), md5=character(),
  status=character(), stringsAsFactors=FALSE)

# Return bytes only in memory; log metadata and discard the download temp file.
.gov_transport <- function(url, host, timeout, max_bytes, accept, record) {
  .gov_assert(.gov_url_allowed(url,host),"URL_NOT_ALLOWED")
  for (attempt in 1:2) {
    result <- (function() {
      path <- tempfile("govdatar_http_")
      con <- base::file(path,"wb")
      on.exit({ if (!is.null(con)) try(close(con),silent=TRUE); unlink(path) },add=TRUE)
      n <- 0
      overflow <- FALSE
      h <- curl::new_handle(connecttimeout=min(15,timeout),timeout=timeout,
        followlocation=FALSE,ssl_verifypeer=TRUE,ssl_verifyhost=2,
        useragent="GovDataR/0.0.2.9000",httpget=TRUE)
      curl::handle_setheaders(h,Accept=accept)
      response <- tryCatch(curl::curl_fetch_stream(url,function(chunk) {
        n <<- n + length(chunk)
        if (n > max_bytes) {
          overflow <<- TRUE
          stop("Response exceeds configured limit.",call.=FALSE)
        }
        writeBin(chunk,con)
        invisible(NULL)
      },handle=h),error=function(e) NULL)
      close(con); con <- NULL
      code <- if(is.null(response)) NA_integer_ else as.integer(response$status_code)
      state <- if(overflow) "RESPONSE_TOO_LARGE" else if(is.null(response)) "TRANSPORT_ERROR" else
        if(code==200L) "HTTP_OK" else if(code==429L) "RATE_LIMITED" else "HTTP_REJECTED"
      hash <- if(!is.null(response) && !overflow) unname(as.character(tools::md5sum(path))) else ""
      record(data.frame(url=url,time_utc=.gov_timestamp(),attempt=attempt,
        http=code,bytes=n,md5=hash,status=state,stringsAsFactors=FALSE))
      if(state == "HTTP_OK") {
        bytes <- readBin(path,"raw",n=as.integer(n))
        .gov_assert(length(bytes)==n && n>0,"EMPTY_OR_INCOMPLETE_RESPONSE")
        list(ok=TRUE,raw=bytes,md5=hash,http=code,status=state,retry=FALSE)
      } else list(ok=FALSE,status=state,
        retry=!overflow && (is.null(response) || code %in% c(408L,500L,502L,503L,504L)))
    })()
    if (result$ok) return(result)
    if (attempt==2L || !result$retry) .gov_fail(result$status)
    Sys.sleep(2)
  }
  .gov_fail("TRANSPORT_ERROR")
}

.gov_json <- function(raw) {
  .gov_assert(is.raw(raw) && length(raw)>0L && !any(raw==as.raw(0)),"INVALID_JSON_BYTES")
  s <- rawToChar(raw)
  .gov_assert(validUTF8(s),"INVALID_JSON_UTF8")
  tryCatch(jsonlite::fromJSON(s,simplifyVector=FALSE),
           error=function(e) .gov_fail("INVALID_JSON"))
}
.gov_integer_text <- function(x, lower=0, upper=2^53-1) {
  x <- trimws(as.character(x))
  y <- suppressWarnings(as.numeric(x))
  ok <- !is.na(x) & grepl("^[0-9]+(\\.0+)?$",x) & is.finite(y) &
    y >= lower & y <= upper
  y[!ok] <- NA_real_
  y
}
.gov_numeric_text <- function(x) {
  x <- trimws(as.character(x)); y <- suppressWarnings(as.numeric(x))
  miss <- is.na(x) | x %in% c("","NA","NULL",":")
  .gov_assert(all(miss | is.finite(y)),"INVALID_NUMERIC_VALUE")
  y[miss] <- NA_real_; y
}

# Reversible UTF-8 or CP1252 decoding. Read only columns in an explicit contract.
.gov_csv_project <- function(raw, fields = NULL, allow_cp1252 = FALSE) {
  .gov_assert(is.raw(raw) && length(raw)>0L && !any(raw==as.raw(0)),"INVALID_CSV_BYTES")
  original <- rawToChar(raw)
  encoding <- "UTF-8"
  if(validUTF8(original)) {
    s <- original; Encoding(s) <- "UTF-8"
  } else {
    .gov_assert(allow_cp1252,"CSV_NOT_UTF8")
    s <- iconv(original,from="CP1252",to="UTF-8",sub=NA_character_)
    back <- iconv(s,from="UTF-8",to="CP1252",sub=NA_character_)
    .gov_assert(!is.na(s) && !is.na(back) && identical(charToRaw(back),raw),
                "CSV_ENCODING_NOT_REVERSIBLE")
    encoding <- "CP1252"
  }
  if(startsWith(s,intToUtf8(65279))) s <- substring(s,2L)
  tmp <- tempfile("govdatar_csv_"); on.exit(unlink(tmp),add=TRUE)
  writeBin(charToRaw(enc2utf8(s)),tmp)
  header <- readLines(tmp,n=1L,encoding="UTF-8",warn=FALSE)
  .gov_assert(length(header)==1L && nzchar(header),"CSV_HEADER_MISSING")
  for(sep in c(",",";","\t","|")) {
    h <- tryCatch(utils::read.table(text=header,header=FALSE,sep=sep,quote='"',
      comment.char="",colClasses="character",fill=FALSE,na.strings=NULL,
      check.names=FALSE,row.names=NULL),error=function(e) NULL)
    if(is.null(h) || nrow(h)!=1L || ncol(h)<2L) next
    cols <- trimws(unlist(h[1,],use.names=FALSE))
    if(anyNA(cols)||any(!nzchar(cols))||anyDuplicated(cols)) next
    want <- if(is.null(fields)) cols else fields
    if(!all(want %in% cols)) next
    ix <- match(want,cols)
    classes <- rep("NULL",length(cols));classes[ix] <- "character"
    data <- tryCatch(withCallingHandlers(utils::read.table(tmp,header=FALSE,skip=1L,
        sep=sep,quote='"',comment.char="",col.names=paste0("V",seq_along(cols)),
        colClasses=classes,row.names=NULL,fill=FALSE,fileEncoding="UTF-8",
        check.names=FALSE,na.strings=c("","NA","NULL","None"),strip.white=TRUE),
      warning=function(w) {
        if(grepl("incomplete final line|incompleta",conditionMessage(w),ignore.case=TRUE))
          invokeRestart("muffleWarning") else stop("CSV_PARSE_WARNING",call.=FALSE)
      }),error=function(e) NULL)
    if(!is.null(data) && nrow(data)>0L && all(paste0("V",ix)%in%names(data))) {
      data <- data[,paste0("V",ix),drop=FALSE]
      names(data)<-want
      attr(data,"source_encoding")<-encoding
      return(data)
    }
  }
  .gov_fail("CSV_CONTRACT_NOT_VALIDATED")
}
