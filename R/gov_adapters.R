gov_adapters <- function(enabled_only = FALSE) {
  if (!is.logical(enabled_only)||length(enabled_only)!=1L||is.na(enabled_only))
    stop("enabled_only must be TRUE or FALSE.",call.=FALSE)
  s <- gov_sources()
  s$implemented <- s$source_id %in% names(.gov_adapter_hosts)
  x <- s[,c("source_id","country","organization","license_review","adapter_status",
            "implemented","network_enabled","terms_url")]
  if(enabled_only) x <- x[x$network_enabled,,drop=FALSE]
  rownames(x) <- NULL
  x
}

.gov_result <- function(data, status="OK_STRUCTURAL_ONLY", diagnostics=list(), declaration=NA_character_) {
  list(data=data,status=status,diagnostics=diagnostics,license_declaration=declaration)
}
.gov_ckan <- function(raw) {
  j <- .gov_json(raw)
  .gov_assert(is.list(j) && isTRUE(j$success) && is.list(j$result),"CKAN_ACTION_FAILED")
  j$result
}
.gov_catalogue_parse <- function(raw, limit) {
  j <- .gov_ckan(raw); rows <- j$results; count <- suppressWarnings(as.numeric(.gov_scalar(j$count)))
  .gov_assert(is.list(rows) && is.finite(count) && count>=length(rows) &&
              length(rows)<=limit, "CKAN_CATALOGUE_SCHEMA")
  get <- function(x,key) .gov_scalar(x[[key]])
  out <- data.frame(dataset_id=vapply(rows,get,character(1),"id"),
    title=vapply(rows,get,character(1),"title"),
    license_id=vapply(rows,get,character(1),"license_id"),
    license_title=vapply(rows,get,character(1),"license_title"),
    stringsAsFactors=FALSE)
  .gov_assert(!anyNA(out$dataset_id)&&all(nzchar(out$dataset_id))&&!anyDuplicated(out$dataset_id) &&
    (count==0 || nrow(out)>0L),"CKAN_CATALOGUE_KEYS")
  .gov_result(out,"OK_CATALOGUE_PAGE",list(returned=nrow(out),catalogue_count=count,
     all_results_retrieved=count==nrow(out)), "LICENCE_PER_RESOURCE_NOT_VERIFIED")
}
.gov_worldbank_parse <- function(raw,country,years) {
  j <- .gov_json(raw)
  .gov_assert(length(j)==2L && is.list(j[[1]]) && is.list(j[[2]]),"WB_RESPONSE_SCHEMA")
  meta <- j[[1]]; rows <- j[[2]]
  page <- function(nm) suppressWarnings(as.numeric(.gov_scalar(meta[[nm]])))
  .gov_assert(isTRUE(page("page")==1)&&isTRUE(page("pages")==1)&&
    isTRUE(page("total")==length(rows))&&length(rows)==length(years),"WB_PAGE_OR_COVERAGE")
  ids <- vapply(rows,function(x) .gov_scalar(x$countryiso3code),character(1))
  indicator <- vapply(rows,function(x) .gov_scalar(x$indicator$id),character(1))
  dates <- vapply(rows,function(x) .gov_scalar(x$date),character(1))
  values <- vapply(rows,function(x) {
    if(is.null(x$value)) return(NA_real_)
    .gov_assert(is.numeric(x$value)&&length(x$value)==1L&&is.finite(x$value)&&x$value>0,
                "WB_INVALID_POPULATION")
    as.numeric(x$value)
  },numeric(1))
  .gov_assert(!anyNA(ids)&&all(ids==country)&&!anyNA(indicator)&&all(indicator=="SP.POP.TOTL") &&
      !anyNA(dates)&&!anyDuplicated(dates)&&setequal(dates,as.character(years)),
      "WB_COUNTRY_INDICATOR_OR_YEAR")
  out <- data.frame(country_iso3=ids,year=as.integer(dates),indicator=indicator,
                    value=values,unit="persons",stringsAsFactors=FALSE)
  out <- out[order(out$year),,drop=FALSE];rownames(out)<-NULL
  .gov_result(out,if(all(is.na(values))) "ALERT_NO_NUMERIC_OBSERVATIONS" else "OK_STRUCTURAL_ONLY",
    list(rows=nrow(out),missing_values=sum(is.na(values)),complete_year_keys=TRUE))
}
.gov_eurostat_parse <- function(raw,geo,year) {
  j <- .gov_json(raw)
  expected <- c(freq="A",unit="PC_GDP",sector="S13",na_item="TE",geo=geo,time=as.character(year))
  ids <- unlist(j$id,use.names=FALSE); size <- unlist(j$size,use.names=FALSE)
  .gov_assert(setequal(ids,names(expected))&&length(ids)==6L&&length(size)==6L&&
     all(size==1)&&is.list(j$dimension),"EUROSTAT_DIMENSIONS")
  for(k in names(expected)) {
    ix <- j$dimension[[k]]$category$index
    code <- if(!is.null(names(ix))) names(ix) else as.character(unlist(ix,use.names=FALSE))
    .gov_assert(length(code)==1L&&identical(code,unname(expected[k])),"EUROSTAT_FILTER_MISMATCH")
    if(!is.null(names(ix))) .gov_assert(identical(as.numeric(unlist(ix)),0),"EUROSTAT_INDEX")
  }
  extract <- function(x) {
    if(is.null(x)||length(x)==0L) return(NULL)
    .gov_assert(length(x)==1L&&(is.null(names(x))||identical(names(x),"0")),"EUROSTAT_SPARSE_INDEX")
    x[[1]]
  }
  v <- extract(j$value); flag <- extract(j$status)
  if(is.null(v)) v <- NA_real_ else .gov_assert(is.numeric(v)&&length(v)==1L&&is.finite(v)&&v>=0,"EUROSTAT_INVALID_VALUE")
  out <- data.frame(geo=geo,year=as.integer(year),freq="A",unit="PC_GDP",
    sector="S13",na_item="TE",value=as.numeric(v),flag=.gov_scalar(flag),
    stringsAsFactors=FALSE)
  .gov_result(out,if(is.na(v)) "ALERT_NO_NUMERIC_OBSERVATIONS" else "OK_STRUCTURAL_ONLY",
     list(rows=1L,missing_values=as.integer(is.na(v))))
}
.gov_oecd_parse <- function(raw,country,years) {
  d <- .gov_csv_project(raw)
  fields <- c("REF_AREA","TIME_PERIOD","OBS_VALUE")
  .gov_assert(all(fields %in% names(d)),"OECD_SCHEMA")
  .gov_assert(!anyNA(d$REF_AREA)&&all(d$REF_AREA==country)&&!anyNA(d$TIME_PERIOD)&&
    setequal(d$TIME_PERIOD,as.character(years))&&!anyDuplicated(d$TIME_PERIOD),
    "OECD_SCOPE_OR_SERIES_CARDINALITY")
  if("FREQ" %in% names(d)) .gov_assert(!anyNA(d$FREQ)&&all(d$FREQ=="A"),"OECD_FREQ")
  d$OBS_VALUE <- .gov_numeric_text(d$OBS_VALUE)
  d <- d[order(d$TIME_PERIOD),,drop=FALSE];rownames(d)<-NULL
  .gov_result(d,if(all(is.na(d$OBS_VALUE))) "ALERT_NO_NUMERIC_OBSERVATIONS" else "OK_STRUCTURAL_ONLY",
     list(rows=nrow(d),missing_values=sum(is.na(d$OBS_VALUE)),
          flow="OECD.SDD.NAD:DSD_NAAG@DF_NAAG",series_key=paste0("A.",country,".LES1M_FD4..")))
}

.gov_ckan_download_url <- function(url,host,pid,rid,fallback=NULL) {
  prefix <- paste0("https://",host,"/dataset/",pid,"/resource/",rid,"/download/")
  # Only deterministic scheme upgrade and relative URL resolution for the same host.
  if(!is.na(url)&&startsWith(url,paste0("http://",host,"/"))) url<-sub("^http://","https://",url)
  if(!is.na(url)&&startsWith(url,"/dataset/")) url<-paste0("https://",host,url)
  if(!is.na(url)&&startsWith(url,prefix)) {
    name <- substring(url,nchar(prefix)+1L)
    if(grepl("^[A-Za-z0-9_-][A-Za-z0-9_.-]*\\.[Cc][Ss][Vv]$",name)) return(url)
  }
  # A single explicit, previously audited route for the fixed September RSH resource.
  if(!is.null(fallback)&&startsWith(fallback,prefix)&&
     identical(fallback,paste0(prefix,"ind_89_90_202609.csv"))) return(fallback)
  .gov_fail("CKAN_DOWNLOAD_URL_NOT_VALIDATED")
}
.gov_ckan_resource <- function(get, host, pid, rid, allowed_license, fallback=NULL) {
  base <- paste0("https://",host,"/api/3/action/")
  pkg <- .gov_ckan(get(.gov_qs(paste0(base,"package_show"),list(id=pid)),2*1024^2)$raw)
  .gov_assert(identical(.gov_scalar(pkg$id),pid),"CKAN_DATASET_ID_MISMATCH")
  lic <- .gov_scalar(pkg$license_id)
  .gov_assert(!is.na(lic)&&lic %in% allowed_license,"CKAN_LICENSE_CHANGED_OR_MISSING")
  resources <- pkg$resources
  .gov_assert(is.list(resources),"CKAN_RESOURCES_MISSING")
  ids <- vapply(resources,function(x) .gov_scalar(x$id),character(1))
  .gov_assert(sum(ids==rid,na.rm=TRUE)==1L,"CKAN_RESOURCE_NOT_IN_DATASET")
  res <- resources[[which(ids==rid)]]
  .gov_assert(tolower(.gov_scalar(res$format))=="csv","CKAN_RESOURCE_NOT_CSV")
  declared_url <- .gov_scalar(res$url)
  u <- .gov_ckan_download_url(declared_url,host,pid,rid,fallback)
  list(url=u,license_id=lic,resource_id=rid,download_url_matches_metadata=identical(u,declared_url),
       resource_last_modified=.gov_scalar(res$last_modified))
}

.gov_rsh_parse <- function(raw) {
  d <- .gov_csv_project(raw,c("periodo","comuna","total de personas - comuna"),TRUE)
  p <- gsub("[^0-9]","",sub("\\.0+$","",trimws(d[[1]])))
  .gov_assert(!anyNA(p)&&all(p %in% c("202609","20260901","01092026","092026")),"RSH_PERIOD_MISMATCH")
  cut <- gov_normalize_cut(d[[2]])
  total <- .gov_integer_text(d[[3]],0)
  invalid <- is.na(cut)|is.na(total)
  rows <- unique(data.frame(period="2026-09",codigo_comuna=cut,total_rsh=total,
                             stringsAsFactors=FALSE))
  conflicts <- duplicated(rows$codigo_comuna)|duplicated(rows$codigo_comuna,fromLast=TRUE)
  diag <- list(input_rows=nrow(d),distinct_rows=nrow(rows),invalid_rows=sum(invalid),
    conflicting_rows=sum(conflicts),encoding=attr(d,"source_encoding"),
    coverage_certified=FALSE,repeated_communal_totals_not_summed=TRUE)
  if(any(invalid)||any(conflicts)) return(.gov_result(NULL,"ALERT_SOURCE_QUALITY",diag))
  rows<-rows[order(rows$codigo_comuna),,drop=FALSE];rownames(rows)<-NULL
  .gov_result(rows,"OK_STRUCTURAL_ONLY",diag)
}
.gov_deis_parse <- function(raw) {
  d <- .gov_csv_project(raw,c("EstablecimientoCodigo","ComunaCodigo","RegionCodigo"),TRUE)
  id <- .gov_integer_text(d$EstablecimientoCodigo,1,999999)
  cut <- gov_normalize_cut(d$ComunaCodigo)
  region <- .gov_integer_text(d$RegionCodigo,1,16)
  region_key <- rep(NA_character_,length(region))
  region_key[!is.na(region)] <- sprintf("%02d",as.integer(region[!is.na(region)]))
  invalid <- is.na(id)|is.na(cut)|is.na(region_key)
  inconsistent <- !invalid & substr(cut,1,2)!=region_key
  duplicated_id <- !is.na(id)&(duplicated(id)|duplicated(id,fromLast=TRUE))
  diag <- list(input_rows=nrow(d),invalid_rows=sum(invalid),region_conflicts=sum(inconsistent),
    duplicate_id_rows=sum(duplicated_id),encoding=attr(d,"source_encoding"),
    territorial_reference_checked=FALSE,automatic_recoding=FALSE,
    original_strict_approved=FALSE)
  if(any(invalid)||any(inconsistent)||any(duplicated_id))
    return(.gov_result(NULL,"ALERT_SOURCE_QUALITY",diag))
  out <- data.frame(establecimiento_id=as.character(id),codigo_comuna=cut,
                    codigo_region=region_key,stringsAsFactors=FALSE)
  .gov_result(out,"OK_STRUCTURAL_ONLY",diag)
}

.gov_fetch_plan <- function(source_id,params) {
  if(source_id=="cl_datosgob") {
    p <- .gov_params(params,list(query="gastos",limit=1L))
    p$query <- .gov_string(p$query,"^[A-Za-z0-9 _-]{1,80}$","catalogue query")
    p$limit <- .gov_int(p$limit,1,20,"limit")
  } else if(source_id=="int_worldbank") {
    p <- .gov_params(params,list(country="ESP",years=2022:2023))
    p$country <- .gov_string(p$country,"^[A-Z]{3}$","country")
    p$years <- .gov_years(p$years)
  } else if(source_id=="int_eurostat") {
    p <- .gov_params(params,list(geo="ES",years=2022:2023))
    p$geo <- .gov_string(p$geo,"^[A-Z]{2}$","geo")
    p$years <- .gov_years(p$years,3L)
  } else if(source_id=="int_oecd") {
    p <- .gov_params(params,list(country="DEU",years=2019:2020))
    p$country <- .gov_string(p$country,"^[A-Z]{3}$","country")
    p$years <- .gov_years(p$years,3L)
  } else if(source_id %in% c("cl_mdsf_bidat","cl_minsal_deis")) {
    p <- .gov_params(params,list())
  } else stop("Adapter not implemented.",call.=FALSE)
  p
}

.gov_execute_plan <- function(source_id,p,get) {
  if(source_id=="cl_datosgob") {
    url <- .gov_qs("https://datos.gob.cl/api/3/action/package_search",
                  list(q=p$query,rows=p$limit))
    return(.gov_catalogue_parse(get(url,2*1024^2)$raw,p$limit))
  }
  if(source_id=="int_worldbank") {
    url <- .gov_qs(paste0("https://api.worldbank.org/v2/country/",p$country,
                         "/indicator/SP.POP.TOTL"),
                   list(date=paste(range(p$years),collapse=":"),format="json",per_page=100))
    return(.gov_worldbank_parse(get(url,2*1024^2)$raw,p$country,p$years))
  }
  if(source_id=="int_eurostat") {
    parts <- lapply(p$years,function(year) {
      url <- .gov_qs("https://ec.europa.eu/eurostat/api/dissemination/statistics/1.0/data/gov_10a_main",
        list(lang="en",freq="A",unit="PC_GDP",sector="S13",na_item="TE",geo=p$geo,time=year))
      .gov_eurostat_parse(get(url,2*1024^2)$raw,p$geo,year)$data
    })
    d <- do.call(rbind,parts);rownames(d)<-NULL
    return(.gov_result(d,if(all(is.na(d$value))) "ALERT_NO_NUMERIC_OBSERVATIONS" else "OK_STRUCTURAL_ONLY",
      list(rows=nrow(d),missing_values=sum(is.na(d$value)))))
  }
  if(source_id=="int_oecd") {
    url <- .gov_qs(paste0("https://sdmx.oecd.org/public/rest/data/OECD.SDD.NAD,DSD_NAAG@DF_NAAG,/A.",
      p$country,".LES1M_FD4.."),list(startPeriod=min(p$years),endPeriod=max(p$years),
          dimensionAtObservation="AllDimensions",format="csvfile"))
    return(.gov_oecd_parse(get(url,5*1024^2,"*/*")$raw,p$country,p$years))
  }
  if(source_id=="cl_mdsf_bidat") {
    host <- unname(.gov_adapter_hosts[source_id]);pid <- "f5800a02-72a6-4a3f-9424-c923fcd76cd0"
    rid <- "a41a54af-5d37-4019-aa6c-5fb628ae122f"
    fallback <- paste0("https://",host,"/dataset/",pid,"/resource/",rid,"/download/ind_89_90_202609.csv")
    r <- .gov_ckan_resource(get,host,pid,rid,"cc-by-es",fallback)
    v <- .gov_rsh_parse(get(r$url,45*1024^2,"text/csv, application/octet-stream")$raw)
    v$diagnostics$resource_id <- rid;v$diagnostics$resource_last_modified<-r$resource_last_modified
    v$diagnostics$download_url_matches_metadata<-r$download_url_matches_metadata
    v$license_declaration <- r$license_id;return(v)
  }
  if(source_id=="cl_minsal_deis") {
    host <- "datos.gob.cl";pid <- "3bf4cf7c-f638-4735-9a01-f65faae4beca"
    rid <- "2c44d782-3365-44e3-aefb-2c8b8363a1bc"
    r <- .gov_ckan_resource(get,host,pid,rid,"cc-zero")
    v <- .gov_deis_parse(get(r$url,20*1024^2,"text/csv, application/octet-stream")$raw)
    v$diagnostics$resource_id<-rid;v$diagnostics$resource_last_modified<-r$resource_last_modified
    v$diagnostics$download_url_matches_metadata<-r$download_url_matches_metadata
    v$license_declaration<-r$license_id;return(v)
  }
  .gov_fail("ADAPTER_NOT_IMPLEMENTED")
}

gov_fetch <- function(source_id, params=list(), accept_terms=FALSE, timeout=60L) {
  source_id <- .gov_source_id(source_id)
  s <- gov_source(source_id)
  if(!isTRUE(accept_terms)) stop("Review resource terms and use accept_terms = TRUE to request data.",call.=FALSE)
  if(!source_id %in% names(.gov_adapter_hosts)||!isTRUE(s$network_enabled)||
     !identical(s$license_review,"DOCUMENTED"))
    stop("This source is not enabled for network access.",call.=FALSE)
  timeout <- .gov_int(timeout,5,120,"timeout")
  p <- .gov_fetch_plan(source_id,params)
  logs <- .gov_log_empty()
  host <- unname(.gov_adapter_hosts[source_id])
  record <- function(x) logs <<- rbind(logs,x)
  get <- function(url,max_bytes,accept="application/json") {
    .gov_transport(url,host,timeout,max_bytes,accept,record)
  }
  result <- tryCatch(.gov_execute_plan(source_id,p,get),
    gov_fetch_error=function(e) .gov_result(NULL,"FAILED",list(error_code=conditionMessage(e))),
    error=function(e) .gov_result(NULL,"FAILED",list(error_code="ADAPTER_PARSE_ERROR")))
  # Never claim a legal certification or a full source quality assessment.
  ans <- structure(list(source_id=source_id,status=result$status,data=result$data,
    diagnostics=result$diagnostics,requests=logs,
    provenance=list(organization=s$organization,terms_url=s$terms_url,
      license_summary=s$license_summary,resource_license_id=result$license_declaration,
      checked_at_utc=.gov_timestamp(),attribution_required=TRUE,
      legal_certification=FALSE,scope="BOUNDED_REQUEST_ONLY")),
    class="gov_download")
  ans
}
