# Territorial and temporal harmonization; no reference data are bundled.
.gov_reference <- function(reference, reference_id) {
  reference_id <- .gov_scalar_text(reference_id, "reference_id")
  required <- c("codigo_comuna","comuna","codigo_region")
  if(!is.data.frame(reference)||!all(required%in%names(reference))||!nrow(reference)||
     anyDuplicated(names(reference))) stop("Invalid territorial reference schema.",call.=FALSE)
  r <- reference
  r$codigo_comuna <- gov_normalize_cut(r$codigo_comuna)
  region <- .gov_integer_text(r$codigo_region,1,16)
  r$codigo_region <- ifelse(is.na(region),NA_character_,sprintf("%02d",region))
  r$comuna <- as.character(r$comuna)
  names_key <- .gov_name_key(r$comuna)
  if(anyNA(r$codigo_comuna)||anyDuplicated(r$codigo_comuna)||anyNA(r$codigo_region)||
     anyNA(names_key)||any(!nzchar(names_key))||
     !all(substr(r$codigo_comuna,1,2)==r$codigo_region))
    stop("Reference keys, regions or names are invalid.",call.=FALSE)
  if("en_bcn"%in%names(r)&&(!is.logical(r$en_bcn)||anyNA(r$en_bcn)))
    stop("en_bcn must be a complete logical flag when supplied.",call.=FALSE)
  list(data=r,name_key=names_key,reference_id=reference_id)
}
.gov_name_key <- function(x) {
  y <- suppressWarnings(iconv(enc2utf8(as.character(x)),from="UTF-8",to="ASCII//TRANSLIT",sub=NA))
  y <- trimws(tolower(gsub("[[:space:][:punct:]]+"," ",y)))
  y[!is.na(y)&!nzchar(y)]<-NA_character_
  y
}

gov_harmonize_period <- function(x, frequency=c("year","month")) {
  frequency<-match.arg(frequency)
  if(!(is.character(x)||is.numeric(x))||is.object(x)||is.complex(x))
    stop("x must be a character or numeric vector.",call.=FALSE)
  z<-trimws(as.character(x));out<-rep(NA_character_,length(z))
  if(frequency=="year") {
    ok<-!is.na(z)&grepl("^[0-9]{4}$",z)
    yr<-suppressWarnings(as.integer(z))
    ok<-ok&!is.na(yr)&yr>=1000L&yr<=9999L
    out[ok]<-z[ok]
  } else {
    compact<-!is.na(z)&grepl("^[0-9]{6}$",z)
    z[compact]<-paste0(substr(z[compact],1,4),"-",substr(z[compact],5,6))
    ok<-!is.na(z)&grepl("^[0-9]{4}-[0-9]{2}$",z)
    yr<-suppressWarnings(as.integer(substr(z,1,4)))
    month<-suppressWarnings(as.integer(substr(z,6,7)))
    ok<-ok&!is.na(yr)&yr>=1000L&!is.na(month)&month%in%1:12
    out[ok]<-z[ok]
  }
  out
}

gov_harmonize_cut <- function(data, reference, reference_id,
                              code="codigo_comuna", name="comuna", region="codigo_region",
                              mode=c("strict","homologate","exploratory")) {
  mode<-match.arg(mode)
  invisible(lapply(list(code,name,region),.gov_scalar_text,name="column"))
  cols<-c(code,name,region)
  if(!is.character(cols)||length(cols)!=3L||anyNA(cols)||any(!nzchar(cols))||
     anyDuplicated(cols)||!is.data.frame(data)||!all(cols%in%names(data))||anyDuplicated(names(data)))
    stop("Data must contain distinct code, name and region columns.",call.=FALSE)
  ref<-.gov_reference(reference,reference_id);r<-ref$data
  raw_code<-as.character(data[[code]])
  raw_name<-as.character(data[[name]])
  raw_region<-as.character(data[[region]])
  initial<-gov_normalize_cut(raw_code)
  region_n<-.gov_integer_text(raw_region,1,16)
  rg<-ifelse(is.na(region_n),NA_character_,sprintf("%02d",region_n))
  nm<-.gov_name_key(raw_name)
  final<-rep(NA_character_,nrow(data))
  status<-rep("UNRESOLVED",nrow(data))
  candidates<-integer(nrow(data))
  for(i in seq_len(nrow(data))) {
    if(is.na(rg[i])) {status[i]<-"REGION_MISSING_OR_INVALID";next}
    if(!is.na(initial[i])) {
      k<-match(initial[i],r$codigo_comuna)
      if(is.na(k)) status[i]<-"CODE_NOT_IN_REFERENCE" else if(r$codigo_region[k]!=rg[i]) status[i]<-"REGION_CONFLICT_NO_REPAIR" else {final[i]<-initial[i];status[i]<-"VALID_ORIGINAL"}
      next
    }
    # Never replace syntactically valid but unknown/conflicting codes.
    if(mode!="homologate") {status[i]<-"INVALID_CODE_NO_REPAIR";next}
    if(is.na(nm[i])) {status[i]<-"NAME_MISSING_OR_INVALID";next}
    k<-which(ref$name_key==nm[i]&r$codigo_region==rg[i])
    candidates[i]<-length(k)
    if(length(k)==1L) {
      final[i]<-r$codigo_comuna[k];status[i]<-"CORRECTED_EXACT_NAME_REGION"
    } else status[i]<-if(length(k)>1L) "AMBIGUOUS_NAME_REGION" else "NO_EXACT_NAME_REGION"
  }
  rows<-data.frame(row=seq_len(nrow(data)),code_original=raw_code,name_original=raw_name,
     region_original=raw_region,cut_normalized=initial,cut_resolved=final,
     status=status,reference_candidates=candidates,accepted=!is.na(final),
     stringsAsFactors=FALSE)
  original_ok<-status=="VALID_ORIGINAL"
  corrected<-status=="CORRECTED_EXACT_NAME_REGION"
  audit<-list(mode=mode,reference_id=ref$reference_id,reference_rows=nrow(r),
    input_rows=nrow(data),original_valid=sum(original_ok),corrected_rows=sum(corrected),
    unresolved_rows=sum(is.na(final)),original_strict_approved=nrow(data)>0L&&all(original_ok),
    complete_within_reference=nrow(data)>0L&&all(!is.na(final)),
    exact_name_region_only=TRUE,reference_authority_certified=FALSE)
  structure(list(data=data,row_audit=rows,audit=audit),class="gov_harmonization")
}

gov_harmonize_deis <- function(data, reference, reference_id,
                               mode=c("strict","homologate","exploratory")) {
  mode<-match.arg(mode)
  fields<-c("EstablecimientoCodigo","ComunaCodigo","ComunaGlosa","RegionCodigo")
  if(!is.data.frame(data)||!all(fields%in%names(data))||!nrow(data))
    stop("DEIS requires the four original institutional and territorial fields.",call.=FALSE)
  h<-gov_harmonize_cut(data[,fields,drop=FALSE],reference,reference_id,
                       code="ComunaCodigo",name="ComunaGlosa",region="RegionCodigo",mode=mode)
  ids<-.gov_integer_text(data$EstablecimientoCodigo,1,999999)
  dup<-!is.na(ids)&(duplicated(ids)|duplicated(ids,fromLast=TRUE))
  id_ok<-!is.na(ids)&!dup
  h$row_audit$establishment_id<-as.character(ids)
  # An uncertain institutional identifier is never recoded or counted.
  h$row_audit$status[!id_ok]<-"INVALID_OR_DUPLICATE_ESTABLISHMENT_ID"
  h$row_audit$cut_resolved[!id_ok]<-NA_character_
  h$row_audit$accepted[!id_ok]<-FALSE
  good<-h$row_audit$accepted
  original<-h$row_audit$status=="VALID_ORIGINAL"
  corrected<-h$row_audit$status=="CORRECTED_EXACT_NAME_REGION"
  complete<-all(good)
  can_return<-if(mode=="exploratory") any(good) else complete
  out<-NULL
  if(can_return) {
    count<-table(h$row_audit$cut_resolved[good])
    out<-data.frame(codigo_comuna=names(count),n_unidades_deis=as.integer(count),stringsAsFactors=FALSE)
    stopifnot(sum(out$n_unidades_deis)==sum(good),!anyDuplicated(out$codigo_comuna))
  }
  a<-list(mode=mode,reference_id=reference_id,input_rows=nrow(data),original_valid=sum(original),
     corrected_rows=sum(corrected),unresolved_rows=sum(!good),duplicate_id_rows=sum(dup),
     invalid_id_rows=sum(is.na(ids)),original_strict_approved=all(original),
     derived_complete=complete,output_rows=if(is.null(out)) 0L else nrow(out),
     establishments_counted=if(is.null(out)) 0L else sum(out$n_unidades_deis),
     original_preserved=TRUE,reference_authority_certified=FALSE)
  status<-if(!can_return) "ALERT_SOURCE_QUALITY" else if(all(original)) "ORIGINAL_VALID_WITHIN_REFERENCE" else if(mode=="homologate"&&complete) "DERIVED_COMPLETE_WITHIN_REFERENCE" else "EXPLORATORY_SUBSET"
  structure(list(data=out,row_audit=h$row_audit,audit=a,status=status),class="gov_harmonization")
}

# Optional explicit new retrieval. The original Stage04 gov_fetch behaviour is unchanged.
gov_fetch_deis <- function(reference, reference_id, expected_md5,
                     mode=c("strict","homologate","exploratory"),accept_terms=FALSE,timeout=90L) {
  mode<-match.arg(mode)
  ref<-.gov_reference(reference,reference_id)
  expected_md5<-.gov_string(expected_md5,"^[a-f0-9]{32}$","expected_md5")
  if(!isTRUE(accept_terms)) stop("Explicit review and acceptance of source terms required.",call.=FALSE)
  src<-gov_source("cl_minsal_deis")
  if(!isTRUE(src$network_enabled)||src$license_review!="DOCUMENTED")
    stop("DEIS is not enabled for network access.",call.=FALSE)
  timeout<-.gov_int(timeout,5,120,"timeout")
  log<-.gov_log_empty()
  record<-function(x) log<<-rbind(log,x)
  get<-function(url,max_bytes,accept="application/json")
    .gov_transport(url,"datos.gob.cl",timeout,max_bytes,accept,record)
  result<-tryCatch({
    meta<-.gov_ckan_resource(get,"datos.gob.cl","3bf4cf7c-f638-4735-9a01-f65faae4beca",
       "2c44d782-3365-44e3-aefb-2c8b8363a1bc","cc-zero")
    got<-get(meta$url,20*1024^2,"text/csv, application/octet-stream")
    .gov_assert(identical(got$md5,expected_md5),"SNAPSHOT_CHANGED_NO_HARMONIZATION")
    d<-.gov_csv_project(got$raw,c("EstablecimientoCodigo","ComunaCodigo","ComunaGlosa","RegionCodigo"),TRUE)
    h<-gov_harmonize_deis(d,ref$data,reference_id,mode)
    list(data=h$data,status=h$status,diagnostics=c(h$audit,list(snapshot_md5=got$md5)),
         row_audit=h$row_audit,licence=meta$license_id)
  },gov_fetch_error=function(e) list(data=NULL,status="FAILED",diagnostics=list(error_code=conditionMessage(e)),
        row_audit=NULL,licence=NA_character_),
     error=function(e) list(data=NULL,status="FAILED",diagnostics=list(error_code="ADAPTER_PARSE_ERROR"),
        row_audit=NULL,licence=NA_character_))
  structure(list(source_id="cl_minsal_deis",status=result$status,data=result$data,
    diagnostics=result$diagnostics,row_audit=result$row_audit,requests=log,
    provenance=list(organization=src$organization,terms_url=src$terms_url,
    license_summary=src$license_summary,resource_license_id=result$licence,
    checked_at_utc=.gov_timestamp(),legal_certification=FALSE,scope="PINNED_SNAPSHOT_REFERENCE_SCOPED")),
    class="gov_download")
}
