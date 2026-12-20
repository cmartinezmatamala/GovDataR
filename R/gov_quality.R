# Rule-based, explicitly scoped quality assessment. Never evaluates arbitrary code.
.gov_quality_types <- c("required","complete","unique_key","type","range","allowed",
                        "reference_key","reference_coverage","presence_flag","equal_columns")
.gov_quality_coltypes <- c("character","numeric","integer","logical","Date","POSIXct")
.gov_quality_scalar_logical <- function(x) is.logical(x)&&length(x)==1L&&!is.na(x)
.gov_quality_numeric <- function(x) is.numeric(x)&&!is.complex(x)&&!is.object(x)
.gov_quality_vector <- function(x) is.atomic(x)&&is.null(dim(x))
.gov_quality_missing <- function(x) {
  if(!.gov_quality_vector(x)) stop("Unsupported column representation.",call.=FALSE)
  miss<-is.na(x)
  if(is.character(x)||is.factor(x)) miss<-miss|!nzchar(trimws(as.character(x)))
  if(.gov_quality_numeric(x)||inherits(x,c("Date","POSIXct")))
    miss<-miss|!is.finite(as.numeric(x))
  miss
}
.gov_quality_true_na <- function(x) {
  z<-is.na(x)
  if(is.numeric(x)&&!is.complex(x)) z<-z&!is.nan(as.numeric(x))
  z
}
.gov_quality_rule_md5 <- function(r) {
  p<-tempfile("gov_rule_")
  on.exit(unlink(p),add=TRUE)
  writeBin(serialize(unclass(r),NULL,version=2),p)
  unname(as.character(tools::md5sum(p)))
}
.gov_quality_type <- function(x,expected) {
  switch(expected,character=is.character(x)&&is.null(dim(x)),
    numeric=.gov_quality_numeric(x)&&is.null(dim(x)),
    integer=is.integer(x)&&!is.object(x)&&is.null(dim(x)),
    logical=is.logical(x)&&!is.object(x)&&is.null(dim(x)),
    Date=inherits(x,"Date")&&is.null(dim(x)),
    POSIXct=inherits(x,"POSIXct")&&is.null(dim(x)),FALSE)
}

gov_quality_rule <- function(id,type,columns,threshold=1,severity=c("error","warning"),
                             expected_type=NULL,lower=NULL,upper=NULL,allowed=NULL,
                             reference=NULL,reference_id=NULL,allow_missing=FALSE) {
  id<-.gov_string(id,"^[A-Za-z][A-Za-z0-9_.-]{0,79}$","rule id")
  type<-match.arg(type,.gov_quality_types);severity<-match.arg(severity)
  columns<-.gov_columns(columns,"columns")
  if(!is.numeric(threshold)||length(threshold)!=1L||!is.finite(threshold)||threshold<0||threshold>1)
    stop("threshold must be a finite proportion in [0, 1].",call.=FALSE)
  if(!.gov_quality_scalar_logical(allow_missing)) stop("allow_missing must be logical.",call.=FALSE)
  single<-type%in%c("type","range","allowed")
  pair<-type%in%c("presence_flag","equal_columns")
  if((single&&length(columns)!=1L)||(pair&&length(columns)!=2L))
    stop("Incorrect number of columns for rule type.",call.=FALSE)
  if(type=="type") {
    if(!is.character(expected_type)||length(expected_type)!=1L||is.na(expected_type)||
       !expected_type%in%.gov_quality_coltypes) stop("Unsupported expected_type.",call.=FALSE)
  } else if(!is.null(expected_type)) stop("expected_type applies only to type rules.",call.=FALSE)
  if(type=="range"){
    bound<-function(x) is.numeric(x)&&length(x)==1L&&!is.na(x)&&is.finite(x)
    if((is.null(lower)&&is.null(upper))||(!is.null(lower)&&!bound(lower))||
       (!is.null(upper)&&!bound(upper))||(!is.null(lower)&&!is.null(upper)&&lower>upper))
      stop("Range requires finite ordered bounds; one-sided bounds are permitted.",call.=FALSE)
  } else if(!is.null(lower)||!is.null(upper)) stop("Bounds apply only to range rules.",call.=FALSE)
  if(type=="allowed"){
    if(!.gov_quality_vector(allowed)||!length(allowed)||anyNA(allowed)||anyDuplicated(allowed)||
       !.gov_key_kind(allowed)%in%c("character","numeric","logical","Date","POSIXct")||
       any(.gov_quality_missing(allowed)))stop("allowed must contain unique nonmissing comparable values.",call.=FALSE)
  } else if(!is.null(allowed))stop("allowed applies only to allowed rules.",call.=FALSE)
  if(type%in%c("reference_key","reference_coverage")){
    reference_id<-.gov_scalar_text(reference_id,"reference_id")
    if(!is.data.frame(reference)||!nrow(reference)||!all(columns%in%names(reference))||
       !gov_validate(reference,columns)$ok)stop("Reference requires unique complete compatible keys.",call.=FALSE)
    reference<-reference[,columns,drop=FALSE]
    if(anyDuplicated(.gov_join_tokens(reference,columns)))stop("Reference encoded keys are not unique.",call.=FALSE)
  } else if(!is.null(reference)||!is.null(reference_id))stop("Reference applies only to reference rules.",call.=FALSE)
  if(allow_missing&&!type%in%c("range","allowed","equal_columns"))
    stop("allow_missing is supported for range, allowed and equal_columns only.",call.=FALSE)
  structure(list(id=id,type=type,columns=columns,threshold=as.numeric(threshold),severity=severity,
    expected_type=expected_type,lower=lower,upper=upper,allowed=allowed,reference=reference,
    reference_id=reference_id,allow_missing=allow_missing),class="gov_quality_rule")
}

.gov_quality_keys <- function(d,cols){
  if(!all(vapply(d[,cols,drop=FALSE],function(x).gov_key_kind(x)!="unsupported",logical(1))))
    stop("Incompatible key column type.",call.=FALSE)
  bad<-rep(FALSE,nrow(d))
  for(n in cols)bad<-bad|.gov_quality_missing(d[[n]])
  token<-rep(NA_character_,nrow(d))
  if(any(!bad))token[!bad]<-.gov_join_tokens(d[!bad,cols,drop=FALSE],cols)
  list(token=token,missing=bad)
}
.gov_quality_eval <- function(d,r){
  n<-nrow(d);cols<-r$columns
  missing_cols<-setdiff(cols,names(d))
  if(r$type=="required")
    return(list(passed=length(cols)-length(missing_cols),denominator=length(cols),
      evaluated=length(cols),missing=length(missing_cols),indices=integer(),
      unit="columns",detail=if(length(missing_cols)) "REQUIRED_COLUMNS_ABSENT" else "REQUIRED_COLUMNS_PRESENT"))
  if(length(missing_cols)) return(list(passed=0L,denominator=0L,evaluated=0L,missing=NA_integer_,
    indices=integer(),unit="rows",detail="REQUIRED_COLUMNS_ABSENT"))
  if(r$type=="type")return(list(passed=as.integer(.gov_quality_type(d[[cols]],r$expected_type)),
    denominator=1L,evaluated=1L,missing=0L,indices=integer(),unit="columns",detail="STORAGE_TYPE"))
  if(r$type%in%c("unique_key","reference_key","reference_coverage")){
    x<-.gov_quality_keys(d,cols)
    if(r$type=="unique_key"){
      dup<-!x$missing&(duplicated(x$token)|duplicated(x$token,fromLast=TRUE))
      pass<-!x$missing&!dup
      return(list(passed=sum(pass),denominator=n,evaluated=n,missing=sum(x$missing),
        indices=which(!pass),unit="rows",detail="DUPLICATE_GROUP_ROWS_AND_MISSING_KEYS_FAIL"))
    }
    kt<-vapply(d[,cols,drop=FALSE],.gov_key_kind,character(1))
    kr<-vapply(r$reference[,cols,drop=FALSE],.gov_key_kind,character(1))
    if(!identical(unname(kt),unname(kr)))stop("Data and reference key types differ.",call.=FALSE)
    rt<-.gov_join_tokens(r$reference,cols)
    if(r$type=="reference_coverage"){
      # Reference is the denominator; duplicate input keys cannot inflate coverage.
      covered<-rt%in%x$token[!x$missing]
      return(list(passed=sum(covered),denominator=length(rt),evaluated=length(rt),
        missing=sum(x$missing),indices=which(!covered),unit="reference_keys",
        detail="OBSERVED_DISTINCT_KEYS_OVER_CALLER_REFERENCE"))
    }
    pass<-!x$missing&x$token%in%rt
    return(list(passed=sum(pass),denominator=n,evaluated=n,missing=sum(x$missing),
      indices=which(!pass),unit="rows",detail="REFERENCE_MEMBERSHIP"))
  }
  x<-d[[cols[1]]];bad<-.gov_quality_missing(x)
  if(r$type=="complete"){
    for(nm in cols[-1])bad<-bad|.gov_quality_missing(d[[nm]])
    pass<-!bad;use<-rep(TRUE,n)
  } else if(r$type=="range"){
    if(!.gov_quality_numeric(x))stop("Range requires numeric storage.",call.=FALSE)
    pass<-!bad
    if(!is.null(r$lower))pass<-pass&!bad&x>=r$lower
    if(!is.null(r$upper))pass<-pass&!bad&x<=r$upper
    # Nonfinite values are invalid even when true NA values are explicitly allowed.
    optional<-is.na(x)&!is.nan(x)
    use<-if(r$allow_missing)!optional else rep(TRUE,n)
  } else if(r$type=="allowed"){
    if(!identical(.gov_key_kind(x),.gov_key_kind(r$allowed)))stop("Allowed values use incompatible key type.",call.=FALSE)
    pass<-!bad&x%in%r$allowed
    use<-if(r$allow_missing)!.gov_quality_true_na(x) else rep(TRUE,n)
  } else if(r$type=="presence_flag"){
    flag<-d[[cols[2]]]
    if(!is.logical(flag)||!is.null(dim(flag)))stop("Presence flag must be logical.",call.=FALSE)
    pass<-!is.na(flag)&(flag==(!bad))
    use<-rep(TRUE,n)
  } else if(r$type=="equal_columns"){
    y<-d[[cols[2]]]
    if(.gov_key_kind(x)=="unsupported"||!identical(.gov_key_kind(x),.gov_key_kind(y)))
      stop("Equality requires comparable column types.",call.=FALSE)
    missing_y<-.gov_quality_missing(y);bad<-bad|missing_y
    pass<-!bad&x==y
    use<-if(r$allow_missing)!(.gov_quality_true_na(x)|.gov_quality_true_na(y)) else rep(TRUE,n)
  } else stop("Unknown rule type.",call.=FALSE)
  pass[is.na(pass)]<-FALSE
  list(passed=sum(pass&use),denominator=sum(use),evaluated=sum(use),missing=sum(bad),
       indices=which(!pass&use),unit="rows",detail=if(r$allow_missing) "TRUE_NA_EXCLUDED_FROM_DENOMINATOR" else "ALL_ROWS_DENOMINATOR")
}

.gov_quality_input <- function(data){
  if(is.data.frame(data))return(list(data=data,kind="data.frame",source_status=NA_character_,original_strict=NA))
  if(inherits(data,c("gov_integration","gov_harmonization","gov_download"))){
    if(!is.data.frame(data$data))stop("Input object has no eligible tabular data.",call.=FALSE)
    st<-if(is.null(data$status))NA_character_ else .gov_scalar(data$status)
    original<-if(inherits(data,"gov_harmonization"))data$audit$original_strict_approved
      else if(inherits(data,"gov_download"))data$diagnostics$original_strict_approved else NULL
    if(!.gov_quality_scalar_logical(original))original<-NA
    return(list(data=data$data,kind=class(data)[1],source_status=st,original_strict=original))
  }
  stop("Input must be a data frame or an eligible GovDataR result.",call.=FALSE)
}

gov_quality_profile <- function(data){
  d<-.gov_quality_input(data)$data
  if(anyNA(names(d))||any(!nzchar(names(d)))||anyDuplicated(names(d)))stop("Invalid column names.",call.=FALSE)
  if(!ncol(d))return(data.frame(column=character(),storage=character(),rows=integer(),
     missing=integer(),observed=integer(),distinct_observed=integer(),completeness=double()))
  do.call(rbind,lapply(names(d),function(nm){
    x<-d[[nm]];miss<-tryCatch(.gov_quality_missing(x),error=function(e)NULL)
    data.frame(column=nm,storage=paste(class(x),collapse=";"),rows=nrow(d),
      missing=if(is.null(miss))NA_integer_ else sum(miss),
      observed=if(is.null(miss))NA_integer_ else sum(!miss),
      distinct_observed=if(is.null(miss))NA_integer_ else length(unique(x[!miss])),
      completeness=if(is.null(miss)||!nrow(d))NA_real_ else sum(!miss)/nrow(d),
      stringsAsFactors=FALSE)
  }))
}

gov_quality_audit <- function(data,rules,scope){
  scope<-.gov_scalar_text(scope,"scope")
  input<-.gov_quality_input(data);d<-input$data
  if(anyNA(names(d))||any(!nzchar(names(d)))||anyDuplicated(names(d)))stop("Invalid column names.",call.=FALSE)
  if(!is.list(rules)||!length(rules)||!all(vapply(rules,inherits,logical(1),"gov_quality_rule")))
    stop("Supply a nonempty list of gov_quality_rule objects.",call.=FALSE)
  # Reconstruct each rule using the public constructor to prevent mutated invalid rules.
  rules<-lapply(rules,function(r) do.call(gov_quality_rule,unclass(r)))
  ids<-vapply(rules,function(r)r$id,character(1))
  if(anyDuplicated(ids))stop("Rule identifiers must be unique.",call.=FALSE)
  indices<-vector("list",length(rules));names(indices)<-ids
  results<-lapply(seq_along(rules),function(i){
    r<-rules[[i]]
    z<-tryCatch(.gov_quality_eval(d,r),error=function(e)list(passed=0L,denominator=0L,
      evaluated=0L,missing=NA_integer_,indices=integer(),unit="unknown",detail="NOT_EVALUABLE_INCOMPATIBLE_DATA"))
    # Empty evaluable sets are never an automatic pass.
    rate<-if(z$denominator>0L)z$passed/z$denominator else NA_real_
    status<-if(is.na(rate))"NOT_EVALUATED" else if(rate>=r$threshold)"PASS" else "FAIL"
    indices[[i]]<<-z$indices
    data.frame(rule_id=r$id,rule_type=r$type,columns=paste(r$columns,collapse=";"),
      severity=r$severity,threshold=r$threshold,passed=z$passed,denominator=z$denominator,
      nonpassing=z$denominator-z$passed,missing_input=z$missing,rate=rate,status=status,
      unit=z$unit,reference_id=if(is.null(r$reference_id))"" else r$reference_id,
      expected_type=if(is.null(r$expected_type))"" else r$expected_type,
      lower=if(is.null(r$lower))NA_real_ else r$lower,upper=if(is.null(r$upper))NA_real_ else r$upper,
      allowed_count=if(is.null(r$allowed))NA_integer_ else length(r$allowed),
      allow_missing=r$allow_missing,definition_md5=.gov_quality_rule_md5(r),detail=z$detail,stringsAsFactors=FALSE)
  })
  checks<-do.call(rbind,results);blocking<-checks$severity=="error"
  pass<-any(blocking)&&all(checks$status[blocking]=="PASS")
  status<-if(!any(blocking))"NO_BLOCKING_RULES" else if(!pass)"NOT_APPROVED" else
    if(any(checks$status!="PASS"))"APPROVED_WITH_WARNINGS" else "APPROVED_IN_SCOPE"
  audit<-list(scope=scope,input_kind=input$kind,source_status=input$source_status,
    original_strict_approved=input$original_strict,input_rows=nrow(d),input_columns=ncol(d),
    rules=nrow(checks),blocking_rules=sum(blocking),passed_rules=sum(checks$status=="PASS"),
    failed_rules=sum(checks$status=="FAIL"),not_evaluated=sum(checks$status=="NOT_EVALUATED"),
    status=status,approved_in_scope=pass,source_certified=FALSE,
    timestamp_utc=.gov_timestamp(),package_version=as.character(utils::packageVersion("GovDataR")))
  structure(list(checks=checks,audit=audit,profile=gov_quality_profile(d),nonpassing_indices=indices),
            class="gov_quality_audit")
}

gov_quality_export <- function(audit,directory,prefix="gov_quality"){
  if(!inherits(audit,"gov_quality_audit"))stop("Expected a gov_quality_audit object.",call.=FALSE)
  directory<-.gov_scalar_text(directory,"directory")
  prefix<-.gov_string(prefix,"^[A-Za-z][A-Za-z0-9_-]{0,79}$","prefix")
  if(!dir.exists(directory))dir.create(directory,recursive=TRUE,showWarnings=FALSE)
  if(!dir.exists(directory))stop("Output directory unavailable.",call.=FALSE)
  directory<-normalizePath(directory,winslash="/",mustWork=TRUE)
  file_names<-paste0(prefix,c("_checks.csv","_profile.csv","_audit.json","_manifest.csv"))
  targets<-file.path(directory,file_names)
  if(any(file.exists(targets)))stop("Output collision; choose another prefix.",call.=FALSE)
  tmp<-tempfile("gov_quality_export_");dir.create(tmp)
  if(!dir.exists(tmp))stop("Cannot stage audit export.",call.=FALSE)
  on.exit(unlink(tmp,recursive=TRUE),add=TRUE)
  stage<-file.path(tmp,file_names)
  utils::write.csv(audit$checks,stage[1],row.names=FALSE,na="",fileEncoding="UTF-8")
  utils::write.csv(audit$profile,stage[2],row.names=FALSE,na="",fileEncoding="UTF-8")
  writeLines(gov_audit_json(audit),stage[3],useBytes=TRUE)
  hashes<-unname(as.character(tools::md5sum(stage[1:3])))
  utils::write.csv(data.frame(archivo=file_names[1:3],md5=hashes),stage[4],row.names=FALSE)
  created<-character()
  ok<-tryCatch({
    for(i in seq_along(targets)){
      if(file.exists(targets[i])||!file.copy(stage[i],targets[i],overwrite=FALSE))stop("Export collision or copy failure.")
      created<-c(created,targets[i])
    }
    if(!identical(unname(as.character(tools::md5sum(targets[1:3]))),hashes))stop("Export hash mismatch.")
    TRUE
  },error=function(e){unlink(created);stop(conditionMessage(e),call.=FALSE)})
  if(ok)invisible(data.frame(archivo=file_names,path=targets,md5=unname(as.character(tools::md5sum(targets)))))
}
