.gov_required <- function(x, fields, label) {
  if(!is.data.frame(x)||anyDuplicated(names(x))||!all(fields%in%names(x))||!nrow(x))
    stop(paste("Invalid",label,"schema."),call.=FALSE)
}
.gov_counts <- function(x, name, positive=FALSE, allow_missing=FALSE) {
  lower<-if(positive) 1 else 0
  if(is.numeric(x)&&!is.complex(x)&&!is.object(x)) {
    y<-as.numeric(x)
    y[!is.na(y)&(!is.finite(y)|y<lower|y>2^53-1|y!=floor(y))]<-NA_real_
  } else y<-.gov_integer_text(x,lower)
  missing<-is.na(x)
  if(any(is.na(y)&!(missing&allow_missing)))
    stop(paste("Invalid count:",name),call.=FALSE)
  y
}
.gov_safe_date <- function(x) {
  if(!is.character(x)||length(x)!=1L||is.na(x)||!grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$",x))
    stop("Snapshot date must be YYYY-MM-DD.",call.=FALSE)
  p<-tryCatch(as.Date(x,format="%Y-%m-%d"),error=function(e) NA)
  if(is.na(p)||format(p,"%Y-%m-%d")!=x) stop("Invalid snapshot date.",call.=FALSE)
  x
}

gov_integrate_chile <- function(rsh, deis, reference, reference_id,
                                rsh_period, deis_snapshot) {
  ref<-.gov_reference(reference,reference_id);r<-ref$data
  p<-gov_harmonize_period(rsh_period,"month")
  if(length(p)!=1L||is.na(p)) stop("Specify exactly one RSH month.",call.=FALSE)
  snap<-.gov_safe_date(deis_snapshot)
  .gov_required(rsh,c("period","codigo_comuna","total_rsh"),"RSH")
  .gov_required(deis,c("codigo_comuna","n_unidades_deis"),"DEIS aggregate")
  a<-data.frame(codigo_comuna=gov_normalize_cut(rsh$codigo_comuna),total_rsh=.gov_counts(rsh$total_rsh,"total_rsh"),
                stringsAsFactors=FALSE)
  period<-gov_harmonize_period(rsh$period,"month")
  if(anyNA(period)||!all(period==p)) stop("RSH month mismatch.",call.=FALSE)
  b<-data.frame(codigo_comuna=gov_normalize_cut(deis$codigo_comuna),
    n_unidades_deis=.gov_counts(deis$n_unidades_deis,"n_unidades_deis",positive=TRUE),stringsAsFactors=FALSE)
  if(!gov_validate(a,"codigo_comuna")$ok||!gov_validate(b,"codigo_comuna")$ok||
     !all(a$codigo_comuna%in%r$codigo_comuna)||!all(b$codigo_comuna%in%r$codigo_comuna))
    stop("Duplicate, invalid or out-of-reference communal keys.",call.=FALSE)
  a$in_rsh<-TRUE;b$in_deis<-TRUE
  left<-gov_join(r[,c("codigo_comuna","comuna","codigo_region",intersect("en_bcn",names(r))),drop=FALSE],
                a,"codigo_comuna","left")
  joined<-gov_join(left$data,b,"codigo_comuna","left")
  d<-joined$data
  d$in_rsh[is.na(d$in_rsh)]<-FALSE;d$in_deis[is.na(d$in_deis)]<-FALSE
  d$rsh_period<-p;d$deis_snapshot<-snap
  matched<-d$in_rsh&d$in_deis
  audit<-list(reference_id=reference_id,reference_rows=nrow(r),rsh_rows=nrow(a),
    deis_rows=nrow(b),matched_communes=sum(matched),coverage_reference=sum(matched)/nrow(r),
    unmatched_rsh=sum(d$in_rsh&!d$in_deis),unmatched_deis=sum(d$in_deis&!d$in_rsh),
    both_absent=sum(!d$in_rsh&!d$in_deis),rsh_period=p,deis_snapshot=snap,
    establishment_count=sum(b$n_unidades_deis),missing_values_preserved=TRUE,
    coverage_national_certified=FALSE,snapshot_dates_not_harmonized=TRUE)
  if("en_bcn"%in%names(d)) {
    audit$bcn_reference_rows<-sum(d$en_bcn)
    audit$coverage_bcn_reference<-if(any(d$en_bcn)) sum(matched&d$en_bcn)/sum(d$en_bcn) else NA_real_
  }
  structure(list(data=d,audit=audit),class="gov_integration")
}

gov_integrate_international <- function(worldbank, eurostat, mapping) {
  .gov_required(worldbank,c("country_iso3","year","indicator","value","unit"),"World Bank")
  .gov_required(eurostat,c("geo","year","freq","unit","sector","na_item","value","flag"),"Eurostat")
  .gov_required(mapping,c("geo","country_iso3"),"country mapping")
  map<-mapping[,c("geo","country_iso3"),drop=FALSE]
  if(anyNA(map)||!all(grepl("^[A-Z]{2}$",map$geo))||
    !all(grepl("^[A-Z]{3}$",map$country_iso3))||anyDuplicated(map$geo)||anyDuplicated(map$country_iso3))
    stop("Mapping must be explicit, complete and one-to-one.",call.=FALSE)
  if(!isTRUE(all(worldbank$indicator=="SP.POP.TOTL")&&all(worldbank$unit=="persons")&&
     all(eurostat$freq=="A")&&all(eurostat$unit=="PC_GDP")&&
     all(eurostat$sector=="S13")&&all(eurostat$na_item=="TE")))
    stop("Incompatible indicator or unit.",call.=FALSE)
  a<-data.frame(country_iso3=as.character(worldbank$country_iso3),
    year=gov_harmonize_period(worldbank$year,"year"),
    population_wb=.gov_counts(worldbank$value,"population",positive=TRUE,allow_missing=TRUE),stringsAsFactors=FALSE)
  idx<-match(eurostat$geo,map$geo)
  if(anyNA(idx)) stop("Unmapped Eurostat geographic code.",call.=FALSE)
  v<-if(is.numeric(eurostat$value)&&!is.complex(eurostat$value)&&!is.object(eurostat$value))
    as.numeric(eurostat$value) else .gov_numeric_text(eurostat$value)
  if(any(!is.na(v)&!is.finite(v))) stop("Invalid expenditure percentage.",call.=FALSE)
  if(any(v<0,na.rm=TRUE)) stop("Negative expenditure percentage.",call.=FALSE)
  b<-data.frame(country_iso3=as.character(map$country_iso3[idx]),year=gov_harmonize_period(eurostat$year,"year"),
    expenditure_pct_gdp=v,eurostat_flag=as.character(eurostat$flag),stringsAsFactors=FALSE)
  if(!all(a$country_iso3%in%map$country_iso3)) stop("World Bank code not in explicit mapping.",call.=FALSE)
  a$in_worldbank<-TRUE;b$in_eurostat<-TRUE
  j<-gov_join(a,b,c("country_iso3","year"),"full")
  j$data$in_worldbank[is.na(j$data$in_worldbank)]<-FALSE
  j$data$in_eurostat[is.na(j$data$in_eurostat)]<-FALSE
  j$audit$worldbank_unit<-"persons";j$audit$eurostat_unit<-"percent of GDP"
  j$audit$semantic_equivalence_inferred<-FALSE
  j$audit$missing_values_preserved<-TRUE
  j
}
