library(GovDataR)
I <- asNamespace("GovDataR")
err <- function(x) inherits(try(force(x),silent=TRUE),"try-error")
rawjson <- function(x) charToRaw(x)
stopifnot(nrow(gov_adapters())==18L,sum(gov_adapters()$implemented)==6L,
          all(gov_adapters(enabled_only=TRUE)$network_enabled),
          !any(gov_adapters()$network_enabled & !gov_adapters()$implemented),
          err(gov_fetch("int_worldbank")),err(gov_fetch("int_cepal",accept_terms=TRUE)),
          err(I$.gov_fetch_plan("int_worldbank",list(url="https://example.org"))),
          err(I$.gov_fetch_plan("int_worldbank",list(years=c(2022,2024)))),
          err(I$.gov_fetch_plan("cl_mdsf_bidat",list(resource="anything"))),
          err(I$.gov_fetch_plan("cl_datosgob",list(limit=21))),
          I$.gov_url_allowed("https://datos.gob.cl/api/3/action/package_search","datos.gob.cl"),
          !I$.gov_url_allowed("https://datos.gob.cl.evil.test/a","datos.gob.cl"),
          !I$.gov_url_allowed("https://datos.gob.cl@evil.test/a","datos.gob.cl"),
          !I$.gov_url_allowed("http://datos.gob.cl/a","datos.gob.cl"))
w <- rawjson('[{"page":1,"pages":1,"total":2},[{"countryiso3code":"AAA","indicator":{"id":"SP.POP.TOTL"},"date":"2023","value":11},{"countryiso3code":"AAA","indicator":{"id":"SP.POP.TOTL"},"date":"2022","value":null}]]')
a <- I$.gov_worldbank_parse(w,"AAA",2022:2023)
stopifnot(a$status=="OK_STRUCTURAL_ONLY",nrow(a$data)==2L,is.na(a$data$value[1]),
          a$data$value[2]==11,err(I$.gov_worldbank_parse(w,"BBB",2022:2023)),
          err(I$.gov_worldbank_parse(w,"AAA",2021:2023)))
eu <- rawjson('{"id":["freq","unit","sector","na_item","geo","time"],"size":[1,1,1,1,1,1],"dimension":{"freq":{"category":{"index":{"A":0}}},"unit":{"category":{"index":{"PC_GDP":0}}},"sector":{"category":{"index":{"S13":0}}},"na_item":{"category":{"index":{"TE":0}}},"geo":{"category":{"index":{"ZZ":0}}},"time":{"category":{"index":{"2022":0}}}},"value":{"0":10},"status":{"0":"p"}}')
e <- I$.gov_eurostat_parse(eu,"ZZ",2022L)
stopifnot(e$data$value==10,e$data$flag=="p",err(I$.gov_eurostat_parse(eu,"XX",2022L)))
eu_missing <- charToRaw(sub('"value":\\{"0":10\\}','"value":{}',rawToChar(eu)))
stopifnot(is.na(I$.gov_eurostat_parse(eu_missing,"ZZ",2022)$data$value))
o <- charToRaw("REF_AREA,TIME_PERIOD,OBS_VALUE,FREQ,UNIT_MEASURE\nAAA,2020,2,A,SYN\nAAA,2019,1,A,SYN\n")
oo <- I$.gov_oecd_parse(o,"AAA",2019:2020)
stopifnot(nrow(oo$data)==2L,oo$data$OBS_VALUE[1]==1,err(I$.gov_oecd_parse(o,"BBB",2019:2020)))
r <- charToRaw("periodo;comuna;total de personas - comuna;extra\n202609;1101;100;x\n202609;1101;100;y\n202609;1107;80;z\n")
rr <- I$.gov_rsh_parse(r)
stopifnot(rr$status=="OK_STRUCTURAL_ONLY",nrow(rr$data)==2L,rr$diagnostics$input_rows==3L,
          sum(rr$data$total_rsh)==180)
r_bad <- charToRaw(paste0(rawToChar(r),"202609;1101;999;q\n"))
stopifnot(I$.gov_rsh_parse(r_bad)$status=="ALERT_SOURCE_QUALITY",
          is.null(I$.gov_rsh_parse(r_bad)$data))
d <- charToRaw("EstablecimientoCodigo;ComunaCodigo;RegionCodigo;ignored\n1;1101;01;foo\n2;None;09;bar\n")
dd <- I$.gov_deis_parse(d)
stopifnot(dd$status=="ALERT_SOURCE_QUALITY",is.null(dd$data),dd$diagnostics$invalid_rows==1L,
          !dd$diagnostics$original_strict_approved,!dd$diagnostics$automatic_recoding)
goodd <- I$.gov_deis_parse(charToRaw("EstablecimientoCodigo,ComunaCodigo,RegionCodigo\n1,1101,01\n"))
stopifnot(goodd$status=="OK_STRUCTURAL_ONLY",nrow(goodd$data)==1L,
          !goodd$diagnostics$territorial_reference_checked)
# A CP1252 fixture is constructed from a synthetic non-ASCII ancillary field.
cp <- iconv("periodo;comuna;total de personas - comuna;nombre\n202609;1101;100;\u00e1\n",
            from="UTF-8",to="CP1252")
if(!is.na(cp)) stopifnot(I$.gov_rsh_parse(charToRaw(cp))$diagnostics$encoding=="CP1252")
catj <- rawjson('{"success":true,"result":{"count":5,"results":[{"id":"synthetic-ref","title":"Example","license_id":"sample","license_title":"Example terms"}]}}')
c <- I$.gov_catalogue_parse(catj,1L)
stopifnot(c$status=="OK_CATALOGUE_PAGE",nrow(c$data)==1L,!c$diagnostics$all_results_retrieved)
# Mock the resource licence and ID gate without contacting CKAN.
pid <- "test-dataset"; rid <- "test-resource"; host <- "datos.gob.cl"
url <- paste0("https://",host,"/dataset/",pid,"/resource/",rid,"/download/test.csv")
fixture <- function(license="cc-zero",resource=rid,download=url) {
  charToRaw(as.character(jsonlite::toJSON(list(success=TRUE,result=list(id=pid,
    license_id=license,resources=list(list(id=resource,format="CSV",url=download)))),
    auto_unbox=TRUE)))
}
get_good <- function(...) list(raw=fixture())
get_changed <- function(...) list(raw=fixture("unknown-license"))
get_unsafe <- function(...) list(raw=fixture(download="https://evil.test/data.csv"))
get_mismatch <- function(...) list(raw=fixture(resource="other-resource"))
stopifnot(I$.gov_ckan_resource(get_good,host,pid,rid,"cc-zero")$url==url,
          err(I$.gov_ckan_resource(get_changed,host,pid,rid,"cc-zero")),
          err(I$.gov_ckan_resource(get_unsafe,host,pid,rid,"cc-zero")),
          err(I$.gov_ckan_resource(get_mismatch,host,pid,rid,"cc-zero")))
# Mock the dispatch rather than calling a remote service in package tests.
calls <- character()
mock_get <- function(url,max_bytes,accept="application/json") {
  calls <<- c(calls,url);list(raw=w,md5="synthetic")
}
q <- I$.gov_execute_plan("int_worldbank",list(country="AAA",years=2022:2023),mock_get)
stopifnot(q$status=="OK_STRUCTURAL_ONLY",length(calls)==1L,
          startsWith(calls,"https://api.worldbank.org/v2/country/AAA/"))
mock <- structure(list(source_id="test",status="OK",data=data.frame(secret_observation="SYNTHETIC_SECRET"),
          diagnostics=list(rows=1L),requests=I$.gov_log_empty(),provenance=list(scope="fixture")),
          class="gov_download")
j <- gov_audit_json(mock)
stopifnot(jsonlite::validate(j),!grepl("SYNTHETIC_SECRET",j,fixed=TRUE))
cat("GOVDATAR_STAGE04_ADAPTER_TESTS_OK\n")
