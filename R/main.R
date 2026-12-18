#' NCREIF API Login
#'
#' Logs in to the NCREIF Query Tool API and returns a bearer token.
#' @param Username NCREIF username (email)
#' @param Password NCREIF Password
#' @keywords internal
ncreif_login <- function(Username, Password) {
  body <- jsonlite::toJSON(list(email = Username, password = Password), auto_unbox = TRUE)
  h <- curl::new_handle(url = "https://qt-api.ncreif.org/Login/Login", postfields = body)
  curl::handle_setheaders(h, "Content-Type" = "application/json")
  resp <- curl::curl_fetch_memory("https://qt-api.ncreif.org/Login/Login", h)

  if (resp$status_code != 200) {
    stop(paste0("NCREIF login failed (HTTP ", resp$status_code, "): ", rawToChar(resp$content)))
  }

  parsed <- jsonlite::fromJSON(rawToChar(resp$content))
  token <- parsed$token
  if (is.null(token)) token <- parsed$accessToken
  if (is.null(token)) token <- parsed$message

  if (is.null(token) || !nzchar(token)) {
    stop("NCREIF login succeeded but no bearer token was found in the response.")
  }

  token
}

#' Main NCREIF Query Function
#'
#' This Function will query the NCREIF Query Tool API
#' @param SelectString SQl Select String for API, does not include select keyword. Fields are Bracketed. All Fields must be in aggregate function.
#' @param WhereString SQL string for where parameters of query. All Fields must be bracketed.
#' @param GroupByString SQL Group by fields. Each field must be bracketed, seperated with commas. Must include at least one group by field.
#' @param Username NCREIF username
#' @param Password NCREIF Password
#' @param Verbose True/False for development.
#' @param DataType integer defining which NCREIF dataset queried
#' @export
#' @examples
#' \dontrun{
#' SelectString="SUM([NOI]) AS NOI,SUM([CapEx])AS CapEx, SUM([MV]) AS MV,SUM([MVLag1])AS MVLag1, SUM([PSales])AS PSales, Round(SUM([Denom]),4) AS Denom, Round(Sum([NOI]) / Sum([Denom]),4) AS IncomeReturn,Round((Sum([MV])-Sum([MVLag1])-Sum([CapEx])+Sum([PSALES]))/(Sum([DENOM])),4) AS CapitalReturn, Round((Sum([NOI]) / Sum([Denom]))+(Sum([MV])-Sum([MVLag1])-Sum([CapEx])+Sum([PSALES]))/(Sum([DENOM])),4) AS TotalReturn,Count([MV]) AS PropCount"
#' WhereString="[NPI]=1"
#' GroupByString="[Period],[YYYYQ] ,[Year],[Quarter]"
#' NCREIF(SelectString,WhereString,GroupByString,Username="you@example.com",Password="yourpassword",DataType=3,verbose=FALSE)
#' }

NCREIF<-function(SelectString,WhereString,GroupByString,Username,Password,DataType=3,verbose){
  token <- ncreif_login(Username, Password)

  body <- jsonlite::toJSON(list(
    p_DataTypeId = DataType,
    p_SelectQuery = SelectString,
    p_WhereClause = WhereString,
    p_GroupbyClause = GroupByString,
    kpi = "",
    p_QueryData = 0L
  ), auto_unbox = TRUE)

  h <- curl::new_handle(url = "https://qt-api.ncreif.org/QT_V2/ExecuteQuery", postfields = body)
  curl::handle_setheaders(h,
                           "Content-Type" = "application/json",
                           "Authorization" = paste("Bearer", token)
  )
  t1<-curl::curl_fetch_memory("https://qt-api.ncreif.org/QT_V2/ExecuteQuery", h)

  if(t1$status_code==200){
  parsed <- jsonlite::fromJSON(rawToChar(t1$content))
  rowsList <- parsed$rows
  if(verbose){return(t1)}

  if(is.null(rowsList) || length(rowsList)==0){
    return(data.frame())
  }

  results <- do.call(rbind, lapply(rowsList$fields, function(f){
    as.data.frame(setNames(as.list(f$value), f$name), stringsAsFactors = FALSE)
  }))

  if("YYYYQ" %in% colnames(results)){
    results$Date<-data.frame(Date=as.Date(paste(substr(results$YYYYQ,1,4),as.numeric(substr(results$YYYYQ,5,5))*3,ifelse(substr(results$YYYYQ,5,5) %in% c("4","1"),31,30),sep="-"),"%Y-%m-%d"))$Date
  }
    for(i in which(!colnames(results) %in% c(strsplit(gsub("\\]","",gsub("\\[","",GroupByString)),",")[[1]],"Date","Tranche"))){
      if(any(!is.na(as.numeric(results[,i])))){
        results[,i]<-as.numeric(results[,i])}

    }
    return(results)
  }else{

    errorbody<-jsonlite::fromJSON(rawToChar(t1$content))
    errorstring<-errorbody$detail
    if(is.null(errorstring)) errorstring<-errorbody$title
    if(is.null(errorstring)) errorstring<-rawToChar(t1$content)
    stop(paste0("API Error: ",errorstring))
  }

}
