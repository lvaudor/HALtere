#' Retrieve the preferred form of author label from HAL based on authIdHal_i
#' @param authIdHal_i the vector of the identifiers for the author in HAL
#' @return a character vector corresponding to the preferred form of the author's name in HAL
#' @export
#' @examples
#' get_hal_author_preferred_form(299)
get_hal_author_preferred_form <- function(authIdHal_i){
  ids=authIdHal_i %>%
    na.omit() %>%
    unique()
  nids=length(ids)
  message(glue::glue("         Try and get {nids} authors' preferred forms from HAL authors' referential."))
  n=length(ids)
  length_slice=30
  if(n<length_slice){
    n_slices=1
  } else {
    n_slices=ceiling(n/length_slice)
  }
  result_all_slices=as.list(rep(NA,n_slices))
  for (i in 1:n_slices){
    if(n_slices>1){
      Sys.sleep(10)
      message(glue::glue("           Getting authors's preferred forms from HAL: step {i}/{n_slices}"))
    }
    rowmin=((i-1)*length_slice)+1
    rowmax=min(i*length_slice,n)
    q <- paste0("idHal_i:(",paste(authIdHal_i[rowmin:rowmax], collapse = " OR "),") AND valid_s:PREFERRED")
    req <- httr::GET(
      "https://api.hal.science/ref/author/",
      query = list(
        q = q,
        fl = "idHal_i,label_s",
        nrows = (rowmax-rowmin+1),
        wt = "json"
      )
    )
    httr::stop_for_status(req)
    result <- httr::content(req, as = "text", encoding = "UTF-8") %>%
      jsonlite::fromJSON() %>%
      .$response %>%
      .$docs
    if(length(result)==0){result=tibble::tibble(preferred_form=NULL,idHal_i=NULL)}
    result_all_slices[[i]]=result
  }

  if(n_slices==1){result_all_slices=result_all_slices[[1]]}
  if(n_slices>1){
    result_all_slices = result_all_slices %>%
      dplyr::bind_rows()
    colnames(result_all_slices)=c("preferred_form", "idHal_i")
  }
  return(result_all_slices)
}
