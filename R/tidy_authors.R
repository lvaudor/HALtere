#' Description
#' @param custom_name a publications list custom name
#' @param data_dir the path to data directory
#' @return a tibble
#' @export
#' @examples
#' data_ref_authors=tidy_ref_authors("Lise Vaudor")
tidy_ref_authors=function(custom_name, data_dir="inst/data_HALtere"){
  datapath=glue::glue("{data_dir}/{custom_name}/publications.RDS")
  data=readRDS(datapath)
  # get the info about names, ids and affiliation of each author of each ref
  dat=data %>%
    tidyr::unnest(cols=c("authIdHasPrimaryStructure_fs")) %>%
    dplyr::mutate(auth_and_aff=authIdHasPrimaryStructure_fs) %>%
    tidyr::separate(auth_and_aff,sep="_JoinSep_", into=c("auth","affiliation")) %>%
    tidyr::separate(auth, sep="_FacetSep_",into=c("id_auth","name")) %>%
    tidyr::separate(id_auth, sep="-",into=c("id_internal","idHal_i")) %>%
    tidyr::separate(affiliation,sep="_FacetSep_",into=c("id_affiliation","affiliation")) %>%
    dplyr::mutate(get_pref_form=dplyr::case_when(idHal_i==0~FALSE,
                                                           TRUE~TRUE)) %>%
    dplyr::mutate(idHal_i=as.integer(idHal_i))
  # If it is the first time the function is run on this custom_name, get all unknown preferred author forms from HAL and save them in data_ref_authors.RDS
  # Get preferred author form based on id_HAL, if it exists (non-zero value)
  dat_pref_form = dat %>%
    dplyr::filter(get_pref_form) %>%
    dplyr::select(idHal_i, get_pref_form) %>%
    unique()
  if(file.exists(glue::glue("{data_dir}/{custom_name}/data_ref_authors.RDS"))){
    known_authors=readRDS(glue::glue("{data_dir}/{custom_name}/data_ref_authors.RDS")) %>%
      dplyr::select(idHal_i, preferred_form=name) %>%
      unique()
    # Set get_pref_form to TRUE only if this idHal_i is not already in known_authors
    dat_pref_form=dat_pref_form %>%
      dplyr::mutate(get_pref_form=dplyr::case_when(!(idHal_i %in% known_authors$idHal_i)~TRUE,
                                                   TRUE~FALSE))
  }else{known_authors=tibble::tibble(idHal_i=NULL,preferred_form=NULL)}
  idHal_to_find = dat_pref_form %>%
    dplyr::filter(get_pref_form) %>%
    unique() %>%
    dplyr::pull(idHal_i)
  if(length(idHal_to_find)>0){
      known_authors_new= get_hal_author_preferred_form(idHal_to_find)
      known_authors=known_authors %>%
        dplyr::bind_rows(known_authors_new) %>%
        unique()
  }
  dat = dat %>%
    dplyr::left_join(known_authors %>% dplyr::filter(idHal_i!=0), by = "idHal_i") %>%
    dplyr::mutate(name=dplyr::case_when(!is.na(preferred_form) ~ preferred_form,
                                        TRUE ~ name))
  dat_aff=dat  %>%
    dplyr::select(producedDateY_i,affiliation,name) %>%
    unique() %>%
    dplyr::group_by(producedDateY_i,name) %>%
    dplyr::mutate(n=dplyr::n()) %>%
    dplyr::arrange(n=desc(n)) %>%
    dplyr::slice_head(n=1) %>%
    dplyr::select(-n)%>%
    dplyr::ungroup()
  # In case there is a year with no affiliation, keep major affiliation through all times
  dat_aff_maj=dat_aff %>%
    dplyr::select(affiliation,name) %>%
    unique() %>%
    dplyr::group_by(name) %>%
    dplyr::mutate(n=dplyr::n()) %>%
    dplyr::arrange(desc(n)) %>%
    dplyr::slice_head(n=1) %>%
    dplyr::select(-n) %>%
    dplyr::rename(affmaj=affiliation) %>%
    dplyr::ungroup()
  dat=dat %>%
    dplyr::select(-affiliation) %>%
    unique() %>%
    dplyr::left_join(dat_aff,by=c("producedDateY_i","name"),relationship = "many-to-many") %>%
    dplyr::left_join(dat_aff_maj,by=c("name"),relationship = "many-to-many") %>%
    dplyr::mutate(affiliation=dplyr::case_when(is.na(affiliation)~affmaj,
                                               TRUE~affiliation)) %>%
    dplyr::select(-affmaj)
  dat=dat %>%
    dplyr::mutate(name_simplified=stringr::str_extract(name,"(?<=\\s).*$"),
                  affiliation_simplified=stringr::str_replace_all(affiliation,"[^A-Z0-9]*",""))

  saveRDS(dat,glue::glue("{data_dir}/{custom_name}/data_ref_authors.RDS"))
  return(dat)
}


#' Produces a simplified table of ref_authors
#' @param publications a tibble produced with the extract_publications() function
#' @param data_ref_authors a tibble produced with the tidy_ref_authors() function
#' @param yearmin the minimum year to keep in the output table
#' @param yearmax the maximum year to keep in the output table
#' @return a tibble with simplified ref_authors information
#' @export
#' @examples
#' show_ref_authors("BIOEENVIS", data_ref_authors=data_ref_authors)
show_ref_authors=function(custom_name, data_dir="inst/data_HALtere", yearmin, yearmax){
  data_ref_authors=readRDS(glue::glue("{data_dir}/{custom_name}/data_ref_authors.RDS"))
  publications=readRDS(glue::glue("{data_dir}/{custom_name}/publications.RDS"))
  data_ref_authors= data_ref_authors %>%
    tidyr::unite("authors",all_of(c("name","affiliation")),sep=" (") %>%
    dplyr::mutate(authors=paste0(authors,")")) %>%
    dplyr::select(id_ref,authors) %>%
    dplyr::group_by(id_ref) %>%
    tidyr::nest() %>%
    dplyr::mutate(authors=purrr::map_chr(data, ~paste0(.$authors,collapse="; "))) %>%
    dplyr::select(-data) %>%
    dplyr::ungroup() %>%
    dplyr::select(id_ref,authors)
  publis=publications %>%
    dplyr::mutate(title=dplyr::case_when(translate_title_s==TRUE~paste0(title_s," (translated)"),TRUE~en_title_s),
                  keywords=dplyr::case_when(translate_keyword_s==TRUE~paste0(keyword_s," (translated)"),TRUE~en_keyword_s),
                  abstract=dplyr::case_when(translate_keyword_s==TRUE~paste0(abstract_s," (translated)"),TRUE~en_abstract_s)) %>%
    dplyr::mutate(link=glue::glue("<a href='https://hal.science/{halId_s}' target='_blank'>🔗</a>")) %>%
    dplyr::select(link,
                  id_ref,
                  title,
                  journal=journalTitle_s,
                  docType=docType_s,
                  year=producedDateY_i,
                  keywords,
                  abstract,
                  text) %>%
    dplyr::filter(year>=yearmin,
                  year<=yearmax) %>%
    dplyr::left_join(data_ref_authors) %>%
    unique()

}


#' Description
#' @param custom_name a publications list custom name
#' @param data_dir the path to data directory. Defaults to inst/data_HALtere
#' @return a tibble with all title words
#' @export
#' @examples
#' data_words=tidy_words("BIOEENVIS", data_dir="inst/data_HALtere")
tidy_words=function(custom_name, data_dir="inst/data_HALtere"){
  datapath=glue::glue("{data_dir}/{custom_name}/data_ref_authors.RDS")
  data_ref_authors = readRDS(datapath)
  data(lexicon_en)
  res=data_ref_authors %>%
    tidytext::unnest_tokens(output=word,input=title_s,token="words")%>%
    dplyr::left_join(lexicon_en,by="word") %>%
    dplyr::filter(is.na(type)| type %in% c("adj","ver","nom")) %>%
    dplyr::mutate(lemma_completed=dplyr::case_when(is.na(lemma)~word,
                                                   TRUE~lemma)) %>%
    dplyr::mutate(lemma_completed=stringr::str_replace_all(lemma_completed,"^[0-9]*$","")) %>%
    dplyr::select(halId_s,
                  producedDateY_i,
                  name,
                  affiliation,
                  name_simplified,
                  affiliation_simplified,
                  word,
                  type,
                  lemma_completed)

  saveRDS(res,glue::glue("{data_dir}/{custom_name}/data_words.RDS"))
  return(res)
}

#' Get groups stats from publications and groups-relative stats
#' @param custom_name a publications list custom name
#' @param data_dir the path to data directory
#' @param method method to shorten names. Defaults to "shortest"
#' @param type whether to group by "people" or "labs"
#' @return a tibble
#' @export
#' @examples
#' data_labs=tidy_groups("Lise Vaudor",type="labs")
#' data_people=tidy_groups("Lise Vaudor",type="people")
tidy_groups=function(custom_name, data_dir="inst/data_HALtere",method="shortest", type="people"){
  datapath=glue::glue("{data_dir}/{custom_name}/data_ref_authors.RDS")
  data_ref_authors = readRDS(datapath)
  if(type=="labs"){
    data_ref_authors=data_ref_authors %>%
    dplyr::mutate(name=affiliation,
                  name_simplified=affiliation_simplified)
    }
  dat_groups=data_ref_authors %>%
    dplyr::group_by(name,name_simplified,affiliation, producedDateY_i, docType_s) %>%
    dplyr::summarise(nrefs=dplyr::n_distinct(id_ref),
                     .groups="drop")
  data_words=readRDS(glue::glue("{data_dir}/{custom_name}/data_words.RDS")) %>%
    dplyr::select(halId_s,lemma_completed)

  words=data_ref_authors %>%
    dplyr::select(halId_s,name,affiliation) %>%
    dplyr::left_join(data_words, by="halId_s") %>%
    HALtere::tidy_specificities(
      lemma_completed,
      name,
      top_spec = 1
  )
  dat_groups=dat_groups %>%
    dplyr::left_join(words,by=c("name"="name")) %>%
    dplyr::mutate(lemma_completed=dplyr::case_when(lemma_completed==0~"",
                                                   TRUE~lemma_completed))
  saveRDS(dat_groups,glue::glue("{data_dir}/{custom_name}/data_{type}.RDS"))
  return(dat_groups)
}
