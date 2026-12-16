library(tidyverse)

load_methyl_classifications = function(path='../../data/methylation/methyl_classifications.tsv'){
    dropq = function(x){sub("\\?$", "", x)}
    df = read_tsv(path) %>%
        mutate(
            mc = class %>% dropq,
            clc = class %>% endsWith("?"),
            msc = subclass %>% dropq,
            sclc = subclass %>% endsWith("?"),
            sample = str_replace(sample, "_.*$", "") # drop suffixes
        )
    return(df)
}
load_pt_metadata = function(path='../../data/pt_metadata.tsv'){
    return(
        read_tsv(path)
    )
}
load_bs_metadata = function(path='../../data/bs_metadata.tsv'){
    df = read_tsv(path) %>%
        mutate(sample = str_replace(sample, "_.*$", "")) # drop suffixes
    return(df)
}
load_variants = function(
    cnvs = '../../data/methylation/methyl_cnvs.tsv',
    snvs = NULL
){
    if (!is.null(cnvs)){
        cnvs = read.table(cnvs,sep='\t',header=TRUE,stringsAsFactors=FALSE,row.names=1,check.names=FALSE)
        rownames(cnvs) <- gsub("_.*$", "", rownames(cnvs)) # drop suffixes
        cnvs <- cnvs %>% as.matrix %>% t()
    }
    return(cnvs)
}
load_annotations = function(){
    differential_DDLS_diagnosis = function(cnvmatrix){colnames(cnvmatrix)[cnvmatrix["MDM2",] == "AMP"]}
    d_ddls = load_variants() %>% differential_DDLS_diagnosis()
    bs = load_bs_metadata() %>%
        left_join(load_pt_metadata(),by='case') %>%
        inner_join(load_methyl_classifications(),by='sample') %>%
        mutate(ddls = (sample %in% d_ddls))

    return(bs)
}

sample_order = function(samples){
    # Sort sample names by their 3-digit numeric suffix, ascending.
    # Within the same number, samples prefixed 'PDX' follow the patient sample (SAR008, PDXSAR008).
    num = as.integer(stringr::str_extract(samples, "\\d{3}$"))
    if (any(is.na(num))) warning("sample_order: no 3-digit suffix for ", paste(samples[is.na(num)], collapse = ", "), "; placed last")
    pdx = stringr::str_starts(samples, "PDX")
    samples[order(num, pdx)]
}
