COLORS_YML <- "../../config/colors.yml"  # relative to analyses/<area>/

get_palette <- function(name, path = COLORS_YML){
    ## Named character vector (label -> hex) for palette `name` in config/colors.yml,
    ## in file order. Usable as ComplexHeatmap `col =` / legend fills, or ggplot2 scale_*_manual(values = ...).
    pal <- yaml::read_yaml(path)[[name]]
    if (is.null(pal)) stop("get_palette: no palette '", name, "' in ", path)
    unlist(pal)
}
