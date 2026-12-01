#' Inflation target lines or shading
#' 
#' Highlight the RBA inflation target with either shading or horizontal lines.
#' @param min,max Values to use in the plot. Defaults to 2 and 3, respectively. 
#' @param official A logical determining whether to use the start date of only official, mandated targeting. Inflation targeting was adopted by the RBA in 1993, but was not mandated as an official target until 1996.
#' @param start_date A date, which if specified will override the default start date of inflation targeting. If used, \code{official} will be ignored.
#' @param colour,fill,alpha Colour/fill of lines/shading. Defaults to \code{grey_01}.
#' @param label A character string to annotate the target e.g. "Inflation Target". Defaults to NULL (no label).
#' @param label_x,label_y x- and y- coordinates for where to position the \code{label}.
#' @param label_size Size of \code{label} text (in pts). Defaults to 7, which is slightly smaller than other text (9).
#' @param label_colour Colour of \code{label} text. Defaults to be the same as \code{colour} or \code{fill}.
#' @param facet If used in a faceted ggplot, specify the facet(s) you want the inflation target to appear on.
#' @param facet_variable The variable name used in your \code{facet_wrap()}. Defaults to "category", i.e. \code{facet_wrap(~category)}.
#' @references Statement on the Conduct of Monetary Policy, Reserve Bank of Australia, September 1996, \url{https://www.rba.gov.au/monetary-policy/framework/stmt-conduct-mp-1-14081996.html}
#' @examples
#' library(ggplot2)
#'
#' example_data <- data.frame(
#'   date = as.Date(c(
#'     "1992-01-01", "1993-01-01", "1994-01-01",
#'     "1995-01-01", "1996-01-01", "1997-01-01"
#'   )),
#'   value = c(1.5, 2.0, 3.5, 4.0, 2.5, 1.8)
#' )
#'
#' p <- ggplot(example_data, aes(date, value)) +
#'   geom_line()
#'
#' p + inflation_target_shading()
#' p + inflation_target_lines()
#' 
#' @name inflation
NULL

#' @rdname inflation
#' @export
inflation_target_lines <- function(
    min = 2, 
    max = 3, 
    official = FALSE, 
    start_date = NULL, 
    linetype = "dashed", 
    colour = grey_01, 
    label = NULL, 
    label_x = "2017-08-01", 
    label_y = 3, 
    label_size = 7, 
    label_colour = NULL, 
    facet = NULL, 
    facet_variable = "category", 
    ...){
  if(is.null(label_colour)) label <- ""
  
  if(is.null(label_colour)) {
    label_col <- colour
  }
  else {
    label_col <- label_colour
  }
  
  if(is.null(start_date)){
    if(official) {
      start_date <- as.Date("1996-08-14")}
    else{
      start_date <- as.Date("1993-06-01")
    }
  } else{
    start_date <- start_date
  }
  
  if(is.null(facet)) {  
    df <- data.frame(xmin = start_date, xmax = as.Date(Inf), ymin = min, ymax = max,
                     x = as.Date(label_x), y = label_y, label = label)
  }
  else {
    df <- data.frame(xmin = start_date, xmax = as.Date(Inf), ymin = min, ymax = max,
                     x = as.Date(label_x), y = label_y, label = label, facet_temp = factor(facet))
    colnames(df)[which(names(df) == "facet_temp")] <- facet_name
    names(label_df)[names(label_df) == "facet_temp"] <- facet_variable
    
  }
  
  list(
    geom_linerange(
      data = df, mapping = aes(xmin = .data$xmin, 
                               xmax = .data$xmax, 
                               y = .data$min), 
      colour = colour, linetype = linetype, inherit.aes = FALSE, ...
    ),
    geom_linerange(
      data = df, mapping = aes(xmin = .data$xmin, 
                               xmax = .data$xmax, 
                               y = .data$max), 
      colour = colour, linetype = linetype, inherit.aes = FALSE, ...
    ),
    geom_text(
      data = df, 
      mapping = aes(x = .data$x, y = .data$y, label = .data$label), 
      colour = label_col, inherit.aes = FALSE, family = 'Public Sans', fontface = 'plain', vjust = -0.2,
      size = label_size / ggplot2::.pt
    )
  )
}

#' @rdname inflation
#' @export
inflation_target_shading <- function(
    min = 2, 
    max = 3, 
    official = FALSE, 
    start_date = NULL, 
    fill = grey_01, 
    alpha = 0.1, 
    label = NULL, 
    label_x = "2017-08-01", 
    label_y = 3, 
    label_size = 7, 
    label_colour = NULL, 
    facet = NULL, 
    facet_name = "category", 
    ...){
  if(is.null(label_colour)) label <- ""

  if(is.null(label_colour)) {
    label_col <- fill
  }
  else {
    label_col <- label_colour
  }
  
  if(is.null(start_date)){
    if(official) {
      start_date <- as.Date("1996-08-14")}
    else{
      start_date <- as.Date("1993-06-01")
    }
  } else{
    start_date <- start_date
  }
  
  if(is.null(facet)) {
    df <- data.frame(xmin = start_date, xmax = as.Date(Inf), ymin = min, ymax = max,
                     x = as.Date(label_x), y = label_y, label = label)
  }
  else {
    df <- data.frame(xmin = start_date, xmax = as.Date(Inf), ymin = min, ymax = max,
                     x = as.Date(label_x), y = label_y, label = label, facet_temp = factor(facet))
    colnames(df)[which(names(df) == "facet_temp")] <- facet_name
  }
  
  list(
    geom_rect(
      data = df, 
      mapping = aes(xmin = .data$xmin, xmax = .data$xmax, ymin = .data$ymin, ymax = .data$ymax), 
      fill = fill, alpha = alpha, inherit.aes = FALSE, ...),
    geom_text(
      data = df, 
      mapping = aes(x = .data$x, y = .data$y, label = .data$label), 
      colour = label_col, inherit.aes = FALSE, family = 'Public Sans', fontface = 'plain', vjust = -0.2,
      size = label_size / ggplot2::.pt
    )
  )
}
