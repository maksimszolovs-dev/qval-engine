# QVal engine - psychometric validation engine for QVal Desktop
# Copyright (C) 2026 the QVal authors listed in engine/AUTHORS
#
# This program is free software: you can redistribute it and/or modify it
# under the terms of the GNU General Public License as published by the Free
# Software Foundation, either version 3 of the License, or (at your option)
# any later version.
#
# This program is distributed in the hope that it will be useful, but WITHOUT
# ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS
# FOR A PARTICULAR PURPOSE. See the GNU General Public License for more details.
#
# You should have received a copy of the GNU General Public License along with
# this program (engine/LICENSE). If not, see <https://www.gnu.org/licenses/>.

# QVal publication report exporter (dev.322).
#
# Produces ONE Word document from the report model built by the desktop UI
# (D14CoreFlow.tsx buildPublicationReportModel). PDF is no longer drawn with R
# graphics: the desktop converts this same .docx to PDF (Microsoft Word or
# LibreOffice), so Word and PDF are always the same document.
#
# Layout decisions (Maksim, 2026-12-06): Times New Roman throughout; tables are
# numbered 1, 2, 3 ... (main, post-hoc and decision tables) and S1, S2 ...
# (supplementary); APA-style captions ("Table 1" in bold, title in italics);
# number formatting is taken unchanged from the model (0.842, p <0.001);
# analysis status is reported in "Reproducibility information"; R packages
# and methods are cited in "References".
args <- commandArgs(trailingOnly=TRUE)
arg_value <- function(flag){i<-match(flag,args); if(is.na(i)||i==length(args)) NA_character_ else args[[i+1L]]}
request_path<-arg_value("--request"); result_path<-arg_value("--result")
if(!requireNamespace("jsonlite",quietly=TRUE)) stop("jsonlite unavailable",call.=FALSE)
write_result<-function(x) writeLines(jsonlite::toJSON(x,auto_unbox=TRUE,pretty=TRUE,null="null",na="null"),result_path,useBytes=TRUE)
fail<-function(x){write_result(list(status="EXPORT_ERROR",message=as.character(x)));stop(x,call.=FALSE)}
req<-tryCatch(jsonlite::fromJSON(request_path,simplifyVector=FALSE),error=function(e)fail(conditionMessage(e)))
fmt<-tolower(as.character(req$format[[1]])); out<-as.character(req$output_path[[1]]); rpt<-req$report
if(!identical(fmt,"docx")) fail("The R exporter writes .docx only; PDF is converted from the same Word document by QVal Desktop.")
miss<-c("officer","flextable")[!vapply(c("officer","flextable"),requireNamespace,logical(1),quietly=TRUE)]
if(length(miss)) fail(paste("Required package(s) unavailable:",paste(miss,collapse=", ")))

scalar<-function(x,d=""){if(is.null(x)||!length(x)||(length(x)==1L&&is.na(x[[1]])))d else as.character(x[[1]])}
vec<-function(x) if(is.null(x)) character() else vapply(x,function(z) if(is.null(z)) "" else as.character(z),character(1))
rows_df<-function(tab){h<-vec(tab$headers); rr<-tab$rows; if(!length(rr)) return(NULL)
  m<-do.call(rbind,lapply(rr,function(r){z<-vec(r);length(z)<-length(h);z[is.na(z)]<-"";z}))
  if(is.null(dim(m))) m<-matrix(m,nrow=1)
  d<-as.data.frame(m,stringsAsFactors=FALSE); names(d)<-make.unique(h); d}
bold_matrix<-function(tab,d){b<-tab$bold; if(is.null(b)||!length(b)||is.null(d)) return(NULL)
  m<-matrix(FALSE,nrow(d),ncol(d))
  for(i in seq_len(min(length(b),nrow(d)))){bi<-vapply(b[[i]],isTRUE,logical(1)); k<-min(length(bi),ncol(d)); if(k) m[i,seq_len(k)]<-bi[seq_len(k)]}
  m}

# ---------------------------------------------------------------- typography
FONT<-"Times New Roman"
tx<-function(size=11,bold=FALSE,italic=FALSE,color="black") officer::fp_text(font.family=FONT,font.size=size,bold=bold,italic=italic,color=color)
p_body<-officer::fp_par(text.align="justify",line_spacing=1.15,padding.bottom=6)
p_left<-officer::fp_par(text.align="left",line_spacing=1.15,padding.bottom=4)
p_caption<-officer::fp_par(text.align="left",padding.top=10,padding.bottom=0,keep_with_next=TRUE)
p_caption2<-officer::fp_par(text.align="left",padding.bottom=4,keep_with_next=TRUE)
p_note<-officer::fp_par(text.align="justify",line_spacing=1.0,padding.top=3,padding.bottom=8)
# dev.341: visible gap after every table (after its Note, or after the table itself when there is no Note)
p_table_gap<-officer::fp_par(line_spacing=1.0,padding.top=0,padding.bottom=18)
p_ref<-officer::fp_par(text.align="left",line_spacing=1.0,padding.bottom=4,padding.left=18)

# Page geometry: A4, 2 cm margins; landscape sections for wide tables.
MARGIN<-0.787
page_w<-c(portrait=8.27-2*MARGIN, landscape=11.69-2*MARGIN)
study<-scalar(rpt$metadata$study_name)
report_date<-scalar(rpt$metadata$report_date,format(Sys.Date(),"%Y-%m-%d"))
footer<-officer::block_list(officer::fpar(
  officer::ftext(paste0(if(nzchar(study)) paste0(study,"  ·  ") else "","QVal report  ·  ",report_date,"  ·  Page "),tx(9,color="#333333")),
  officer::run_word_field("PAGE",prop=tx(9,color="#333333")),
  officer::ftext(" of ",tx(9,color="#333333")),
  officer::run_word_field("NUMPAGES",prop=tx(9,color="#333333")),
  fp_p=officer::fp_par(text.align="center")))
section<-function(orient) officer::prop_section(
  page_size=officer::page_size(orient=orient),
  page_margins=officer::page_mar(top=MARGIN,bottom=MARGIN,left=MARGIN,right=MARGIN,header=0.4,footer=0.4),
  type="nextPage",footer_default=footer)

doc<-officer::read_docx()
doc<-tryCatch(officer::docx_set_paragraph_style(doc,style_id="Normal",style_name="Normal",fp_p=officer::fp_par(line_spacing=1.15),fp_t=officer::fp_text_lite(font.family=FONT,font.size=11)),error=function(e)doc)
# The default template takes heading numbers and some style text from the theme
# fonts (Calibri/Cambria); point both theme fonts at the report font.
invisible(tryCatch({
  th<-file.path(doc$package_dir,"word","theme","theme1.xml")
  if(file.exists(th)){
    z<-readLines(th,warn=FALSE,encoding="UTF-8")
    z<-gsub('(<a:(major|minor)Font>\\s*<a:latin typeface=")[^"]*"',paste0("\\1",FONT,'"'),z,perl=TRUE)
    writeLines(z,th,useBytes=TRUE)
  }
},error=function(e)NULL))
doc<-officer::body_set_default_section(doc,section("portrait"))
current_orient<-"portrait"
set_orient<-function(doc,orient){
  if(identical(orient,current_orient)) return(doc)
  # Close the running section with its own orientation, then continue in the new one.
  doc<-officer::body_end_block_section(doc,officer::block_section(section(current_orient)))
  current_orient<<-orient
  doc}

para<-function(doc,txt,fp=p_body,prop=tx()) officer::body_add_fpar(doc,officer::fpar(officer::ftext(txt,prop),fp_p=fp),style="Normal")
heading<-function(doc,txt,lvl=1) officer::body_add_fpar(doc,officer::fpar(officer::ftext(txt,tx(if(lvl==1)14 else 12,bold=TRUE)),fp_p=officer::fp_par(padding.top=if(lvl==1)12 else 8,padding.bottom=4,keep_with_next=TRUE)),style=if(lvl==1)"heading 1" else "heading 2")

# Version and year of an installed R package (citations such as "Revelle, {year:psych}").
pkg_version<-function(p) tryCatch(as.character(utils::packageVersion(p)),error=function(e)"not installed")
pkg_year<-function(p){d<-tryCatch(utils::packageDescription(p),error=function(e)NULL); if(is.null(d)||!is.list(d)) return("n.d."); y<-scalar(d$`Date/Publication`,scalar(d$Date,scalar(d$Packaged))); y<-regmatches(y,regexpr("[0-9]{4}",y)); if(length(y)) y else "n.d."}
fill_years<-function(x){hits<-regmatches(x,gregexpr("\\{year:[A-Za-z0-9.]+\\}",x))[[1]]; for(h in unique(hits)){p<-sub("^\\{year:([A-Za-z0-9.]+)\\}$","\\1",h); x<-gsub(h,if(identical(p,"R")) R.version$year else pkg_year(p),x,fixed=TRUE)}; x}

# Column widths from content: never narrower than the longest single word of the
# header (headers wrap between words, not inside them); long prose cells are capped.
col_widths<-function(d,total,fs=9){
  charw<-function(s){s<-as.character(s); s[is.na(s)]<-""; nchar(s,type="width")}
  hdr<-names(d)
  hw<-vapply(hdr,function(h) max(charw(strsplit(h,"[ /]")[[1]]),1),numeric(1))
  cw<-vapply(seq_along(hdr),function(j){v<-charw(d[[j]]); if(!length(v)) 0 else max(v)},numeric(1))
  cwid<-0.55*fs/72                                  # average glyph width (inches)
  minw<-(pmax(hw,pmin(cw,12))+1.5)*cwid             # short values and header words never break
  pref<-(pmax(hw,pmin(cw,30),pmin(charw(hdr),14))+1.5)*cwid
  if(sum(pref)<=total) return(pref*total/sum(pref))
  if(sum(minw)<=total){extra<-pref-minw; return(minw+extra*(total-sum(minw))/sum(extra))}
  minw*total/sum(minw)}

table_counter<-0L; supp_counter<-0L
add_table<-function(doc,tab,supp=FALSE){
  d<-rows_df(tab)
  orient<-if(isTRUE(tab$landscape)) "landscape" else "portrait"
  doc<-set_orient(doc,orient)
  if(supp){supp_counter<<-supp_counter+1L; label<-paste0("Table S",supp_counter)} else {table_counter<<-table_counter+1L; label<-paste0("Table ",table_counter)}
  doc<-officer::body_add_fpar(doc,officer::fpar(officer::ftext(label,tx(11,bold=TRUE)),fp_p=p_caption),style="Normal")
  doc<-officer::body_add_fpar(doc,officer::fpar(officer::ftext(scalar(tab$title),tx(11,italic=TRUE)),fp_p=p_caption2),style="Normal")
  if(is.null(d)){
    doc<-para(doc,scalar(tab$empty_message,"No rows are available for this table."),p_left,tx(10,italic=TRUE))
  } else {
    fs<-if(ncol(d)>=11) 8 else if(ncol(d)>=8) 8.5 else 9.5
    ft<-flextable::flextable(d)
    ft<-flextable::theme_booktabs(ft)
    ft<-flextable::font(ft,fontname=FONT,part="all")
    ft<-flextable::fontsize(ft,size=fs,part="all")
    ft<-flextable::bold(ft,part="header")
    ft<-flextable::padding(ft,padding.top=2,padding.bottom=2,padding.left=3,padding.right=3,part="all")
    ft<-flextable::valign(ft,valign="center",part="all")
    ft<-flextable::align(ft,align="center",part="all")
    ft<-flextable::align(ft,j=1,align="left",part="all")
    bm<-bold_matrix(tab,d)
    if(!is.null(bm)) for(i in seq_len(nrow(bm))) for(j in seq_len(ncol(bm))) if(bm[i,j]) ft<-flextable::bold(ft,i=i,j=j,part="body")
    w<-col_widths(d,page_w[[orient]],fs)
    ft<-flextable::width(ft,j=seq_len(ncol(d)),width=w)
    ft<-tryCatch(flextable::set_table_properties(ft,layout="fixed",width=0,opts_word=list(split=FALSE,repeat_headers=TRUE)),
                 error=function(e) flextable::set_table_properties(ft,layout="fixed",width=0,opts_word=list(split=FALSE)))
    doc<-flextable::body_add_flextable(doc,ft,align="left")
  }
  n<-scalar(tab$note)
  if(nzchar(n)) doc<-officer::body_add_fpar(doc,officer::fpar(officer::ftext("Note. ",tx(9,italic=TRUE)),officer::ftext(n,tx(9)),fp_p=p_note),style="Normal")
  doc<-officer::body_add_fpar(doc,officer::fpar(officer::ftext(" ",tx(6)),fp_p=p_table_gap),style="Normal")
  doc}

REFS<-list(
  # 1.0.1: QVal Desktop itself; the DOI always leads to the latest version, the version used is stated in the text.
  qvaldesktop=function() {v<-sub("^QVal Desktop\\s*","",scalar(rpt$metadata$app_version)); paste0("Zolovs, M., & Zolova, A. (2026). QVal Desktop",if(nzchar(v)) paste0(" (Version ",v,")") else ""," [Computer software]. Zenodo. https://doi.org/10.5281/zenodo.25625845")},
  bagozzi1988=function() "Bagozzi, R. P., & Yi, Y. (1988). On the evaluation of structural equation models. Journal of the Academy of Marketing Science, 16(1), 74–94. https://doi.org/10.1007/BF02723327",
  bentler1980=function() "Bentler, P. M., & Bonett, D. G. (1980). Significance tests and goodness of fit in the analysis of covariance structures. Psychological Bulletin, 88(3), 588–606. https://doi.org/10.1037/0033-2909.88.3.588",
  browne1992=function() "Browne, M. W., & Cudeck, R. (1992). Alternative ways of assessing model fit. Sociological Methods & Research, 21(2), 230–258. https://doi.org/10.1177/0049124192021002005",
  chen2007=function() "Chen, F. F. (2007). Sensitivity of goodness of fit indexes to lack of measurement invariance. Structural Equation Modeling: A Multidisciplinary Journal, 14(3), 464–504. https://doi.org/10.1080/10705510701301834",
  choi2011=function() "Choi, S. W., Gibbons, L. E., & Crane, P. K. (2011). lordif: An R package for detecting differential item functioning using iterative hybrid ordinal logistic regression/item response theory and Monte Carlo simulations. Journal of Statistical Software, 39(8), 1–30. https://doi.org/10.18637/jss.v039.i08",
  cohen1988=function() "Cohen, J. (1988). Statistical power analysis for the behavioral sciences (2nd ed.). Lawrence Erlbaum Associates.",
  comrey1992=function() "Comrey, A. L., & Lee, H. B. (1992). A first course in factor analysis (2nd ed.). Lawrence Erlbaum Associates.",
  cosmin2024=function() "Mokkink, L. B., Elsman, E. B. M., & Terwee, C. B. (2024). COSMIN guideline for systematic reviews of patient-reported outcome measures version 2.0. Quality of Life Research, 33(11), 2929–2939. https://doi.org/10.1007/s11136-024-03761-6",
  cosminmanual=function() "COSMIN. (2024). COSMIN manual for systematic reviews of PROMs, version 2.0: Criteria for good measurement properties (pp. 56–57). https://www.cosmin.nl/wp-content/uploads/COSMIN-manual-V2_final.pdf",
  curran2016=function() "Curran, P. G. (2016). Methods for the detection of carelessly invalid responses in survey data. Journal of Experimental Social Psychology, 66, 4–19. https://doi.org/10.1016/j.jesp.2015.07.006",
  devet2006=function() "de Vet, H. C. W., Terwee, C. B., Knol, D. L., & Bouter, L. M. (2006). When to use agreement versus reliability measures. Journal of Clinical Epidemiology, 59(10), 1033–1039. https://doi.org/10.1016/j.jclinepi.2005.10.015",
  devet2011=function() "de Vet, H. C. W., Terwee, C. B., Mokkink, L. B., & Knol, D. L. (2011). Measurement in medicine: A practical guide. Cambridge University Press.",
  forero2009=function() "Forero, C. G., Maydeu-Olivares, A., & Gallardo-Pujol, D. (2009). Factor analysis with ordinal indicators: A Monte Carlo study comparing DWLS and ULS estimation. Structural Equation Modeling: A Multidisciplinary Journal, 16(4), 625–641. https://doi.org/10.1080/10705510903203573",
  husted2000=function() "Husted, J. A., Cook, R. J., Farewell, V. T., & Gladman, D. D. (2000). Methods for assessing responsiveness: A critical review and recommendations. Journal of Clinical Epidemiology, 53(5), 459–468. https://doi.org/10.1016/S0895-4356(99)00206-1",
  kline2016=function() "Kline, R. B. (2016). Principles and practice of structural equation modeling (4th ed.). Guilford Press.",
  koo2016=function() "Koo, T. K., & Li, M. Y. (2016). A guideline of selecting and reporting intraclass correlation coefficients for reliability research. Journal of Chiropractic Medicine, 15(2), 155–163. https://doi.org/10.1016/j.jcm.2016.02.012",
  lakens2017=function() "Lakens, D. (2017). Equivalence tests: A practical primer for t tests, correlations, and meta-analyses. Social Psychological and Personality Science, 8(4), 355–362. https://doi.org/10.1177/1948550617697177",
  landis1977=function() "Landis, J. R., & Koch, G. G. (1977). The measurement of observer agreement for categorical data. Biometrics, 33(1), 159–174. https://doi.org/10.2307/2529310",
  meade2012=function() "Meade, A. W., & Craig, S. B. (2012). Identifying careless responses in survey data. Psychological Methods, 17(3), 437–455. https://doi.org/10.1037/a0028085",
  peterson2000=function() "Peterson, R. A. (2000). A meta-analysis of variance accounted for and factor loadings in exploratory factor analysis. Marketing Letters, 11(3), 261–275. https://doi.org/10.1023/A:1008191211004",
  revicki2008=function() "Revicki, D., Hays, R. D., Cella, D., & Sloan, J. (2008). Recommended methods for determining responsiveness and minimally important differences for patient-reported outcomes. Journal of Clinical Epidemiology, 61(2), 102–109. https://doi.org/10.1016/j.jclinepi.2007.03.012",
  rcore=function() paste0("R Core Team. (",R.version$year,"). R: A language and environment for statistical computing (Version ",R.version$major,".",R.version$minor,") [Computer software]. R Foundation for Statistical Computing. https://www.R-project.org/"),
  lavaan=function() paste0("Rosseel, Y. (2012). lavaan: An R package for structural equation modeling. Journal of Statistical Software, 48(2), 1–36. https://doi.org/10.18637/jss.v048.i02 (lavaan version ",pkg_version("lavaan")," was used)."),
  psych=function() paste0("Revelle, W. (",pkg_year("psych"),"). psych: Procedures for psychological, psychometric, and personality research (R package version ",pkg_version("psych"),") [Computer software]. Northwestern University. https://CRAN.R-project.org/package=psych"),
  semtools=function() paste0("Jorgensen, T. D., Pornprasertmanit, S., Schoemann, A. M., & Rosseel, Y. (",pkg_year("semTools"),"). semTools: Useful tools for structural equation modeling (R package version ",pkg_version("semTools"),") [Computer software]. https://CRAN.R-project.org/package=semTools"),
  gparotation=function() paste0("Bernaards, C. A., & Jennrich, R. I. (",pkg_year("GPArotation"),"). GPArotation: Gradient projection factor rotation (R package version ",pkg_version("GPArotation"),") [Computer software]. https://CRAN.R-project.org/package=GPArotation"),
  bernaards2005=function() "Bernaards, C. A., & Jennrich, R. I. (2005). Gradient projection algorithms and software for arbitrary rotation criteria in factor analysis. Educational and Psychological Measurement, 65(5), 676–696. https://doi.org/10.1177/0013164404272507",
  kaiser1974=function() "Kaiser, H. F. (1974). An index of factorial simplicity. Psychometrika, 39(1), 31–36. https://doi.org/10.1007/BF02291575",
  bartlett1950=function() "Bartlett, M. S. (1950). Tests of significance in factor analysis. British Journal of Statistical Psychology, 3(2), 77–85. https://doi.org/10.1111/j.2044-8317.1950.tb00285.x",
  horn1965=function() "Horn, J. L. (1965). A rationale and test for the number of factors in factor analysis. Psychometrika, 30(2), 179–185. https://doi.org/10.1007/BF02289447",
  glorfeld1995=function() "Glorfeld, L. W. (1995). An improvement on Horn’s parallel analysis methodology for selecting the correct number of factors to retain. Educational and Psychological Measurement, 55(3), 377–393. https://doi.org/10.1177/0013164495055003002",
  hu1999=function() "Hu, L., & Bentler, P. M. (1999). Cutoff criteria for fit indexes in covariance structure analysis: Conventional criteria versus new alternatives. Structural Equation Modeling, 6(1), 1–55. https://doi.org/10.1080/10705519909540118",
  brosseau2014=function() "Brosseau-Liard, P. E., & Savalei, V. (2014). Adjusting incremental fit indices for nonnormality. Multivariate Behavioral Research, 49(5), 460–470. https://doi.org/10.1080/00273171.2014.933697",
  savalei2018=function() "Savalei, V. (2018). On the computation of the RMSEA and CFI from the mean-and-variance corrected test statistic with nonnormal data in SEM. Multivariate Behavioral Research, 53(3), 419–429. https://doi.org/10.1080/00273171.2018.1455142",
  fornell1981=function() "Fornell, C., & Larcker, D. F. (1981). Evaluating structural equation models with unobservable variables and measurement error. Journal of Marketing Research, 18(1), 39–50. https://doi.org/10.1177/002224378101800104",
  henseler2015=function() "Henseler, J., Ringle, C. M., & Sarstedt, M. (2015). A new criterion for assessing discriminant validity in variance-based structural equation modeling. Journal of the Academy of Marketing Science, 43(1), 115–135. https://doi.org/10.1007/s11747-014-0403-8",
  gadermann2012=function() "Gadermann, A. M., Guhn, M., & Zumbo, B. D. (2012). Estimating ordinal reliability for Likert-type and ordinal item response data: A conceptual, empirical, and practical guide. Practical Assessment, Research, and Evaluation, 17, Article 3. https://doi.org/10.7275/n560-j767",
  green2009=function() "Green, S. B., & Yang, Y. (2009). Reliability of summed item scores using structural equation modeling: An alternative to coefficient alpha. Psychometrika, 74(1), 155–167. https://doi.org/10.1007/s11336-008-9099-3",
  mcdonald1999=function() "McDonald, R. P. (1999). Test theory: A unified treatment. Lawrence Erlbaum Associates.",
  kaiserrice1974=function() "Kaiser, H. F., & Rice, J. (1974). Little Jiffy, Mark IV. Educational and Psychological Measurement, 34(1), 111–117. https://doi.org/10.1177/001316447403400115",
  timmerman2011=function() "Timmerman, M. E., & Lorenzo-Seva, U. (2011). Dimensionality assessment of ordered polytomous items with parallel analysis. Psychological Methods, 16(2), 209–220. https://doi.org/10.1037/a0023353",
  howard2016=function() "Howard, M. C. (2016). A review of exploratory factor analysis decisions and overview of current practices: What we are doing and how can we improve? International Journal of Human-Computer Interaction, 32(1), 51–62. https://doi.org/10.1080/10447318.2015.1087664",
  costello2005=function() "Costello, A. B., & Osborne, J. W. (2005). Best practices in exploratory factor analysis: Four recommendations for getting the most from your analysis. Practical Assessment, Research, and Evaluation, 10(7), 1–9. https://doi.org/10.7275/jyj1-4868",
  maccallum1999=function() "MacCallum, R. C., Widaman, K. F., Zhang, S., & Hong, S. (1999). Sample size in factor analysis. Psychological Methods, 4(1), 84–99. https://doi.org/10.1037/1082-989X.4.1.84",
  velicer1998=function() "Velicer, W. F., & Fava, J. L. (1998). Effects of variable and subject sampling on factor pattern recovery. Psychological Methods, 3(2), 231–251. https://doi.org/10.1037/1082-989X.3.2.231",
  fabrigar1999=function() "Fabrigar, L. R., Wegener, D. T., MacCallum, R. C., & Strahan, E. J. (1999). Evaluating the use of exploratory factor analysis in psychological research. Psychological Methods, 4(3), 272–299. https://doi.org/10.1037/1082-989X.4.3.272",
  tabachnick2019=function() "Tabachnick, B. G., & Fidell, L. S. (2019). Using multivariate statistics (7th ed.). Pearson.",
  boateng2018=function() "Boateng, G. O., Neilands, T. B., Frongillo, E. A., Melgar-Quiñonez, H. R., & Young, S. L. (2018). Best practices for developing and validating scales for health, social, and behavioral research: A primer. Frontiers in Public Health, 6, Article 149. https://doi.org/10.3389/fpubh.2018.00149",
  ferketich1991=function() "Ferketich, S. (1991). Focus on psychometrics: Aspects of item analysis. Research in Nursing & Health, 14(2), 165–168. https://doi.org/10.1002/nur.4770140211",
  nunnally1994=function() "Nunnally, J. C., & Bernstein, I. H. (1994). Psychometric theory (3rd ed.). McGraw-Hill.",
  terwee2007=function() "Terwee, C. B., Bot, S. D. M., de Boer, M. R., van der Windt, D. A. W. M., Knol, D. L., Dekker, J., Bouter, L. M., & de Vet, H. C. W. (2007). Quality criteria were proposed for measurement properties of health status questionnaires. Journal of Clinical Epidemiology, 60(1), 34–42. https://doi.org/10.1016/j.jclinepi.2006.03.012",
  mchorney1995=function() "McHorney, C. A., & Tarlov, A. R. (1995). Individual-patient monitoring in clinical practice: Are available health status surveys adequate? Quality of Life Research, 4(4), 293–307. https://doi.org/10.1007/BF01593882",
  marsh2004=function() "Marsh, H. W., Hau, K.-T., & Wen, Z. (2004). In search of golden rules: Comment on hypothesis-testing approaches to setting cutoff values for fit indexes and dangers in overgeneralizing Hu and Bentler's (1999) findings. Structural Equation Modeling, 11(3), 320–341. https://doi.org/10.1207/s15328007sem1103_2",
  xia2019=function() "Xia, Y., & Yang, Y. (2019). RMSEA, CFI, and TLI in structural equation modeling with ordered categorical data: The story they tell depends on the estimation methods. Behavior Research Methods, 51(1), 409–428. https://doi.org/10.3758/s13428-018-1055-2",
  maccallum1996=function() "MacCallum, R. C., Browne, M. W., & Sugawara, H. M. (1996). Power analysis and determination of sample size for covariance structure modeling. Psychological Methods, 1(2), 130–149. https://doi.org/10.1037/1082-989X.1.2.130",
  maccallum1992=function() "MacCallum, R. C., Roznowski, M., & Necowitz, L. B. (1992). Model modifications in covariance structure analysis: The problem of capitalization on chance. Psychological Bulletin, 111(3), 490–504. https://doi.org/10.1037/0033-2909.111.3.490",
  saris2009=function() "Saris, W. E., Satorra, A., & van der Veld, W. M. (2009). Testing structural equation models or detection of misspecifications? Structural Equation Modeling, 16(4), 561–582. https://doi.org/10.1080/10705510903203433",
  kolenikov2012=function() "Kolenikov, S., & Bollen, K. A. (2012). Testing negative error variances: Is a Heywood case a symptom of misspecification? Sociological Methods & Research, 41(1), 124–167. https://doi.org/10.1177/0049124112442138",
  brown2015=function() "Brown, T. A. (2015). Confirmatory factor analysis for applied research (2nd ed.). Guilford Press.",
  cronbach1951=function() "Cronbach, L. J. (1951). Coefficient alpha and the internal structure of tests. Psychometrika, 16(3), 297–334. https://doi.org/10.1007/BF02310555",
  streiner2003=function() "Streiner, D. L. (2003). Starting at the beginning: An introduction to coefficient alpha and internal consistency. Journal of Personality Assessment, 80(1), 99–103. https://doi.org/10.1207/S15327752JPA8001_18",
  dunn2014=function() "Dunn, T. J., Baguley, T., & Brunsden, V. (2014). From alpha to omega: A practical solution to the pervasive problem of internal consistency estimation. British Journal of Psychology, 105(3), 399–412. https://doi.org/10.1111/bjop.12046",
  flora2020=function() "Flora, D. B. (2020). Your coefficient alpha is probably wrong, but which coefficient omega is right? A tutorial on using R to obtain better reliability estimates. Advances in Methods and Practices in Psychological Science, 3(4), 484–501. https://doi.org/10.1177/2515245920951747",
  zumbo2007=function() "Zumbo, B. D., Gadermann, A. M., & Zeisser, C. (2007). Ordinal versions of coefficients alpha and theta for Likert rating scales. Journal of Modern Applied Statistical Methods, 6(1), 21–29. https://doi.org/10.22237/jmasm/1177992180",
  chalmers2018=function() "Chalmers, R. P. (2018). On misconceptions and the limited usefulness of ordinal alpha. Educational and Psychological Measurement, 78(6), 1056–1071. https://doi.org/10.1177/0013164417727036",
  marsh2014=function() "Marsh, H. W., Morin, A. J. S., Parker, P. D., & Kaur, G. (2014). Exploratory structural equation modeling: An integration of the best features of exploratory and confirmatory factor analysis. Annual Review of Clinical Psychology, 10, 85–110. https://doi.org/10.1146/annurev-clinpsy-032813-153700",
  # dev.352: references used by the Manual-mode report (DOIs checked against Crossref).
  spearman1910=function() "Spearman, C. (1910). Correlation calculated from faulty data. British Journal of Psychology, 3(3), 271–295. https://doi.org/10.1111/j.2044-8295.1910.tb00206.x",
  brown1910=function() "Brown, W. (1910). Some experimental results in the correlation of mental abilities. British Journal of Psychology, 3(3), 296–322. https://doi.org/10.1111/j.2044-8295.1910.tb00207.x",
  jacobson1991=function() "Jacobson, N. S., & Truax, P. (1991). Clinical significance: A statistical approach to defining meaningful change in psychotherapy research. Journal of Consulting and Clinical Psychology, 59(1), 12–19. https://doi.org/10.1037/0022-006X.59.1.12",
  guyatt1987=function() "Guyatt, G., Walter, S., & Norman, G. (1987). Measuring change over time: Assessing the usefulness of evaluative instruments. Journal of Chronic Diseases, 40(2), 171–178. https://doi.org/10.1016/0021-9681(87)90069-5",
  browne2001=function() "Browne, M. W. (2001). An overview of analytic rotation in exploratory factor analysis. Multivariate Behavioral Research, 36(1), 111–150. https://doi.org/10.1207/S15327906MBR3601_05",
  carroll1953=function() "Carroll, J. B. (1953). An analytical solution for approximating simple structure in factor analysis. Psychometrika, 18(1), 23–38. https://doi.org/10.1007/BF02289025",
  kaiser1958=function() "Kaiser, H. F. (1958). The varimax criterion for analytic rotation in factor analysis. Psychometrika, 23(3), 187–200. https://doi.org/10.1007/BF02289233",
  hendrickson1964=function() "Hendrickson, A. E., & White, P. O. (1964). Promax: A quick method for rotation to oblique simple structure. British Journal of Statistical Psychology, 17(1), 65–70. https://doi.org/10.1111/j.2044-8317.1964.tb00244.x",
  velicer1976=function() "Velicer, W. F. (1976). Determining the number of components from the matrix of partial correlations. Psychometrika, 41(3), 321–327. https://doi.org/10.1007/BF02293557",
  wu2016=function() "Wu, H., & Estabrook, R. (2016). Identification of confirmatory factor analysis models of different levels of invariance for ordered categorical outcomes. Psychometrika, 81(4), 1014–1045. https://doi.org/10.1007/s11336-016-9506-0",
  mcgraw1996=function() "McGraw, K. O., & Wong, S. P. (1996). Forming inferences about some intraclass correlation coefficients. Psychological Methods, 1(1), 30–46. https://doi.org/10.1037/1082-989X.1.1.30",
  bland1986=function() "Bland, J. M., & Altman, D. G. (1986). Statistical methods for assessing agreement between two methods of clinical measurement. The Lancet, 327(8476), 307–310. https://doi.org/10.1016/S0140-6736(86)90837-8",
  youden1950=function() "Youden, W. J. (1950). Index for rating diagnostic tests. Cancer, 3(1), 32–35. https://doi.org/10.1002/1097-0142(1950)3:1<32::AID-CNCR2820030106>3.0.CO;2-3",
  hanley1982=function() "Hanley, J. A., & McNeil, B. J. (1982). The meaning and use of the area under a receiver operating characteristic (ROC) curve. Radiology, 143(1), 29–36. https://doi.org/10.1148/radiology.143.1.7063747",
  benjamini1995=function() "Benjamini, Y., & Hochberg, Y. (1995). Controlling the false discovery rate: A practical and powerful approach to multiple testing. Journal of the Royal Statistical Society: Series B (Methodological), 57(1), 289–300. https://doi.org/10.1111/j.2517-6161.1995.tb02031.x",
  holm1979=function() "Holm, S. (1979). A simple sequentially rejective multiple test procedure. Scandinavian Journal of Statistics, 6(2), 65–70.",
  cohen1960=function() "Cohen, J. (1960). A coefficient of agreement for nominal scales. Educational and Psychological Measurement, 20(1), 37–46. https://doi.org/10.1177/001316446002000104",
  cureton1956=function() "Cureton, E. E. (1956). Rank-biserial correlation. Psychometrika, 21(3), 287–290. https://doi.org/10.1007/BF02289138",
  asparouhov2009=function() "Asparouhov, T., & Muthén, B. (2009). Exploratory structural equation modeling. Structural Equation Modeling, 16(3), 397–438. https://doi.org/10.1080/10705510903008204")

# dev.354: Learning Lab hand-in (practice bar "Hand in"): the student's answers to
# each step, which answers QVal checked and the hints used. No answer key.
if(identical(scalar(rpt$kind),"learning_lab_handin")){
  doc<-officer::body_add_fpar(doc,officer::fpar(officer::ftext(scalar(rpt$title,"Learning Lab hand-in"),tx(16,bold=TRUE)),fp_p=officer::fp_par(text.align="left",line_spacing=1.2,padding.bottom=2)),style="Normal")
  doc<-officer::body_add_fpar(doc,officer::fpar(officer::ftext(paste0("Generated by ",scalar(rpt$metadata$app_version,"QVal Desktop")," on ",report_date),tx(11,italic=TRUE,color="#333333")),fp_p=officer::fp_par(padding.bottom=10)),style="Normal")
  for(z in vec(rpt$intro)) doc<-para(doc,z,p_left)
  for(st in rpt$steps){
    doc<-heading(doc,scalar(st$heading,"Step"),2)
    doc<-para(doc,scalar(st$task),p_left,tx(11,italic=TRUE))
    for(z in vec(st$lines)) doc<-para(doc,z,p_left)
  }
  tryCatch(print(doc,target=out),error=function(e)fail(paste("Word export failed:",conditionMessage(e))))
  write_result(list(status="EXPORTED",format="docx",output_path=out))
  quit(save="no",status=0)
}

# ---------------------------------------------------------------- document
doc<-officer::body_add_fpar(doc,officer::fpar(officer::ftext(scalar(rpt$title,"QVal validation report"),tx(16,bold=TRUE)),fp_p=officer::fp_par(text.align="left",line_spacing=1.2,padding.bottom=2)),style="Normal")
sub<-c(if(nzchar(study)) study, paste0("Generated by ",scalar(rpt$metadata$app_version,"QVal Desktop")," on ",report_date))
doc<-officer::body_add_fpar(doc,officer::fpar(officer::ftext(paste(sub,collapse="  ·  "),tx(11,italic=TRUE,color="#333333")),fp_p=officer::fp_par(padding.bottom=10)),style="Normal")

doc<-heading(doc,"Methods"); doc<-heading(doc,scalar(rpt$methods_heading,"Statistical analysis"),2)
for(z in vec(rpt$methods)) doc<-para(doc,fill_years(z))
doc<-heading(doc,"Results")
for(z in vec(rpt$results)) doc<-para(doc,fill_years(z))
for(tab in rpt$main_tables) doc<-add_table(doc,tab)
if(length(rpt$posthoc_tables)){
  # Keep the section heading on the same page as its first table.
  doc<-set_orient(doc,if(isTRUE(rpt$posthoc_tables[[1]]$landscape)) "landscape" else "portrait")
  doc<-heading(doc,"Post-hoc structural revision")
  doc<-para(doc,"The tables in this section describe a researcher-specified revision of the Original CFA estimated in the same sample. They are exploratory evidence and do not replace the Original CFA as confirmation.")
  for(tab in rpt$posthoc_tables) doc<-add_table(doc,tab)
}
if(!is.null(rpt$decisions_table)){ doc<-set_orient(doc,"portrait"); doc<-heading(doc,"Researcher decisions"); doc<-add_table(doc,rpt$decisions_table) }

if(length(rpt$supplementary_tables)){
  doc<-set_orient(doc,"portrait")
  doc<-officer::body_add_break(doc)
  doc<-heading(doc,"Supplementary tables")
  for(tab in rpt$supplementary_tables) doc<-add_table(doc,tab,supp=TRUE)
}

doc<-set_orient(doc,"portrait")
doc<-heading(doc,"Reproducibility information")
md<-rpt$metadata
kv<-list(
  c("Software",scalar(md$app_version,"QVal Desktop")),
  c("Statistical engine",scalar(md$engine_version)),
  c("Report date",report_date),
  c("Study",study),
  c("Data file",scalar(md$data_file)),
  c("Workflow",scalar(md$scenario)),
  c("Sample plan",gsub("_"," ",scalar(md$sample_plan))),
  c("Random seed (sample split)",scalar(md$random_seed)),
  c("EFA n",scalar(md$efa_n)),
  c("CFA n (reserved / analyzed)",if(nzchar(scalar(md$cfa_reserved_n))||nzchar(scalar(md$cfa_analysis_n))) paste0(scalar(md$cfa_reserved_n,"—")," / ",scalar(md$cfa_analysis_n,"—")) else ""),
  c("Parallel analysis",if(nzchar(scalar(md$pa_iterations))) paste0(scalar(md$pa_iterations)," simulated datasets; seed ",scalar(md$pa_seed,"—")) else ""),
  c("CFA estimator / χ² test / fit indices",if(nzchar(scalar(md$cfa_estimator))) paste(scalar(md$cfa_estimator),scalar(md$cfa_test,"—"),scalar(md$cfa_fit_indices,"—"),sep=" / ") else ""),
  c("CFA status",gsub("_"," ",scalar(md$cfa_status))),
  c("Structural basis after post-hoc",gsub("_"," ",scalar(md$structural_basis))),
  c("QVal analysis status",gsub("_"," ",scalar(md$analysis_status))),
  c("R",paste0(R.version$major,".",R.version$minor)),
  c("R packages",paste(vapply(c("lavaan","psych","semTools","GPArotation","officer","flextable"),function(p)paste(p,pkg_version(p)),character(1)),collapse="; ")))
# dev.352: the Manual-mode report adds its own label/value rows (analysis, settings, seeds).
for(z in rpt$reproducibility){zz<-vec(z); if(length(zz)>=2L) kv[[length(kv)+1L]]<-c(zz[[1]],zz[[2]])}
kv<-Filter(function(x) nzchar(x[[2]]),kv)
rd<-data.frame(Item=vapply(kv,`[[`,character(1),1),Value=vapply(kv,`[[`,character(1),2),stringsAsFactors=FALSE)
ft<-flextable::flextable(rd); ft<-flextable::delete_part(ft,part="header")
ft<-flextable::font(ft,fontname=FONT,part="all"); ft<-flextable::fontsize(ft,size=9.5,part="all")
ft<-flextable::bold(ft,j=1); ft<-flextable::border_remove(ft)
ft<-flextable::padding(ft,padding.top=1,padding.bottom=1,padding.left=2,padding.right=6,part="all")
ft<-flextable::width(ft,j=1:2,width=c(2.3,page_w[["portrait"]]-2.3)); ft<-flextable::set_table_properties(ft,layout="fixed",width=0)
doc<-flextable::body_add_flextable(doc,ft,align="left")

refs<-unique(c("qvaldesktop",vec(rpt$references)))
refs<-refs[refs %in% names(REFS)]
if(length(refs)){
  doc<-heading(doc,"References")
  txts<-vapply(refs,function(k) REFS[[k]](),character(1))
  for(z in sort(txts)) doc<-para(doc,z,p_ref,tx(10))
}

tryCatch(print(doc,target=out),error=function(e)fail(paste("Word export failed:",conditionMessage(e))))
write_result(list(status="EXPORTED",format="docx",output_path=out))
