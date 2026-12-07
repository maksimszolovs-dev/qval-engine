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
fill_years<-function(x){hits<-regmatches(x,gregexpr("\\{year:[A-Za-z0-9.]+\\}",x))[[1]]; for(h in unique(hits)){p<-sub("^\\{year:([A-Za-z0-9.]+)\\}$","\\1",h); x<-gsub(h,pkg_year(p),x,fixed=TRUE)}; x}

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
  doc}

REFS<-list(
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
  asparouhov2009=function() "Asparouhov, T., & Muthén, B. (2009). Exploratory structural equation modeling. Structural Equation Modeling, 16(3), 397–438. https://doi.org/10.1080/10705510903008204")

# ---------------------------------------------------------------- document
doc<-officer::body_add_fpar(doc,officer::fpar(officer::ftext(scalar(rpt$title,"QVal validation report"),tx(16,bold=TRUE)),fp_p=officer::fp_par(text.align="left",line_spacing=1.2,padding.bottom=2)),style="Normal")
sub<-c(if(nzchar(study)) study, paste0("Generated by ",scalar(rpt$metadata$app_version,"QVal Desktop")," on ",report_date))
doc<-officer::body_add_fpar(doc,officer::fpar(officer::ftext(paste(sub,collapse="  ·  "),tx(11,italic=TRUE,color="#333333")),fp_p=officer::fp_par(padding.bottom=10)),style="Normal")

doc<-heading(doc,"Methods"); doc<-heading(doc,"Statistical analysis",2)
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
kv<-Filter(function(x) nzchar(x[[2]]),kv)
rd<-data.frame(Item=vapply(kv,`[[`,character(1),1),Value=vapply(kv,`[[`,character(1),2),stringsAsFactors=FALSE)
ft<-flextable::flextable(rd); ft<-flextable::delete_part(ft,part="header")
ft<-flextable::font(ft,fontname=FONT,part="all"); ft<-flextable::fontsize(ft,size=9.5,part="all")
ft<-flextable::bold(ft,j=1); ft<-flextable::border_remove(ft)
ft<-flextable::padding(ft,padding.top=1,padding.bottom=1,padding.left=2,padding.right=6,part="all")
ft<-flextable::width(ft,j=1:2,width=c(2.3,page_w[["portrait"]]-2.3)); ft<-flextable::set_table_properties(ft,layout="fixed",width=0)
doc<-flextable::body_add_flextable(doc,ft,align="left")

refs<-unique(vec(rpt$references))
refs<-refs[refs %in% names(REFS)]
if(length(refs)){
  doc<-heading(doc,"References")
  txts<-vapply(refs,function(k) REFS[[k]](),character(1))
  for(z in sort(txts)) doc<-para(doc,z,p_ref,tx(10))
}

tryCatch(print(doc,target=out),error=function(e)fail(paste("Word export failed:",conditionMessage(e))))
write_result(list(status="EXPORTED",format="docx",output_path=out))
