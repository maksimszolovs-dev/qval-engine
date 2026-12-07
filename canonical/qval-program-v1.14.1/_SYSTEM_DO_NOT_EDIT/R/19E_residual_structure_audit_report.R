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


# ==============================================================================
# QuestionnaireValidator v1.14.0
# Residual Structure Audit reporting
# ==============================================================================

qv_write_residual_structure_audit_report <- function(input_file) {
  if(!qv_is_revised_posthoc()) return(NULL)
  outdir <- qv_output_dir(input_file); dir.create(outdir,showWarnings=FALSE,recursive=TRUE)
  figdir <- file.path(outdir,'Figures'); dir.create(figdir,showWarnings=FALSE,recursive=TRUE)
  xlsx <- file.path(outdir,'07C_Residual_Structure_Audit.xlsx')
  wb <- openxlsx::createWorkbook(creator='QuestionnaireValidator',title='Residual Structure Audit')
  sm <- QV$residual_audit_summary; if(is.null(sm)||!is.data.frame(sm)||!nrow(sm)) sm<-data.frame(Message='Residual structure audit unavailable.')
  qv_add_styled_sheet(wb,'01_Summary',sm,'#355C7D')
  cl <- QV$residual_audit_clusters; if(is.null(cl)||!is.data.frame(cl)||!nrow(cl)) cl<-data.frame(Message='No strong residual cluster was detected at |r| >= .15.')
  qv_add_styled_sheet(wb,'02_Residual_Clusters',cl,'#6C5B7B')
  ib <- QV$residual_audit_item_burden; if(is.null(ib)||!is.data.frame(ib)||!nrow(ib)) ib<-data.frame(Message='Item residual burden unavailable.')
  qv_add_styled_sheet(wb,'03_Item_Residual_Burden',ib,'#2A6F97')
  pr <- QV$residual_audit_pairs; if(is.null(pr)||!is.data.frame(pr)||!nrow(pr)) pr<-data.frame(Message='Residual-pair diagnostics unavailable.')
  qv_add_styled_sheet(wb,'04_All_Residual_Pairs',pr,'#777777')
  mat <- QV$cfa_residual_matrix
  if(!is.null(mat)&&length(mat)) {
    md <- data.frame(Item=rownames(mat),as.data.frame(mat,check.names=FALSE),check.names=FALSE)
    qv_add_styled_sheet(wb,'05_Residual_Matrix',md,'#3A7D44')
  }
  notes <- data.frame(Topic=c('Purpose','Thresholds','Clusters','Interpretation','Safeguard'),Guidance=c(
    'The audit asks whether CFA residual misfit is concentrated in a few item clusters or spread broadly across the measurement model.',
    '|standardized residual r| >= .10 is used as a review signal and >= .15 as a stronger edge for descriptive cluster detection. These are teaching-oriented diagnostics, not universal cut-offs.',
    'Clusters are connected components of stronger residual edges. A cluster can reflect redundant wording/content, a shared stem, a method effect, a narrow subfacet, or broader factor misspecification.',
    'LOCALIZED, MIXED and WIDESPREAD are descriptive pattern labels intended to guide the next scientific review step; they do not automatically modify the CFA.',
    'QVal does not add residual covariances, cross-loadings, method factors or subfactors automatically from this audit.'),stringsAsFactors=FALSE)
  qv_add_styled_sheet(wb,'06_Interpretation_Notes',notes,'#B26A00')
  openxlsx::saveWorkbook(wb,xlsx,overwrite=TRUE)

  # Heatmap ordered by current primary factor, then item identifier.
  fig <- NULL
  if(!is.null(mat)&&length(mat)&&nrow(mat)>=2L) {
    its <- rownames(mat)
    fac <- vapply(its,qv_residual_audit_primary_factor,character(1))
    ord <- order(fac, suppressWarnings(as.integer(gsub('[^0-9]','',its))), its, na.last=TRUE)
    its <- its[ord]; mm <- mat[its,its,drop=FALSE]
    dd <- expand.grid(Item_1=its,Item_2=its,stringsAsFactors=FALSE)
    dd$Residual <- as.vector(mm)
    dd$Item_1 <- factor(dd$Item_1,levels=its)
    dd$Item_2 <- factor(dd$Item_2,levels=rev(its))
    lim <- max(abs(dd$Residual),na.rm=TRUE); if(!is.finite(lim)||lim<.10) lim<-.10
    p <- ggplot2::ggplot(dd,ggplot2::aes(x=Item_1,y=Item_2,fill=Residual))+
      ggplot2::geom_tile()+
      ggplot2::scale_fill_gradient2(low='#4F6D7A',mid='white',high='#A65A4A',midpoint=0,limits=c(-lim,lim),name='Std. residual')+
      ggplot2::coord_fixed()+
      ggplot2::labs(title='CFA standardized residual-correlation heatmap',subtitle=paste0('Active post-hoc candidate | ',QV$residual_audit_status),x=NULL,y=NULL)+
      ggplot2::theme_minimal(base_size=9)+
      ggplot2::theme(panel.grid=ggplot2::element_blank(),axis.text.x=ggplot2::element_text(angle=90,vjust=.5,hjust=1,size=6),axis.text.y=ggplot2::element_text(size=6),plot.title=ggplot2::element_text(face='bold'))
    fig <- file.path(figdir,'Figure_22A_CFA_Residual_Structure_Heatmap.png')
    ggplot2::ggsave(fig,p,width=10,height=9,dpi=320,bg='white')
  }
  QV$residual_audit_heatmap_file <- fig
  c(xlsx,fig)
}
