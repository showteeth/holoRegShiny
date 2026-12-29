# Upload file size limit: 100GB
options(shiny.maxRequestSize = 100 * 1024 ^ 3)
# Time out for downloading
options(timeout = 36000000)
options(lifecycle_verbosity = "quiet")

library(shiny)
library(shinyBS)
library(shinydashboard)
library(waiter)
library(shinybusy)
library(DT)
library(tidyverse)
library(plotly)

# add help doc
add_help <- function(id, color="#00c0ef", size="medium", style=""){
  out <- paste0("<i class='fa fa-question-circle'
                style = 'color:",color,";
                font-size:",size,";
                font-family:\"Font Awesome 5 Free\";",style,"'
                id='",id,"'></i>")

  HTML(out)
}

server = shiny::shinyServer(function(input, output, session) {
  waiter_hide()
  ###################################   Setting   ###################################
  # data and scripts folder
  volumes <- c(Home = getwd(),Local = fs::path_home(),
               example = file.path(getwd(),"examples"),
               scripts=file.path(getwd(),"scripts"))
  # software folder
  homer_path = '/opt/homer/bin/findMotifsGenome.pl'
  bedtools_path = '/opt/bedtools'
  perl_lib_path = '/usr/local/share/perl/5.38.2'
  memechip_path = '/opt/meme-5.5.9/meme/bin/meme-chip'
  tomtom_path = '/opt/meme-5.5.9/meme/bin/tomtom'
  mspc_path = '/opt/mspc/mspc'
  bart2_path = '/opt/bart2/bin/bart2'
  java_path = '/opt/jre1.8.0_77/bin/java'
  beta_path = '/usr/local/bin/beta'
  # source
  invisible(lapply(
    list.files(volumes['scripts'], pattern = "\\.R$", full.names = TRUE),
    source
  ))

  # store variables
  rv <- reactiveValues()
  ###################################   Prepare   ###################################
  observeEvent(input$prepare,{
    show_modal_spinner(spin = "trinity-rings",
                       text = HTML("<span style='font-size:125%; font-family: sans-serif;'><br>Prepare genome and annotations in progress ...<br>This might take a while.<br>Please wait a minute.</span>"))
    if(isTruthy(input$prepare_orgdb)){prepare_orgdb = input$prepare_orgdb} else{prepare_orgdb = NULL}
    if(isTruthy(input$prepare_orgdb_tax)){prepare_orgdb_tax = input$prepare_orgdb_tax} else{prepare_orgdb_tax = NULL}
    if(isTruthy(input$prepare_orgdb_species)){prepare_orgdb_species = input$prepare_orgdb_species} else{prepare_orgdb_species = NULL}
    if(isTruthy(input$prepare_txdb)){prepare_txdb = input$prepare_txdb} else{prepare_txdb = NULL}
    if(isTruthy(input$prepare_genome)){prepare_genome = input$prepare_genome} else{prepare_genome = NULL}
    out_folder = file.path(tempdir(), paste("Prepare", as.numeric(Sys.time()), sep = "_"))
    rv$org.list = tryCatch({
      PrepareOrgAnno(organism.code = input$prepare_organism, ah.orgdb.df = NULL,
                     org.db = prepare_orgdb, emapper.out = input$prepare_orgdb_manual$datapath, gene.map = input$prepare_orgdb_gm$datapath,
                     tax.id = prepare_orgdb_tax, species = prepare_orgdb_species, out.folder = out_folder,
                     ah.txdb.df = NULL, gtf.file = input$prepare_txdb_manual$datapath, txdb = prepare_txdb,
                     bsgenome.df = NULL, bsgenome = prepare_genome, fa.file = input$prepare_genome_manual$datapath)
    },
    error = function(e) {
      showNotification(paste0('There was an error when preparing genome and annotations: ', e), type = "error", duration = NULL)
      return(NULL)
    })
    # output
    output$orgdb_out <- renderPrint({
      rv$org.list$OrgDB
    })
    output$txdb_out <- renderPrint({
      rv$org.list$TxDb
    })
    output$genome_out <- renderPrint({
      rv$org.list$BSgenome
    })
    output$oc_out <- renderPrint({
      rv$org.list$Code
    })

    # update selection
    if(!is.null(rv$org.list$OrgDB)){
      updateSelectInput(session, "pca_loading_gene_type", choices=AnnotationDbi::columns(rv$org.list$OrgDB))
      updateSelectInput(session, "dea_gene_type", choices=AnnotationDbi::columns(rv$org.list$OrgDB))
      updateSelectInput(session, "dea_target_gene_type", choices=AnnotationDbi::columns(rv$org.list$OrgDB))
      updateSelectInput(session, "fea_kegg_gene_type", choices=AnnotationDbi::columns(rv$org.list$OrgDB))
      updateSelectInput(session, "utils_convert_gene_type", choices=AnnotationDbi::columns(rv$org.list$OrgDB))
      updateSelectInput(session, "utils_target_gene_type", choices=AnnotationDbi::columns(rv$org.list$OrgDB))
      updateSelectInput(session, "rna_tg_go_gene_type", choices=AnnotationDbi::columns(rv$org.list$OrgDB))
      updateSelectInput(session, "wgcna_go_gene_type", choices=AnnotationDbi::columns(rv$org.list$OrgDB))
      updateSelectInput(session, "infer_inte_go_gene_type", choices=AnnotationDbi::columns(rv$org.list$OrgDB))
      updateSelectInput(session, "tf_inte_go_gene_type", choices=AnnotationDbi::columns(rv$org.list$OrgDB))
    }

    remove_modal_spinner()
  })
  ###################################   Data   ###################################
  ###################################    * Pre-fill condition    ###################################
  # sample count data
  SampleCountInfo = reactive({
    if(input$data_source == "Upload"){
      if (isTruthy(input$count_matrix_input)) {
        count_data = read.table(input$count_matrix_input$datapath,header = T,sep = "\t", check.names = FALSE)
        # modify sample name
        colnames(count_data) = make.names(colnames(count_data))
      }else{
        if(input$data_type == 'Peak'){
          if(input$peak_load_data == TRUE){
            count_file = file.path(volumes["example"],"atac_rawCount_noAnno.txt")
            count_data = read.table(count_file,header = T,sep = "\t", check.names = FALSE)
            # modify sample name
            colnames(count_data) = make.names(colnames(count_data))
          }else{
            showNotification("Please use the example data or upload the count matrix file!", type = "error", duration = NULL)
            count_data = data.frame()
          }
        }else{
          if(input$load_data == TRUE){
            count_file = file.path(volumes["example"],"debchip_count.txt")
            count_data = read.table(count_file,header = T,sep = "\t", check.names = FALSE)
            # modify sample name
            colnames(count_data) = make.names(colnames(count_data))
          }else{
            showNotification("Please use the example data or upload the count matrix file!", type = "error", duration = NULL)
            count_data = data.frame()
          }
        }
      }
    }else if(input$data_source == "GEO"){
      if(isTruthy(input$data_geo_platform)){data_geo_platform = input$data_geo_platform} else{data_geo_platform = NULL}
      if(isTruthy(input$data_geo_supp_fr)){data_geo_supp_fr = input$data_geo_supp_fr} else{data_geo_supp_fr = NULL}
      if(isTruthy(input$data_geo_supp_ec)){data_geo_supp_ec = as.vector(sapply(strsplit(input$data_geo_supp_ec, ",")[[1]], function(x) {trimws(x)}))} else{data_geo_supp_ec = ""}

      if(input$data_type == 'Peak'){
        count_data = ParseGEOPeak(acce = trimws(input$data_geo_acce), timeout = 3600000, supp.idx = input$data_geo_supp_index,
                                  file.regex = data_geo_supp_fr, data.type = "count", extra.cols = data_geo_supp_ec, load2dds = FALSE)
      }else{
        # prepare download supp tag
        if(input$data_geo_down_supp == "true"){
          down_supp_tag = TRUE
        }else if(input$data_geo_down_supp == "false"){
          down_supp_tag = FALSE
        }
        count_data = ParseGEORNA(acce = trimws(input$data_geo_acce), platform = trimws(data_geo_platform), down.supp = down_supp_tag, supp.idx = input$data_geo_supp_index,
                                 timeout = 3600000, file.regex = data_geo_supp_fr, extra.cols = data_geo_supp_ec, count.col = input$data_geo_supp_cc, load2dds = FALSE)
      }
      # modify sample name
      colnames(count_data) = make.names(colnames(count_data))
    }
    # peak annotation
    if(input$data_type == 'Peak'){
      if (!isTruthy(rv$org.list$TxDb)) {
        showNotification("Please prepare genome and annotations (Configuration) first, require TxDb!", type = "error", duration = NULL)
      }
      count_data_final = tryCatch({
        cnt_dds = PreparePeakMatrix(pm.obj = count_data, org.anno.list = rv$org.list, meta.data = NULL, group.key = NULL,
                                    up.dist = input$cnt_up_dist, down.dist = input$cnt_down_dist,
                                    peak.seqstyle = input$cnt_seq_type, txdb.seqstyle = input$cnt_txdb_seqtype)
        DESeq2::counts(cnt_dds, normalized = FALSE)
      },
      error = function(e) {
        showNotification(paste0('There was an error in annotating peaks: ', e), type = "error", duration = NULL)
        return(NULL)
      })
    }else{
      count_data_final = count_data
    }
    output <- list(count_data=count_data_final)
  })
  # sample metadata
  sampleMetaInfo=reactive({
    if (isTruthy(input$sample_meta_input)) {
      meta_data = read.table(input$sample_meta_input$datapath,header = T,sep = "\t", check.names = FALSE)
      # modify sample name
      rownames(meta_data) = make.names(rownames(meta_data))
      colnames(meta_data) = make.names(colnames(meta_data))
    }else{
      if(input$data_source == "Upload"){
        if(input$data_type == 'Peak'){
          if(input$peak_load_data == TRUE){
            meta_file = file.path(volumes["example"],"atac_meta.txt")
            meta_data = read.table(meta_file,header = T,sep = "\t", check.names = FALSE)
            # modify sample name
            rownames(meta_data) = make.names(rownames(meta_data))
            colnames(meta_data) = make.names(colnames(meta_data))
          }else{
            showNotification("Please use the example data or upload the sample metadata file!", type = "error", duration = NULL)
            meta_data = data.frame()
          }
        }else{
          if(input$load_data == TRUE){
            meta_file=file.path(volumes["example"],"debchip_meta.txt")
            meta_data=read.table(meta_file,header = T,sep = "\t", check.names = FALSE)
            # modify sample name
            rownames(meta_data) = make.names(rownames(meta_data))
            colnames(meta_data) = make.names(colnames(meta_data))
          }else{
            showNotification("Please use the example data or upload the sample metadata file!", type = "error", duration = NULL)
            meta_data = data.frame()
          }
        }
      }else{
        if(input$peak_load_data == TRUE || input$load_data == TRUE){
          meta_file=file.path(volumes["example"],"debchip_GEO_meta.txt")
          meta_data=read.table(meta_file,header = T,sep = "\t", check.names = FALSE)
          # modify sample name
          rownames(meta_data) = make.names(rownames(meta_data))
          colnames(meta_data) = make.names(colnames(meta_data))
        }else{
          showNotification("Please use the example data or upload the sample metadata file!", type = "error", duration = NULL)
          meta_data = data.frame()
        }
      }
    }
    output <- list(meta_data=meta_data)
  })
  sampleDataInfo=reactive({
    count_data = SampleCountInfo()$count_data
    meta_data = sampleMetaInfo()$meta_data
    output <- list(count_data=count_data,
                   meta_data=meta_data)
  })
  observe({
    updateSelectInput(session, "sample_group_key", choices=colnames(sampleMetaInfo()$meta_data))
    updateSelectInput(session, "qc_group_by", choices=colnames(sampleMetaInfo()$meta_data))
    updateSelectInput(session, "qc_batch", choices=colnames(sampleMetaInfo()$meta_data))
    updateSelectInput(session, "pca_remove_sample", choices=rownames(sampleMetaInfo()$meta_data))
    updateSelectInput(session, "pca_group_by", choices=colnames(sampleMetaInfo()$meta_data))
    updateSelectInput(session, "pca_3d_group_by", choices=colnames(sampleMetaInfo()$meta_data))
  })

  ###################################    * Upload count matrix    ###################################
  observeEvent(input$upload_data,{
    show_modal_spinner(spin = "trinity-rings",
                       text = HTML("<span style='font-size:125%; font-family: sans-serif;'><br>Load data in progress ...<br>This might take a while.<br>Please wait a minute.</span>"))
    rv$upload_data_res = tryCatch({
      SampleCountInfo()
    },
    error = function(e) {
      showNotification(paste0('There was an error in loading data: ', e), type = "error", duration = NULL)
      return(NULL)
    })
    # output count matrix
    output$data_count_matrix <- DT::renderDataTable({
      withProgress(message = 'Loading in progress',
                   detail = 'This may take a while...', value = 1, {
                     DT::datatable(rv$upload_data_res$count_data,extensions = 'Buttons',
                                   options = list(
                                     pageLength = 10,
                                     lengthMenu = c(10, 20, 100),
                                     scrollX = FALSE,
                                     dom = 'lfrtipB',
                                     buttons = c('copy', 'csv', 'excel')
                                   ))})
    })

    remove_modal_spinner()
  })
  ###################################    * GEO count matrix    ###################################
  observeEvent(input$data_geo_run,{
    show_modal_spinner(spin = "trinity-rings",
                       text = HTML("<span style='font-size:125%; font-family: sans-serif;'><br>Download GEO data in progress ...<br>This might take a while.<br>Please wait a minute.</span>"))
    # check inputs
    if(!isTruthy(input$data_geo_acce)){
      showNotification("Please provide the GEO accession!", type = "error", duration = NULL)
    }
    # count mat
    rv$geo_res = tryCatch({
      SampleCountInfo()
    },
    error = function(e) {
      showNotification(paste0('There was an error in parsing GEO data: ', e), type = "error", duration = NULL)
      return(NULL)
    })
    # sample metadata
    Sys.setenv("VROOM_CONNECTION_SIZE" = 131072 * 600)
    if(isTruthy(input$data_geo_platform)){data_geo_platform = input$data_geo_platform} else{data_geo_platform = NULL}
    rv$geo_meta = tryCatch({
      ExtractGEOMeta(acce = trimws(input$data_geo_acce), platform = data_geo_platform)
    },
    error = function(e) {
      showNotification(paste0('There was an error in parsing GEO metadata: ', e), type = "error", duration = NULL)
      return(NULL)
    })
    # output count matrix
    output$data_geo_matrix <- DT::renderDataTable({
      withProgress(message = 'Loading in progress',
                   detail = 'This may take a while...', value = 1, {
                     DT::datatable(rv$geo_res$count_data,extensions = 'Buttons',
                                   options = list(
                                     pageLength = 10,
                                     lengthMenu = c(10, 20, 100),
                                     scrollX = FALSE,
                                     dom = 'lfrtipB',
                                     buttons = c('copy', 'csv', 'excel')
                                   ))})
    })
    # write matrix to file
    output$data_geo_matrix_down <- downloadHandler(
      filename =  function() {
        paste0('DEbPeak_', trimws(input$data_geo_acce), '_', data_geo_platform, '_matrix.xlsx')
      },
      content = function(file) {
        openxlsx::write.xlsx(x = rv$geo_res$count_data, row.names=TRUE, file = file)
      }
    )
    # output raw sample metadata
    output$data_geo_sample_meta_raw <- DT::renderDataTable({
      withProgress(message = 'Loading in progress',
                   detail = 'This may take a while...', value = 1, {
                     DT::datatable(rv$geo_meta, extensions = 'Buttons',
                                   options = list(
                                     pageLength = 10,
                                     lengthMenu = c(10, 20, 100),
                                     scrollX = FALSE,
                                     dom = 'lfrtipB',
                                     buttons = c('copy', 'csv', 'excel')
                                   ))})
    })
    # write raw metadata to file
    output$data_geo_sample_meta_raw_down <- downloadHandler(
      filename =  function() {
        paste0('DEbPeak_', trimws(input$data_geo_acce), '_', data_geo_platform, '_metadata.xlsx')
      },
      content = function(file) {
        openxlsx::write.xlsx(x = rv$geo_meta, row.names=TRUE, file = file)
      }
    )
    remove_modal_spinner()
  })

  ###################################    * sample metadata    ###################################
  observeEvent(input$data_upload_meta,{
    rv$upload_meta_res = tryCatch({
      sampleMetaInfo()
    },
    error = function(e) {
      showNotification(paste0('There was an error in load metadata: ', e), type = "error", duration = NULL)
      return(NULL)
    })
    # outplot sample metadata
    output$data_sample_meta <- DT::renderDataTable({
      withProgress(message = 'Loading in progress',
                   detail = 'This may take a while...', value = 1, {
                     DT::datatable(rv$upload_meta_res$meta_data,extensions = 'Buttons',
                                   options = list(
                                     pageLength = 10,
                                     lengthMenu = c(10, 20, 100),
                                     scrollX = FALSE,
                                     dom = 'lfrtipB',
                                     buttons = c('copy', 'csv', 'excel')
                                   ))})
    })
  })

  ###################################    DDS    ###################################
  ddsInfo=reactive({
    raw_dds=DESeq2::DESeqDataSetFromMatrix(sampleDataInfo()$count_data, sampleDataInfo()$meta_data, as.formula(paste0("~",input$sample_group_key)))
    # conduct batch correction
    if(input$qc_batch != input$sample_group_key){
      adjusted_data <- sva::ComBat_seq(as.matrix(sampleDataInfo()$count_data), batch=as.character(input$qc_batch), group=NULL)
      adjusted_dds=DESeq2::DESeqDataSetFromMatrix(adjusted_data, sampleDataInfo()$meta_data, as.formula(paste0("~",input$sample_group_key)))
      # return output
      output <- list(raw_dds=raw_dds,
                     adjusted_dds=adjusted_dds)
    }else{
      # return output
      output <- list(raw_dds=raw_dds,
                     adjusted_dds=raw_dds)
    }
  })
  ###################################    Quality Control    ###################################
  # create QC related plot
  observeEvent(input$qc_plot,{
    show_modal_spinner(spin = "trinity-rings",
                       text = HTML("<span style='font-size:125%; font-family: sans-serif;'><br>Analysis in progress ...<br>This might take a while.<br>Please wait a minute.</span>"))

    raw_dds=tryCatch({
      ddsInfo()$raw_dds
    },
    error = function(e) {
      showNotification(paste0('There was an error in raw dds: ', e), type = "error", duration = NULL)
      return(NULL)
    })
    # quality control in CPM
    rv$qc_count_cpm_plot = tryCatch({
      qc_cpm = CountQC(daobj = raw_dds, group.key = input$qc_group_by, type = "cpm")
      # change legend position
      qc_cpm.i= ggplotly(qc_cpm)
      # change legend text
      for (l in 1:5){
        qc_cpm.i$x$data[[l]]$name = as.character(unique(ggplot_build(qc_cpm)$plot$scales$get_scales("fill")$get_labels())[l])
      }
      qc_cpm.i
    },
    error = function(e) {
      showNotification(paste0('There was an error in CountQC (CPM): ', e), type = "error", duration = NULL)
      return(NULL)
    })
    # quality control in saturation
    rv$qc_count_saturation_plot = tryCatch({
      qc_sp = CountQC(daobj = raw_dds, group.key = input$qc_group_by, type = "saturation", min.count = input$qc_min_counts, ndepth = input$qc_ndepth)
      ggplotly(qc_sp)
    },
    error = function(e) {
      showNotification(paste0('There was an error in CountQC (saturation): ', e), type = "error", duration = NULL)
      return(NULL)
    })
    # create sample QC plot
    adjusted_dds= tryCatch({
      ## batch correction
      adjusted_dds = ddsInfo()$adjusted_dds
      ## filter counts
      keep_genes <- rowSums(DESeq2::counts(adjusted_dds,normalized = FALSE)) >= input$qc_min_counts
      adjusted_dds <- adjusted_dds[keep_genes,]
      adjusted_dds
    },
    error = function(e) {
      showNotification(paste0('There was an error in processed dds: ', e), type = "error", duration = NULL)
      return(NULL)
    })
    rv$qc_sample_plot = tryCatch({
      SampleQC(daobj = adjusted_dds, transform.method = input$qc_transform_method, group.key = input$qc_group_by)
    },
    error = function(e) {
      showNotification(paste0('There was an error in SampleQC (PCC and dist): ', e), type = "error", duration = NULL)
      return(NULL)
    })
    # QC with PCA
    if(input$qc_var_genes==0){
      qc_var_genes=NULL
    }else{
      qc_var_genes=input$qc_var_genes
    }
    pcx=paste0("PC",as.character(input$qc_first_pc))
    pcy=paste0("PC",as.character(input$qc_second_pc))
    if(input$qc_batch != input$sample_group_key){
      rv$qc_pca_plot = tryCatch({
        # filter counts on raw dds
        raw_keep_genes <- rowSums(DESeq2::counts(raw_dds,normalized = FALSE)) >= input$qc_min_counts
        raw_dds <- raw_dds[keep_genes,]
        raw_pca_res = PCA(daobj = raw_dds, var.feature.num = qc_var_genes, transform.method = input$qc_transform_method)
        raw_plot = Biplot(pca = raw_pca_res, x = pcx, y = pcy, group.key = input$qc_group_by, show.sample = TRUE) +
          labs(title = "PCA before batch correction") +
          theme(
            plot.title = element_text(hjust = 0.5, margin = margin(0, 0, 0, 0)),
            aspect.ratio = 1,
            legend.position = "bottom"
          )
        # adjust dds
        pca_res = PCA(daobj = adjusted_dds, var.feature.num = qc_var_genes, transform.method = input$qc_transform_method)
        adjusted_plot = Biplot(pca = pca_res, x = pcx, y = pcy, group.key = input$qc_group_by, show.sample = TRUE) +
          labs(title = "PCA after batch correction") +
          theme(
            plot.title = element_text(hjust = 0.5, margin = margin(0, 0, 0, 0)),
            aspect.ratio = 1,
            legend.position = "bottom"
          )
        patchwork::wrap_plots(raw_plot,adjusted_plot, ncol = 2)
      },
      error = function(e) {
        showNotification(paste0('There was an error in PCA (QC) with batch correction: ', e), type = "error", duration = NULL)
        return(NULL)
      })
    }else{
      rv$qc_pca_plot = tryCatch({
        pca_res = PCA(daobj = adjusted_dds, var.feature.num = qc_var_genes, transform.method = input$qc_transform_method)
        Biplot(pca = pca_res, x = pcx, y = pcy, group.key = input$qc_group_by, show.sample = TRUE) +
          theme(
            aspect.ratio = 1,
            legend.position = "bottom"
          )
      },
      error = function(e) {
        showNotification(paste0('There was an error in PCA (QC) without batch correction: ', e), type = "error", duration = NULL)
        return(NULL)
      })
    }
    # detect outlier
    rv$qc_outlier_plot = tryCatch({
      outlier_res = OutlierDetection(daobj = adjusted_dds, var.feature.num = qc_var_genes, rpca.method = input$qc_rpca_method,
                                     transform.method = input$qc_transform_method, rpca.pc.num = input$qc_compute_pc)
      outlier_res$plot +
        theme(
          aspect.ratio = 1,
          legend.position = "bottom"
        )
    },
    error = function(e) {
      showNotification(paste0('There was an error in outlier detection: ', e), type = "error", duration = NULL)
      return(NULL)
    })

    # render plot
    qc_count_cpm_plot_w <- Waiter$new(id = "qc_count_cpm_plot", html = spin_loader(), color = "white")
    output$qc_count_cpm_plot <- renderPlotly({
      qc_count_cpm_plot_w$show()
      rv$qc_count_cpm_plot
    })
    # quality control on sequencing saturation
    qc_count_saturation_plot_w <- Waiter$new(id = "qc_count_saturation_plot", html = spin_loader(), color = "white")
    output$qc_count_saturation_plot <- renderPlotly({
      qc_count_saturation_plot_w$show()
      rv$qc_count_saturation_plot
    })
    # quality control on sample
    qc_sample_plot_w <- Waiter$new(id = "qc_sample_plot", html = spin_loader(), color = "white")
    output$qc_sample_plot <- renderPlot({
      qc_sample_plot_w$show()
      rv$qc_sample_plot
    }, height = input$sample_plot_height, width = input$sample_plot_width)
    output$qc_sample_plot_down <- downloadHandler(
      filename =  function() {
        'DEbPeak_qc_sample_plot.pdf'
      },
      content = function(file) {
        par(mar=c(1,1,1,1))
        pdf(file = file,width = input$sample_plot_width/100,height = input$sample_plot_height/100)
        print(rv$qc_sample_plot)
        dev.off()
      }
    )
    # pca
    qc_pca_plot_w <- Waiter$new(id = "qc_pca_plot", html = spin_loader(), color = "white")
    output$qc_pca_plot <- renderPlot({
      qc_pca_plot_w$show()
      rv$qc_pca_plot
    }, height = input$pca_plot_height, width = input$pca_plot_width)
    output$qc_pca_plot_down <- downloadHandler(
      filename =  function() {
        'DEbPeak_qc_pca_plot.pdf'
      },
      content = function(file) {
        if(input$qc_batch != input$sample_group_key){
          par(mar=c(1,1,1,1))
          pdf(file = file,width = input$pca_plot_width/100,height = input$pca_plot_height/100)
          print(rv$qc_pca_plot)
          dev.off()
        }else{
          par(mar=c(1,1,1,1))
          pdf(file = file,width = input$pca_plot_width/100,height = input$pca_plot_height/100)
          print(rv$qc_pca_plot)
          dev.off()
        }
      }
    )
    # outlier detection
    qc_outlier_plot_w <- Waiter$new(id = "qc_outlier_plot", html = spin_loader(), color = "white")
    output$qc_outlier_plot <- renderPlot({
      qc_outlier_plot_w$show()
      rv$qc_outlier_plot
    }, height = input$outlier_plot_height, width = input$outlier_plot_width)
    output$qc_outlier_plot_down <- downloadHandler(
      filename =  function() {
        'DEbPeak_qc_outlier_plot.pdf'
      },
      content = function(file) {
        par(mar=c(1,1,1,1))
        pdf(file = file,width = input$outlier_plot_width/100,height = input$outlier_plot_height/100)
        print(rv$qc_outlier_plot)
        dev.off()
      }
    )
    remove_modal_spinner()
  })
  ###################################     PCA    ###################################
  PCAInfo=reactive({
    dds = ddsInfo()$adjusted_dds
    # filter counts
    keep_genes <- rowSums(DESeq2::counts(dds,normalized = FALSE)) >= input$pca_min_counts
    dds <- dds[keep_genes,]
    # get pca results
    pca_res = PCA(daobj = dds, var.feature.num = input$pca_var_genes, remove.sample = input$pca_remove_sample, transform.method = input$pca_transform_method)
    # output
    output <- list(dds = dds, pca_res = pca_res)
  })
  ###################################     * PCA basic   ###################################
  # basic plot
  observeEvent(input$pca_basic_plot,{
    show_modal_spinner(spin = "trinity-rings",
                       text = HTML("<span style='font-size:125%; font-family: sans-serif;'><br>Analysis in progress ...<br>This might take a while.<br>Please wait a minute.</span>"))
    # get pca results
    pca_res = tryCatch({
      PCAInfo()$pca_res
    },
    error = function(e) {
      showNotification(paste0('There was an error in obtaining PCA results: ', e), type = "error", duration = NULL)
      return(NULL)
    })
    # prepare scree plot
    rv$pca_screen_plot = tryCatch({
      ggplotly(Screeplot(pca = pca_res, explain.threshold = input$pca_screen_threshold))
    },
    error = function(e) {
      showNotification(paste0('There was an error in scree plot: ', e), type = "error", duration = NULL)
      return(NULL)
    })
    # prepare biplot
    pcx=paste0("PC",as.character(input$pca_first_pc))
    pcy=paste0("PC",as.character(input$pca_second_pc))
    rv$pca_biplot = tryCatch({
      Biplot(
        pca = pca_res, x = pcx, y = pcy, group.key = input$pca_group_by, feature.num = input$pca_loading_num,
        show.sample = TRUE, label.size = input$pca_loading_size
      ) +
        theme(aspect.ratio = 1)
    },
    error = function(e) {
      showNotification(paste0('There was an error in biplot: ', e), type = "error", duration = NULL)
      return(NULL)
    })
    # prepare pairplot
    pair_components=paste0("PC",1:input$pca_pc_num)
    rv$pca_pairs_plot = tryCatch({
      Pairplot(pca = pca_res, components = pair_components, group.key = input$pca_group_by, pair.label.size = input$pca_triangle_size)
    },
    error = function(e) {
      showNotification(paste0('There was an error in pairs plot: ', e), type = "error", duration = NULL)
      return(NULL)
    })
    # scree plot
    pca_screen_plot_w <- Waiter$new(id = "pca_screen_plot", html = spin_loader(), color = "white")
    output$pca_screen_plot <- renderPlotly({
      pca_screen_plot_w$show()
      rv$pca_screen_plot
    })
    # biplot
    pca_biplot_w <- Waiter$new(id = "pca_biplot", html = spin_loader(), color = "white")
    output$pca_biplot <- renderPlot({
      pca_biplot_w$show()
      rv$pca_biplot
    }, height = input$pca_biplot_height, width = input$pca_biplot_width)
    output$pca_biplot_down <- downloadHandler(
      filename =  function() {
        'DEbPeak_pca_biplot.pdf'
      },
      content = function(file) {
        par(mar=c(1,1,1,1))
        pdf(file = file,width = input$pca_biplot_width/100,height = input$pca_biplot_height/100)
        print(rv$pca_biplot)
        dev.off()
      }
    )
    # pairs plot
    pca_pairs_plot_w <- Waiter$new(id = "pca_pairs_plot", html = spin_loader(), color = "white")
    output$pca_pairs_plot <- renderPlot({
      pca_pairs_plot_w$show()
      rv$pca_pairs_plot
    }, height = input$pca_pairs_plot_height, width = input$pca_pairs_plot_width)
    output$pca_pairs_plot_down <- downloadHandler(
      filename =  function() {
        'DEbPeak_pca_pairs_plot.pdf'
      },
      content = function(file) {
        par(mar=c(1,1,1,1))
        pdf(file = file,width = input$pca_pairs_plot_width/100,height = input$pca_pairs_plot_height/100)
        print(rv$pca_pairs_plot)
        dev.off()
      }
    )
    remove_modal_spinner()
  })
  ###################################     * PCA loading   ###################################
  # loading plot
  observeEvent(input$pca_loading_plot,{
    show_modal_spinner(spin = "trinity-rings",
                       text = HTML("<span style='font-size:125%; font-family: sans-serif;'><br>Analysis in progress ...<br>This might take a while.<br>Please wait a minute.</span>"))
    # dds and pca results
    dds= tryCatch({
      PCAInfo()$dds
    },
    error = function(e) {
      showNotification(paste0('There was an error in obtaining dds after PCA: ', e), type = "error", duration = NULL)
      return(NULL)
    })
    pca_res = tryCatch({
      PCAInfo()$pca_res
    },
    error = function(e) {
      showNotification(paste0('There was an error in obtaining PCA results: ', e), type = "error", duration = NULL)
      return(NULL)
    })
    # prepare pca loading bar plot
    rv$pca_loading_bar_plot = tryCatch({
      LoadingPlot(pca = pca_res, type = "bar", data.type = input$pca_loading_data_type, peak.anno.key = input$pca_loading_peak_anno_key,
                  pc = 1:input$pca_loading_pc_num, feature.num = input$pca_loading_gene_num, plot.col = input$pca_loading_pc_ncol)
    },
    error = function(e) {
      showNotification(paste0('There was an error in loading bar plot: ', e), type = "error", duration = NULL)
      return(NULL)
    })
    # prepare pca loading heat plot
    rv$pca_loading_heat_plot = tryCatch({
      LoadingPlot(pca = pca_res, type = "heat", daobj = dds, data.type = input$pca_loading_data_type, peak.anno.key = input$pca_loading_peak_anno_key,
                              pc = 1:input$pca_loading_pc_num, feature.num = input$pca_loading_gene_num, plot.col = input$pca_loading_pc_ncol)
    },
    error = function(e) {
      showNotification(paste0('There was an error in loading heat plot: ', e), type = "error", duration = NULL)
      return(NULL)
    })
    # require orgdb
    if (!isTruthy(rv$org.list$OrgDB)) {
      showNotification("Please prepare genome and annotations (Configuration) first, require OrgDB!", type = "error", duration = NULL)
    }
    # go enrichment
    rv$pca_go_res= tryCatch({
      loading.go.res =
        LoadingGO(pca = pca_res, org.anno.list = rv$org.list, pc = input$pca_loading_go_pc, feature.num = input$pca_loading_go_pc_gene_num,
                  gene.type = input$pca_loading_gene_type, data.type = input$pca_loading_data_type,
                  peak.anno.key = input$pca_loading_peak_anno_key,
                  go.type = input$pca_loading_go_type, enrich.pvalue = input$pca_loading_go_enrich_pvalue, enrich.qvalue = input$pca_loading_go_enrich_qvalue,
                  padj.method = input$pca_loading_go_padj_method,
                  show.term = input$pca_loading_go_show_term, str.width = input$pca_loading_go_term_width, save = FALSE)
      loading.go.res[[1]]
    },
    error = function(e) {
      showNotification(paste0('There was an error in functional enrichment on features with large loadings: ', e), type = "error", duration = NULL)
      return(NULL)
    })
    # pca loading bar plot
    pca_loading_bar_plot_w <- Waiter$new(id = "pca_loading_bar_plot", html = spin_loader(), color = "white")
    output$pca_loading_bar_plot <- renderPlot({
      pca_loading_bar_plot_w$show()
      rv$pca_loading_bar_plot
    }, height = input$pca_loading_bar_plot_height, width = input$pca_loading_bar_plot_width)
    output$pca_loading_bar_plot_down <- downloadHandler(
      filename =  function() {
        'DEbPeak_pca_loading_bar_plot.pdf'
      },
      content = function(file) {
        par(mar=c(1,1,1,1))
        pdf(file = file,width = input$pca_loading_bar_plot_width/100,height = input$pca_loading_bar_plot_height/100)
        print(rv$pca_loading_bar_plot)
        dev.off()
      }
    )
    # pca loading heatmap
    pca_loading_heat_plot_w <- Waiter$new(id = "pca_loading_heat_plot", html = spin_loader(), color = "white")
    output$pca_loading_heat_plot <- renderPlot({
      pca_loading_heat_plot_w$show()
      rv$pca_loading_heat_plot
    }, height = input$pca_loading_heat_height, width = input$pca_loading_heat_width)
    output$pca_loading_heat_plot_down <- downloadHandler(
      filename =  function() {
        'DEbPeak_pca_loading_heat_plot.pdf'
      },
      content = function(file) {
        par(mar=c(1,1,1,1))
        pdf(file = file,width = input$pca_loading_heat_width/100,height = input$pca_loading_heat_height/100)
        print(rv$pca_loading_heat_plot)
        dev.off()
      }
    )
    # output positive loading go results
    output$pca_loading_go_positive_table <- DT::renderDataTable({
      withProgress(message = 'Loading in progress',
                   detail = 'This may take a while...', value = 1, {
                     DT::datatable(rv$pca_go_res[["Positive"]][["table"]],extensions = 'Buttons',
                                   options = list(
                                     pageLength = 10,
                                     lengthMenu = c(10, 20, 100),
                                     scrollX = FALSE,
                                     dom = 'lfrtipB',
                                     buttons = c('copy', 'csv', 'excel')
                                   ))})
    })
    output$pca_loading_go_positive_table_down <- downloadHandler(
      filename =  function() {
        'DEbPeak_pca_positive_loading_features_go.xlsx'
      },
      content = function(file) {
        openxlsx::write.xlsx(x = rv$pca_go_res[["Positive"]][["table"]], row.names=TRUE, file = file)
      }
    )
    # output negative loading go results
    output$pca_loading_go_negative_table <- DT::renderDataTable({
      withProgress(message = 'Loading in progress',
                   detail = 'This may take a while...', value = 1, {
                     DT::datatable(rv$pca_go_res[["Negative"]][["table"]],extensions = 'Buttons',
                                   options = list(
                                     pageLength = 10,
                                     lengthMenu = c(10, 20, 100),
                                     scrollX = FALSE,
                                     dom = 'lfrtipB',
                                     buttons = c('copy', 'csv', 'excel')
                                   ))})
    })
    output$pca_loading_go_negative_table_down <- downloadHandler(
      filename =  function() {
        'DEbPeak_pca_negative_loading_features_go.xlsx'
      },
      content = function(file) {
        openxlsx::write.xlsx(x = rv$pca_go_res[["Negative"]][["table"]], row.names=TRUE, file = file)
      }
    )
    # output positive loading go plot
    pca_loading_go_positive_plot_w <- Waiter$new(id = "pca_loading_go_positive_plot", html = spin_loader(), color = "white")
    output$pca_loading_go_positive_plot <- renderPlot({
      pca_loading_go_positive_plot_w$show()
      rv$pca_go_res[["Positive"]][["plot"]]
    }, height = input$pca_loading_go_pos_plot_height, width = input$pca_loading_go_pos_plot_width)
    output$pca_loading_go_positive_plot_down <- downloadHandler(
      filename =  function() {
        'DEbPeak_pca_positive_loading_features_go_plot.pdf'
      },
      content = function(file) {
        par(mar=c(1,1,1,1))
        pdf(file = file,width = input$pca_loading_go_pos_plot_width/100,height = input$pca_loading_go_pos_plot_height/100)
        print(rv$pca_go_res[["Positive"]][["plot"]])
        dev.off()
      }
    )
    # output negative loading go plot
    pca_loading_go_negative_plot_w <- Waiter$new(id = "pca_loading_go_negative_plot", html = spin_loader(), color = "white")
    output$pca_loading_go_negative_plot <- renderPlot({
      pca_loading_go_negative_plot_w$show()
      rv$pca_go_res[["Negative"]][["plot"]]
    }, height = input$pca_loading_go_neg_plot_height, width = input$pca_loading_go_neg_plot_width)
    output$pca_loading_go_negative_plot_down <- downloadHandler(
      filename =  function() {
        'DEbPeak_pca_negative_loading_features_go_plot.pdf'
      },
      content = function(file) {
        par(mar=c(1,1,1,1))
        pdf(file = file,width = input$pca_loading_go_neg_plot_width/100,height = input$pca_loading_go_neg_plot_height/100)
        print(rv$pca_go_res[["Negative"]][["plot"]])
        dev.off()
      }
    )
    remove_modal_spinner()
  })
  ###################################     * PCA 3D   ###################################
  # 3D PCA
  observeEvent(input$pca_3d_plot_run,{
    show_modal_spinner(spin = "trinity-rings",
                       text = HTML("<span style='font-size:125%; font-family: sans-serif;'><br>Analysis in progress ...<br>This might take a while.<br>Please wait a minute.</span>"))
    # dds and pca results
    dds= tryCatch({
      PCAInfo()$dds
    },
    error = function(e) {
      showNotification(paste0('There was an error in obtaining dds after PCA: ', e), type = "error", duration = NULL)
      return(NULL)
    })
    pca_res = tryCatch({
      PCAInfo()$pca_res
    },
    error = function(e) {
      showNotification(paste0('There was an error in obtaining PCA results: ', e), type = "error", duration = NULL)
      return(NULL)
    })
    # prepare PC
    pcx = paste0("PC",input$pca_3d_first_pc)
    pcy = paste0("PC",input$pca_3d_second_pc)
    pcz = paste0("PC",input$pca_3d_third_pc)
    # prepare 3d plot
    rv$pca_3d_plot = tryCatch({
      PCA3Di(pca = pca_res, x = pcx, y = pcy, z = pcz, group.key = input$pca_3d_group_by)
    },
    error = function(e) {
      showNotification(paste0('There was an error in 3D PCA: ', e), type = "error", duration = NULL)
      return(NULL)
    })
    pca_3d_plot_w <- Waiter$new(id = "pca_3d_plot", html = spin_loader(), color = "white")
    output$pca_3d_plot <- renderPlotly({
      pca_3d_plot_w$show()
      rv$pca_3d_plot
    })
    remove_modal_spinner()
  })
  ###################################   DEA   ###################################
  output$dea_ref_group_ui <- renderUI( {
    h5(selectInput(inputId = "dea_ref_group", label=HTML(paste0("<h5><b style='color:red;'>Ref group:</b>",add_help("dea_ref_group_help"),"</h5>")), choices=unique(as.character(sampleMetaInfo()$meta_data[,input$sample_group_key]))))
  })

  DEAInfo=reactive({
    all_groups = unique(as.character(sampleDataInfo()$meta_data[,input$sample_group_key]))
    treat_group = setdiff(all_groups, input$dea_ref_group)
    dds = PCAInfo()$dds
    # require orgdb
    if (!isTruthy(rv$org.list$OrgDB)) {
      showNotification("Please prepare genome and annotations (Configuration) first, require OrgDB!", type = "error", duration = NULL)
    }
    da_list =
      ConductDA(daobj = dds, group.key = input$sample_group_key, ref.group = input$dea_ref_group, min.count = input$pca_min_counts,
                data.type = input$dea_data_type, org.anno.list = rv$org.list, gene.type = input$dea_gene_type, target.gene.type = input$dea_target_gene_type,
                peak.anno.key = input$dea_peak_anno_key, signif = input$dea_signif, signif.threshold = input$dea_signif_threshold, l2fc.threshold = input$dea_lgc_threshold)
    # get normalized counts
    dds_normalized_counts=counts(da_list$daobj, normalized=T)
    dds_normalized_counts =
      IDConversion(df = dds_normalized_counts, gene.type = input$dea_gene_type, org.anno.list = rv$org.list, data.type = input$dea_data_type,
                   target.gene.type = input$dea_target_gene_type,
                   sort.key = NULL)
    da_list$dds_normalized_counts = dds_normalized_counts
    # output
    output <- da_list
  })

  ###################################     * DEA conduct    ###################################
  # conduct DEA
  observeEvent(input$conduct_dea,{
    show_modal_spinner(spin = "trinity-rings",
                       text = HTML("<span style='font-size:125%; font-family: sans-serif;'><br>Analysis in progress ...<br>This might take a while.<br>Please wait a minute.</span>"))
    # check inputs
    if(!isTruthy(input$dea_target_gene_type)){
      showNotification("Please select the target gene ID types!", type = "error", duration = NULL)
    }
    if (!isTruthy(rv$org.list$OrgDB)) {
      showNotification("Please prepare genome and annotations (Configuration) first, require OrgDB!", type = "error", duration = NULL)
    }
    rv$conduct_dea_res = tryCatch({
      DEAInfo()
    },
    error = function(e) {
      showNotification(paste0('There was an error in differential analysis: ', e), type = "error", duration = NULL)
      return(NULL)
    })
    # outplot normalized counts
    output$dea_normalized_counts_table <- DT::renderDataTable({
      withProgress(message = 'Loading in progress',
                   detail = 'This may take a while...', value = 1, {
                     DT::datatable(rv$conduct_dea_res$dds_normalized_counts,extensions = 'Buttons',
                                   options = list(
                                     pageLength = 10,
                                     lengthMenu = c(10, 20, 100),
                                     scrollX = FALSE,
                                     dom = 'lfrtipB',
                                     buttons = c('copy', 'csv', 'excel')
                                   ))})
    })
    output$dea_normalized_counts_table_down <- downloadHandler(
      filename =  function() {
        'DEbPeak_normalized_counts.xlsx'
      },
      content = function(file) {
        openxlsx::write.xlsx(x = rv$conduct_dea_res$dds_normalized_counts, row.names=TRUE, file = file)
      }
    )
    # output all gene results
    output$dea_all_results_table <- DT::renderDataTable({
      withProgress(message = 'Loading in progress',
                   detail = 'This may take a while...', value = 1, {
                     DT::datatable(rv$conduct_dea_res$AllResults,extensions = 'Buttons',
                                   options = list(
                                     pageLength = 10,
                                     lengthMenu = c(10, 20, 100),
                                     scrollX = FALSE,
                                     dom = 'lfrtipB',
                                     buttons = c('copy', 'csv', 'excel')
                                   ))})
    })
    output$dea_all_results_table_down <- downloadHandler(
      filename =  function() {
        'DEbPeak_all_features_da_results.xlsx'
      },
      content = function(file) {
        openxlsx::write.xlsx(x = rv$conduct_dea_res$AllResults, row.names=TRUE, file = file)
      }
    )
    # output upregulated genes
    output$dea_upregulated_table <- DT::renderDataTable({
      withProgress(message = 'Loading in progress',
                   detail = 'This may take a while...', value = 1, {
                     DT::datatable(rv$conduct_dea_res$UpSigResults,extensions = 'Buttons',
                                   options = list(
                                     pageLength = 10,
                                     lengthMenu = c(10, 20, 100),
                                     scrollX = FALSE,
                                     dom = 'lfrtipB',
                                     buttons = c('copy', 'csv', 'excel')
                                   ))})
    })
    output$dea_upregulated_table_down <- downloadHandler(
      filename =  function() {
        'DEbPeak_da_up_features.xlsx'
      },
      content = function(file) {
        openxlsx::write.xlsx(x = rv$conduct_dea_res$UpSigResults, row.names=FALSE, file = file)
      }
    )
    # outplot upregulated genes
    output$dea_downregulated_table <- DT::renderDataTable({
      withProgress(message = 'Loading in progress',
                   detail = 'This may take a while...', value = 1, {
                     DT::datatable(rv$conduct_dea_res$DownSigResults,extensions = 'Buttons',
                                   options = list(
                                     pageLength = 10,
                                     lengthMenu = c(10, 20, 100),
                                     scrollX = FALSE,
                                     dom = 'lfrtipB',
                                     buttons = c('copy', 'csv', 'excel')
                                   ))})
    })
    output$dea_downregulated_table_down <- downloadHandler(
      filename =  function() {
        'DEbPeak_da_down_features.xlsx'
      },
      content = function(file) {
        openxlsx::write.xlsx(x = rv$conduct_dea_res$DownSigResults, row.names=FALSE, file = file)
      }
    )

    # stat diff peak results
    if(input$dea_data_type != "RNA"){
      # create plot
      rv$stat_list = tryCatch({
        DiffPeakPie(rv$conduct_dea_res)
      },
      error = function(e) {
        showNotification(paste0('There was an error in stating differential peaks with pie: ', e), type = "error", duration = NULL)
        return(NULL)
      })

      # up stat plot
      dea_upregulated_plot_w <- Waiter$new(id = "dea_upregulated_plot", html = spin_loader(), color = "white")
      output$dea_upregulated_plot <- renderPlot({
        dea_upregulated_plot_w$show()
        rv$stat_list$up.pie
      }, height = input$dea_upregulated_plot_height, width = input$dea_upregulated_plot_width)
      output$dea_upregulated_plot_down <- downloadHandler(
        filename =  function() {
          'DEbPeak_da_up_peak_stat_plot.pdf'
        },
        content = function(file) {
          par(mar=c(1,1,1,1))
          pdf(file = file,width = input$dea_upregulated_plot_width/100,height = input$dea_upregulated_plot_height/100)
          print(rv$stat_list$up.pie)
          dev.off()
        }
      )
      # down stat plot
      dea_downregulated_plot_w <- Waiter$new(id = "dea_downregulated_plot", html = spin_loader(), color = "white")
      output$dea_downregulated_plot <- renderPlot({
        dea_downregulated_plot_w$show()
        rv$stat_list$down.pie
      }, height = input$dea_downregulated_plot_height, width = input$dea_downregulated_plot_width)
      output$dea_downregulated_plot_down <- downloadHandler(
        filename =  function() {
          'DEbPeak_da_down_peak_stat_plot.pdf'
        },
        content = function(file) {
          par(mar=c(1,1,1,1))
          pdf(file = file,width = input$dea_downregulated_plot_width/100,height = input$dea_downregulated_plot_height/100)
          print(rv$stat_list$down.pie)
          dev.off()
        }
      )
    }

    # update selection
    updateSelectInput(session, "dea_vis_i_label_key", choices=c("none", setdiff(colnames(rv$conduct_dea_res$AllResults),
                                                                                c("baseMean", "log2FoldChange", "lfcSE", "stat", "pvalue", "padj"))))
    updateSelectInput(session, "dea_vis_label_key", choices=c("none", setdiff(colnames(rv$conduct_dea_res$AllResults),
                                                                              c("baseMean", "log2FoldChange", "lfcSE", "stat", "pvalue", "padj"))))
    updateSelectInput(session, "fea_kegg_gene_key", choices=c("none", setdiff(colnames(rv$conduct_dea_res$AllResults),
                                                                              c("baseMean", "log2FoldChange", "lfcSE", "stat", "pvalue", "padj"))))
    updateSelectInput(session, "gsea_gene_key", choices=c("none", setdiff(colnames(rv$conduct_dea_res$AllResults),
                                                                          c("baseMean", "log2FoldChange", "lfcSE", "stat", "pvalue", "padj"))))

    remove_modal_spinner()
  })

  ###################################     * Visualize interactive    ###################################
  # change interactive plot type for peak data
  observeEvent(input$conduct_dea,{
    if(input$dea_data_type != "RNA"){
      updateSelectInput(session, "visualize_i_type", choices=c("RankPlot"), selected = "RankPlot")
    }else{
      updateSelectInput(session, "visualize_i_type", choices=c("VolcanoPlot","MAPlot","ScatterPlot","RankPlot"), selected = "VolcanoPlot")
    }
  })

  # visualization (interactive)
  observeEvent(input$visualize_i_dea,{
    show_modal_spinner(spin = "trinity-rings",
                       text = HTML("<span style='font-size:125%; font-family: sans-serif;'><br>Analysis in progress ...<br>This might take a while.<br>Please wait a minute.</span>"))
    # get point color
    point_color_vec=unlist(lapply(strsplit(x=input$dea_vis_i_point_color,split = ","), function(x){gsub(pattern = " +",replacement = "",x=x)}))
    # prepare label key
    if(input$dea_vis_i_label_key=="none"){
      # use row names
      label_key=NULL
    }else{
      label_key=input$dea_vis_i_label_key
    }
    # prepare scale transformation
    if(input$dea_vis_i_tick_trans=="none"){
      tick_trans=NULL
    }else{
      tick_trans = input$dea_vis_i_tick_trans
    }

    # create plot
    if(input$visualize_i_type == "VolcanoPlot"){
      # volcano plot
      rv$dea_vis_i_plot_show = tryCatch({
        VolcanoPloti(da.list = rv$conduct_dea_res, point.alpha = input$dea_vis_i_alpha, point.size = input$dea_vis_i_point_size,
                     point.color.vec = point_color_vec,
                     label.key = label_key, tick.trans = tick_trans, ticklabel.break = NULL)
      },
      error = function(e) {
        showNotification(paste0('There was an error in visualizing DA results with VolcanoPlot (interactive): ', e), type = "error", duration = NULL)
        return(NULL)
      })
    }else if(input$visualize_i_type == "MAPlot"){
      # MA plot
      rv$dea_vis_i_plot_show = tryCatch({
        MAPloti(da.list = rv$conduct_dea_res, point.alpha = input$dea_vis_i_alpha, point.size = input$dea_vis_i_point_size,
                point.color.vec = point_color_vec, label.key = label_key)
      },
      error = function(e) {
        showNotification(paste0('There was an error in visualizing DA results with MAPlot (interactive): ', e), type = "error", duration = NULL)
        return(NULL)
      })
    }else if (input$visualize_i_type == "ScatterPlot"){
      # scatter plot
      rv$dea_vis_i_plot_show = tryCatch({
        ScatterPloti(da.list = rv$conduct_dea_res, base = input$dea_vis_i_log_base, point.alpha = input$dea_vis_i_alpha, point.size = input$dea_vis_i_point_size,
                     point.color.vec = point_color_vec, label.key = label_key)

      },
      error = function(e) {
        showNotification(paste0('There was an error in visualizing DA results with ScatterPlot (interactive): ', e), type = "error", duration = NULL)
        return(NULL)
      })
    }else if(input$visualize_i_type == "RankPlot"){
      # Rank plot
      rv$dea_vis_i_plot_show = tryCatch({
        RankPloti(da.list = rv$conduct_dea_res, point.alpha = input$dea_vis_i_alpha, point.size = input$dea_vis_i_point_size,
                  point.color.vec = c(point_color_vec[1],point_color_vec[3]),, label.key = label_key)

      },
      error = function(e) {
        showNotification(paste0('There was an error in visualizing DA results with RankPlot (interactive): ', e), type = "error", duration = NULL)
        return(NULL)
      })
    }
    dea_vis_i_plot_w <- Waiter$new(id = "dea_vis_i_plot", html = spin_loader(), color = "white")
    output$dea_vis_i_plot <- renderPlotly({
      dea_vis_i_plot_w$show()
      rv$dea_vis_i_plot_show
    })
    remove_modal_spinner()
  })
  ###################################     * Visualize    ###################################
  # visualization
  observeEvent(input$visualize_dea,{
    show_modal_spinner(spin = "trinity-rings",
                       text = HTML("<span style='font-size:125%; font-family: sans-serif;'><br>Analysis in progress ...<br>This might take a while.<br>Please wait a minute.</span>"))
    # get point color
    point_color_vec = unlist(lapply(strsplit(x=input$dea_vis_point_color,split = ","), function(x){gsub(pattern = " +",replacement = "",x=x)}))
    # get label color
    label_color_vec = unlist(lapply(strsplit(x=input$dea_vis_label_color,split = ","), function(x){gsub(pattern = " +",replacement = "",x=x)}))
    # get exp color
    exp_color_vec = unlist(lapply(strsplit(x=input$dea_vis_exp_color,split = ","), function(x){gsub(pattern = " +",replacement = "",x=x)}))
    # get label df
    if(input$dea_vis_label_key == "none"){
      # use row names
      label_key = NULL
    }else{
      label_key = input$dea_vis_label_key
    }
    if(isTruthy(input$dea_vis_label_gene)){
      label_genes = unlist(lapply(strsplit(x=input$dea_vis_label_gene,split = ","), function(x){gsub(pattern = " +",replacement = "",x=x)}))
      if(is.null(label_key)){
        label_df = data.frame(Gene = label_genes)
        label_df_gene = label_df
      }else{
        label_df_pre = rv$conduct_dea_res$AllResults[label_genes, ] %>%
          tibble::rownames_to_column(var="Gene")
        label_df = label_df_pre %>%  dplyr::select(c("Gene"))
        label_df_gene = label_df_pre %>%  dplyr::select(c("Gene",label_key))
      }
    }else{
      label_df = NULL
      label_df_gene = NULL
    }
    if(is.null(label_df_gene)){
      label_df_gene = rv$conduct_dea_res$AllResults %>% dplyr::arrange(dplyr::desc(log2FoldChange)) %>%
        dplyr::slice_head(n = 2) %>% tibble::rownames_to_column(var = "Gene")
    }
    if(input$dea_vis_tick_trans=="none"){
      tick_trans = NULL
    }else{
      tick_trans = input$dea_vis_tick_trans
    }
    # volcano plot
    rv$dea_vis_volcano_plot = tryCatch({
      VolcanoPlot(da.list = rv$conduct_dea_res, point.alpha = input$dea_vis_alpha, point.size.vec = c(input$dea_vis_point_size,input$dea_vis_label_size),
                  point.color.vec = point_color_vec, legend.pos = input$dea_vis_legend_position,
                  label.num = NULL, label.df = label_df, label.key = label_key, label.color = label_color_vec,
                  tick.trans = tick_trans, ticklabel.break = NULL)
    },
    error = function(e) {
      showNotification(paste0('There was an error in visualizing DA results with VolcanoPlot: ', e), type = "error", duration = NULL)
      return(NULL)
    })
    # scatter plot
    rv$dea_vis_scatter_plot = tryCatch({
      ScatterPlot(da.list = rv$conduct_dea_res, base = input$dea_vis_log_base, point.alpha = input$dea_vis_alpha, point.size.vec = c(input$dea_vis_point_size,input$dea_vis_label_size),
                  point.color.vec = point_color_vec, legend.pos = input$dea_vis_legend_position,
                  label.num = NULL, label.df = label_df, label.key = label_key, label.color = label_color_vec)
    },
    error = function(e) {
      showNotification(paste0('There was an error in visualizing DA results with ScatterPlot: ', e), type = "error", duration = NULL)
      return(NULL)
    })
    # MA plot
    rv$dea_vis_ma_plot = tryCatch({
      MAPlot(da.list = rv$conduct_dea_res, point.alpha = input$dea_vis_alpha, point.size.vec = c(input$dea_vis_point_size,input$dea_vis_label_size),
             point.color.vec = point_color_vec, legend.pos = input$dea_vis_legend_position,
             label.num = NULL, label.df = label_df, label.key = label_key, label.color = label_color_vec)
    },
    error = function(e) {
      showNotification(paste0('There was an error in visualizing DA results with MAPlot: ', e), type = "error", duration = NULL)
      return(NULL)
    })
    # Rank plot
    rv$dea_vis_rank_plot = tryCatch({
      RankPlot(da.list = rv$conduct_dea_res, point.alpha = input$dea_vis_alpha, point.size.vec = c(input$dea_vis_point_size,input$dea_vis_label_size),
               point.color.vec = c(point_color_vec[1],point_color_vec[3]), legend.pos = input$dea_vis_legend_position,
               label.num = NULL, label.df = label_df, label.key = label_key, label.color = label_color_vec)
    },
    error = function(e) {
      showNotification(paste0('There was an error in visualizing DA results with RankPlot: ', e), type = "error", duration = NULL)
      return(NULL)
    })
    # Gene plot
    rv$dea_vis_gene_plot = tryCatch({
      FeatureBoxPlot(da.list = rv$conduct_dea_res, feature.df = label_df_gene, feature.key = label_key,
                     base = input$dea_vis_log_base, fill.color.vec = c(point_color_vec[1],point_color_vec[3]), fill.alpha = input$dea_vis_alpha,
                     plot.col = input$dea_vis_plot_col, scales = "free", legend.pos = input$dea_vis_legend_position)
    },
    error = function(e) {
      showNotification(paste0('There was an error in visualizing DA results with FeatureBoxPlot: ', e), type = "error", duration = NULL)
      return(NULL)
    })
    # Heatmap
    rv$dea_vis_heat_metrics = tryCatch({
      DAHeatmap(da.list = rv$conduct_dea_res, label.df = label_df, label.key = label_key, group.color.vec = c(point_color_vec[1],point_color_vec[3]),
                exp.range.vec = c(input$dea_vis_exp_min,input$dea_vis_exp_max), exp.color.vec = exp_color_vec, heatmap.height = input$dea_vis_heat_height, heatmap.width = input$dea_vis_heat_width,
                col.gap = 2, legend.height = input$dea_vis_legend_height, link.height = input$dea_vis_link_height)
    },
    error = function(e) {
      showNotification(paste0('There was an error in visualizing DA results with DAHeatmap: ', e), type = "error", duration = NULL)
      return(NULL)
    })
    # volcano plot
    dea_vis_volcano_plot_w <- Waiter$new(id = "dea_vis_volcano_plot", html = spin_loader(), color = "white")
    output$dea_vis_volcano_plot <- renderPlot({
      dea_vis_volcano_plot_w$show()
      rv$dea_vis_volcano_plot
    }, height = input$dea_vis_volcano_plot_height, width = input$dea_vis_volcano_plot_width)
    output$dea_vis_volcano_plot_down <- downloadHandler(
      filename =  function() {
        'DEbPeak_da_volcano_plot.pdf'
      },
      content = function(file) {
        par(mar=c(1,1,1,1))
        pdf(file = file,width = input$dea_vis_volcano_plot_width/100,height = input$dea_vis_volcano_plot_height/100)
        print(rv$dea_vis_volcano_plot)
        dev.off()
      }
    )
    # scatter plot
    dea_vis_scatter_plot_w <- Waiter$new(id = "dea_vis_scatter_plot", html = spin_loader(), color = "white")
    output$dea_vis_scatter_plot <- renderPlot({
      dea_vis_scatter_plot_w$show()
      rv$dea_vis_scatter_plot
    }, height = input$dea_vis_scatter_plot_height, width = input$dea_vis_scatter_plot_width)
    output$dea_vis_scatter_plot_down <- downloadHandler(
      filename =  function() {
        'DEbPeak_da_scatter_plot.pdf'
      },
      content = function(file) {
        par(mar=c(1,1,1,1))
        pdf(file = file,width = input$dea_vis_scatter_plot_width/100,height = input$dea_vis_scatter_plot_height/100)
        print(rv$dea_vis_scatter_plot)
        dev.off()
      }
    )
    # MA plot
    dea_vis_ma_plot_w <- Waiter$new(id = "dea_vis_ma_plot", html = spin_loader(), color = "white")
    output$dea_vis_ma_plot <- renderPlot({
      dea_vis_ma_plot_w$show()
      rv$dea_vis_ma_plot
    }, height = input$dea_vis_ma_plot_height, width = input$dea_vis_ma_plot_width)
    output$dea_vis_ma_plot_down <- downloadHandler(
      filename =  function() {
        'DEbPeak_da_ma_plot.pdf'
      },
      content = function(file) {
        par(mar=c(1,1,1,1))
        pdf(file = file,width = input$dea_vis_ma_plot_width/100,height = input$dea_vis_ma_plot_height/100)
        print(rv$dea_vis_ma_plot)
        dev.off()
      }
    )
    # Rank plot
    dea_vis_rank_plot_w <- Waiter$new(id = "dea_vis_rank_plot", html = spin_loader(), color = "white")
    output$dea_vis_rank_plot <- renderPlot({
      dea_vis_rank_plot_w$show()
      rv$dea_vis_rank_plot
    }, height = input$dea_vis_rank_plot_height, width = input$dea_vis_rank_plot_width)
    output$dea_vis_rank_plot_down <- downloadHandler(
      filename =  function() {
        'DEbPeak_da_rank_plot.pdf'
      },
      content = function(file) {
        par(mar=c(1,1,1,1))
        pdf(file = file,width = input$dea_vis_rank_plot_width/100,height = input$dea_vis_rank_plot_height/100)
        print(rv$dea_vis_rank_plot)
        dev.off()
      }
    )
    # Gene plot
    dea_vis_gene_plot_w <- Waiter$new(id = "dea_vis_gene_plot", html = spin_loader(), color = "white")
    output$dea_vis_gene_plot <- renderPlot({
      dea_vis_gene_plot_w$show()
      rv$dea_vis_gene_plot
    }, height = input$dea_vis_gene_plot_height, width = input$dea_vis_gene_plot_width)
    output$dea_vis_gene_plot_down <- downloadHandler(
      filename =  function() {
        'DEbPeak_da_feature_boxplot.pdf'
      },
      content = function(file) {
        par(mar=c(1,1,1,1))
        pdf(file = file,width = input$dea_vis_gene_plot_width/100,height = input$dea_vis_gene_plot_height/100)
        print(rv$dea_vis_gene_plot)
        dev.off()
      }
    )
    # heatmap
    dea_vis_heat_plot_w <- Waiter$new(id = "dea_vis_heat_plot", html = spin_loader(), color = "white")
    output$dea_vis_heat_plot <- renderPlot({
      dea_vis_heat_plot_w$show()
      ComplexHeatmap::draw(rv$dea_vis_heat_metrics)
    }, height = input$dea_vis_heat_plot_height, width = input$dea_vis_heat_plot_width)
    output$dea_vis_heat_plot_down <- downloadHandler(
      filename =  function() {
        'DEbPeak_da_heat_plot.pdf'
      },
      content = function(file) {
        par(mar=c(1,1,1,1))
        pdf(file = file,width = input$dea_vis_heat_plot_width/100,height = input$dea_vis_heat_plot_height/100)
        ComplexHeatmap::draw(rv$dea_vis_heat_metrics)
        dev.off()
      }
    )
    remove_modal_spinner()
  })

  ###################################     FEA    ###################################
  ###################################     * GO    ###################################
  observeEvent(input$conduct_fea_go,{
    show_modal_spinner(spin = "trinity-rings",
                       text = HTML("<span style='font-size:125%; font-family: sans-serif;'><br>Analysis in progress ...<br>This might take a while.<br>Please wait a minute.</span>"))
    # check the inputs
    if (!isTruthy(rv$conduct_dea_res)) {
      showNotification("Please run differential analysis (DA) first!", type = "error", duration = NULL)
    }
    if (!isTruthy(rv$org.list$OrgDB)) {
      showNotification("Please prepare genome and annotations (Configuration) first!", type = "error", duration = NULL)
    }
    # GO enrichment
    rv$fea_go_res = tryCatch({
      ConductFE(da.list = rv$conduct_dea_res, org.anno.list = rv$org.list, gene.key = NULL, gene.type = input$dea_gene_type,
                enrich.type = "GO", go.type = input$fea_go_type,
                enrich.pvalue = input$fea_go_enrich_pvalue, enrich.qvalue = input$fea_go_enrich_qvalue,
                padj.method = input$fea_go_padj_method,
                show.term = input$fea_go_show_term, str.width = input$fea_go_term_width, save = FALSE)
    },
    error = function(e) {
      showNotification(paste0('There was an error in GO enrichment: ', e), type = "error", duration = NULL)
      return(NULL)
    })
    # output upregulated go results
    output$fea_go_up_table <- DT::renderDataTable({
      withProgress(message = 'Loading in progress',
                   detail = 'This may take a while...', value = 1, {
                     DT::datatable(rv$fea_go_res$Up[["GO"]][["table"]],extensions = 'Buttons',
                                   options = list(
                                     pageLength = 10,
                                     lengthMenu = c(10, 20, 100),
                                     scrollX = FALSE,
                                     dom = 'lfrtipB',
                                     buttons = c('copy', 'csv', 'excel')
                                   ))})
    })
    output$fea_go_up_table_down <- downloadHandler(
      filename =  function() {
        'DEbPeak_up_regulated_GO.xlsx'
      },
      content = function(file) {
        openxlsx::write.xlsx(x = rv$fea_go_res$Up[["GO"]][["table"]], row.names=TRUE, file = file)
      }
    )
    # output downregulated go results
    output$fea_go_down_table <- DT::renderDataTable({
      withProgress(message = 'Loading in progress',
                   detail = 'This may take a while...', value = 1, {
                     DT::datatable(rv$fea_go_res$Down[["GO"]][["table"]],extensions = 'Buttons',
                                   options = list(
                                     pageLength = 10,
                                     lengthMenu = c(10, 20, 100),
                                     scrollX = FALSE,
                                     dom = 'lfrtipB',
                                     buttons = c('copy', 'csv', 'excel')
                                   ))})
    })
    output$fea_go_down_table_down <- downloadHandler(
      filename =  function() {
        'DEbPeak_down_regulated_GO.xlsx'
      },
      content = function(file) {
        openxlsx::write.xlsx(x = rv$fea_go_res$Down[["GO"]][["table"]], row.names=TRUE, file = file)
      }
    )
    # output upregulated go plot
    fea_go_up_plot_w <- Waiter$new(id = "fea_go_up_plot", html = spin_loader(), color = "white")
    output$fea_go_up_plot <- renderPlot({
      fea_go_up_plot_w$show()
      rv$fea_go_res$Up[["GO"]][["plot"]]
    }, height = input$fea_go_up_plot_height, width = input$fea_go_up_plot_width)
    output$fea_go_up_plot_down <- downloadHandler(
      filename =  function() {
        'DEbPeak_fea_up_regulated_go_plot.pdf'
      },
      content = function(file) {
        par(mar=c(1,1,1,1))
        pdf(file = file,width = input$fea_go_up_plot_width/100,height = input$fea_go_up_plot_height/100)
        print(rv$fea_go_res$Up[["GO"]][["plot"]])
        dev.off()
      }
    )
    # output downregulated go plot
    fea_go_down_plot_w <- Waiter$new(id = "fea_go_down_plot", html = spin_loader(), color = "white")
    output$fea_go_down_plot <- renderPlot({
      fea_go_down_plot_w$show()
      rv$fea_go_res$Down[["GO"]][["plot"]]
    }, height = input$fea_go_down_plot_height, width = input$fea_go_down_plot_width)
    output$fea_go_down_plot_down <- downloadHandler(
      filename =  function() {
        'DEbPeak_fea_down_regulated_go_plot.pdf'
      },
      content = function(file) {
        par(mar=c(1,1,1,1))
        pdf(file = file,width = input$fea_go_down_plot_width/100,height = input$fea_go_down_plot_height/100)
        print(rv$fea_go_res$Down[["GO"]][["plot"]])
        dev.off()
      }
    )
    remove_modal_spinner()
  })

  ###################################     * KEGG    ###################################
  observeEvent(input$conduct_fea_kegg,{
    show_modal_spinner(spin = "trinity-rings",
                       text = HTML("<span style='font-size:125%; font-family: sans-serif;'><br>Analysis in progress ...<br>This might take a while.<br>Please wait a minute.</span>"))
    # check the inputs
    if (!isTruthy(rv$conduct_dea_res)) {
      showNotification("Please run differential analysis (DA) first!", type = "error", duration = NULL)
    }
    if (!isTruthy(rv$org.list$OrgDB) || !isTruthy(rv$org.list$Code)) {
      showNotification("Please prepare genome and annotations (Configuration) first, require OrgDB and Organism code!", type = "error", duration = NULL)
    }
    if(input$fea_kegg_gene_key == "none"){
      # use row names
      gene_key = NULL
    }else{
      gene_key = input$fea_kegg_gene_key
    }
    # run kegg
    rv$fea_kegg_res = tryCatch({
      ConductFE(da.list = rv$conduct_dea_res, org.anno.list = rv$org.list, gene.key = gene_key, gene.type = input$fea_kegg_gene_type,
                enrich.type = "KEGG",
                enrich.pvalue = input$fea_kegg_enrich_pvalue, enrich.qvalue = input$fea_kegg_enrich_qvalue,
                padj.method = input$fea_kegg_padj_method,
                show.term = input$fea_kegg_show_term, str.width = input$fea_kegg_term_width, save = FALSE)
    }, warning = function(w) {
      showNotification(paste0('There was a warning in KEGG enrichment: ', w), type = "warning", duration = NULL)
      return(NULL)
    },
    error = function(e) {
      showNotification(paste0('There was an error in KEGG enrichment: ', e), type = "error", duration = NULL)
      return(NULL)
    })

    # output upregulated go results
    output$fea_kegg_up_table <- DT::renderDataTable({
      withProgress(message = 'Loading in progress',
                   detail = 'This may take a while...', value = 1, {
                     DT::datatable(rv$fea_kegg_res$Up[["KEGG"]][["table"]],extensions = 'Buttons',
                                   options = list(
                                     pageLength = 10,
                                     lengthMenu = c(10, 20, 100),
                                     scrollX = FALSE,
                                     dom = 'lfrtipB',
                                     buttons = c('copy', 'csv', 'excel')
                                   ))})
    })
    output$fea_kegg_up_table_down <- downloadHandler(
      filename =  function() {
        'DEbPeak_up_regulated_KEGG.xlsx'
      },
      content = function(file) {
        openxlsx::write.xlsx(x = rv$fea_kegg_res$Up[["KEGG"]][["table"]], row.names=TRUE, file = file)
      }
    )
    # output downregulated go results
    output$fea_kegg_down_table <- DT::renderDataTable({
      withProgress(message = 'Loading in progress',
                   detail = 'This may take a while...', value = 1, {
                     DT::datatable(rv$fea_kegg_res$Down[["KEGG"]][["table"]],extensions = 'Buttons',
                                   options = list(
                                     pageLength = 10,
                                     lengthMenu = c(10, 20, 100),
                                     scrollX = FALSE,
                                     dom = 'lfrtipB',
                                     buttons = c('copy', 'csv', 'excel')
                                   ))})
    })
    output$fea_kegg_down_table_down <- downloadHandler(
      filename =  function() {
        'DEbPeak_down_regulated_KEGG.xlsx'
      },
      content = function(file) {
        openxlsx::write.xlsx(x = rv$fea_kegg_res$Down[["KEGG"]][["table"]], row.names=TRUE, file = file)
      }
    )
    # output upregulated go plot
    fea_kegg_up_plot_w <- Waiter$new(id = "fea_kegg_up_plot", html = spin_loader(), color = "white")
    output$fea_kegg_up_plot <- renderPlot({
      fea_kegg_up_plot_w$show()
      rv$fea_kegg_res$Up[["KEGG"]][["plot"]]
    }, height = input$fea_kegg_up_plot_height, width = input$fea_kegg_up_plot_width)
    output$fea_kegg_up_plot_down <- downloadHandler(
      filename =  function() {
        'DEbPeak_fea_up_regulated_kegg_plot.pdf'
      },
      content = function(file) {
        par(mar=c(1,1,1,1))
        pdf(file = file,width = input$fea_kegg_up_plot_width/100,height = input$fea_kegg_up_plot_height/100)
        print(rv$fea_kegg_res$Up[["KEGG"]][["plot"]])
        dev.off()
      }
    )
    # output downregulated go plot
    fea_kegg_down_plot_w <- Waiter$new(id = "fea_kegg_down_plot", html = spin_loader(), color = "white")
    output$fea_kegg_down_plot <- renderPlot({
      fea_kegg_down_plot_w$show()
      rv$fea_kegg_res$Down[["KEGG"]][["plot"]]
    }, height = input$fea_kegg_down_plot_height, width = input$fea_kegg_down_plot_width)
    output$fea_kegg_down_plot_down <- downloadHandler(
      filename =  function() {
        'DEbPeak_fea_down_regulated_kegg_plot.pdf'
      },
      content = function(file) {
        par(mar=c(1,1,1,1))
        pdf(file = file,width = input$fea_kegg_down_plot_width/100,height = input$fea_kegg_down_plot_height/100)
        print(rv$fea_kegg_res$Down[["KEGG"]][["plot"]])
        dev.off()
      }
    )
    remove_modal_spinner()
  })

  ###################################     * GSEA    ###################################
  # prepare GMT file
  GMTFile=reactive({
    if(isTruthy(input$gsea_gmt_file_input)){
      gsea_gmt_file_path = input$gsea_gmt_file_input$datapath
    }else{
      if(input$gsea_load_data == TRUE){
        gsea_gmt_file_path = file.path(volumes["example"],"m5.go.bp.v2022.1.Mm.entrez.gmt")
      }else{
        gsea_gmt_file_path = NULL
        showNotification("Please provide the GMT file!", type = "error", duration = NULL)
      }
    }
    output=list(gsea_gmt_file_path=gsea_gmt_file_path)
  })
  observeEvent(input$conduct_fea_gsea,{
    if (input$dea_data_type != "RNA") {
      showNotification('GSEA is not available for data other than RNA-seq.', type = "error", duration = NULL)
    }else{
      show_modal_spinner(spin = "trinity-rings",
                         text = HTML("<span style='font-size:125%; font-family: sans-serif;'><br>Analysis in progress ...<br>This might take a while.<br>Please wait a minute.</span>"))
      # check the inputs
      if (!isTruthy(rv$conduct_dea_res)) {
        showNotification("Please run differential analysis (DA) first!", type = "error", duration = NULL)
      }
      if(input$gsea_gene_key == "none"){
        # use row names
        gene_key = NULL
      }else{
        gene_key = input$gsea_gene_key
      }
      # get GSEA results
      rv$gsea_res = tryCatch({
        ConductGSEA(da.list = rv$conduct_dea_res, gene.key = gene_key, gene.sets = NULL, gmt.file = GMTFile()$gsea_gmt_file_path,
                    minGSSize = input$fea_gsea_minGSSize, maxGSSize = input$fea_gsea_maxGSSize, pvalue = input$fea_gsea_pvalue,
                    padj.method = input$fea_gsea_padj_method, save = FALSE)
      },
      error = function(e) {
        showNotification(paste0('There was an error in GSEA: ', e), type = "error", duration = NULL)
        return(NULL)
      })
      # output GSEA results
      output$fea_gsea_table <- DT::renderDataTable({
        withProgress(message = 'Loading in progress',
                     detail = 'This may take a while...', value = 1, {
                       DT::datatable(rv$gsea_res[["table"]],extensions = 'Buttons',
                                     options = list(
                                       pageLength = 10,
                                       lengthMenu = c(10, 20, 100),
                                       scrollX = FALSE,
                                       dom = 'lfrtipB',
                                       buttons = c('copy', 'csv', 'excel')
                                     ))})
      })
      output$fea_gsea_table_down <- downloadHandler(
        filename =  function() {
          'DEbPeak_GSEA_results.xlsx'
        },
        content = function(file) {
          openxlsx::write.xlsx(x = rv$gsea_res[["table"]], row.names=TRUE, file = file)
        }
      )
      remove_modal_spinner()
    }
  })

  observeEvent(input$conduct_fea_gsea_vis,{
    if (input$dea_data_type != "RNA") {
      showNotification('GSEA is not available for data other than RNA-seq.', type = "error", duration = NULL)
    }else{
      show_modal_spinner(spin = "trinity-rings",
                         text = HTML("<span style='font-size:125%; font-family: sans-serif;'><br>Analysis in progress ...<br>This might take a while.<br>Please wait a minute.</span>"))
      # check the inputs
      if (!isTruthy(rv$gsea_res)) {
        showNotification("Please run GSEA first!", type = "error", duration = NULL)
      }
      rv$gsea.plot = tryCatch({
        GSEAPlot(gsea.res = rv$gsea_res$gsea, gs.id = trimws(input$fea_gsea_vis_gsid))
      },
      error = function(e) {
        showNotification(paste0('There was an error in visualizing GSEA results: ', e), type = "error", duration = NULL)
        return(NULL)
      })
      # output GSEA plot
      fea_gsea_plot_w <- Waiter$new(id = "fea_gsea_plot", html = spin_loader(), color = "white")
      output$fea_gsea_plot <- renderPlot({
        fea_gsea_plot_w$show()
        rv$gsea.plot
      }, height = input$fea_gsea_plot_height, width = input$fea_gsea_plot_width)
      output$fea_gsea_plot_plot_down <- downloadHandler(
        filename =  function() {
          'DEbPeak_gsea_plot.pdf'
        },
        content = function(file) {
          par(mar=c(1,1,1,1))
          pdf(file = file,width = input$fea_gsea_plot_width/100,height = input$fea_gsea_plot_height/100)
          print(rv$gsea.plot)
          dev.off()
        }
      )
      remove_modal_spinner()
    }
  })

  ###################################  Motif analysis  ###################################
  ###################################  * Motif enrichment  ###################################
  # motif enrichment
  observeEvent(input$me_run,{
    if(input$dea_data_type == "RNA"){
      showNotification('Motif enrichment is not available for RNA-seq.', type = "error", duration = NULL)
    }else{
      show_modal_spinner(spin = "trinity-rings",
                         text = HTML("<span style='font-size:125%; font-family: sans-serif;'><br>Analysis in progress ...<br>This might take a while.<br>Please wait a minute.</span>"))
      # check the inputs
      if (!isTruthy(rv$conduct_dea_res)) {
        showNotification("Please run differential analysis (DA) first!", type = "error", duration = NULL)
      }
      if(input$me_method == "HOMER"){
        if(input$me_genome == "custom"){
          if (!isTruthy(input$me_genome_file)) {
            showNotification("Please provide the genome fasta file!", type = "error", duration = NULL)
          }
          genome_info = input$me_genome_file$datapath
        }else{
          genome_info = input$me_genome
        }
      }else{
        if (!isTruthy(input$me_genome_file2)) {
          showNotification("Please provide the genome fasta file!", type = "error", duration = NULL)
        }
        if (!isTruthy(input$me_motif_db)) {
          showNotification("Please provide the motif file!", type = "error", duration = NULL)
        }
        genome_info = input$me_genome_file2$datapath
      }
      # run
      motif_tmpdir <- tempdir()
      if(input$me_method == "HOMER"){
        motif_out_folder = file.path(motif_tmpdir, paste("HOMER", input$me_reg_type, as.numeric(Sys.time()), sep = "_"))
        rv$me_results <- tryCatch({
          MotifDiscovery(genome = genome_info, diff.list = rv$conduct_dea_res, motif.key = input$me_reg_type,
                         method = "HOMER", method.path = homer_path, method.paras = input$me_other_paras,
                         out.folder = motif_out_folder, show.html = FALSE)
        },
        error = function(e) {
          showNotification(paste0('There was an error in motif enrichment: ', e), type = "error", duration = NULL)
          return(NULL)
        })
      }else{
        motif_out_folder = file.path(motif_tmpdir, paste("MEMEChIP", input$me_reg_type, as.numeric(Sys.time()), sep = "_"))
        rv$me_results <- tryCatch({
          MotifDiscovery(genome = genome_info, diff.list = rv$conduct_dea_res, motif.key = input$me_reg_type,
                         method = "MEMEChIP", method.path = memechip_path, method.paras = input$me_other_paras, motif.db = input$me_motif_db,
                         bedtools.path = bedtools_path, perl.lib.path = perl_lib_path, out.folder = motif_out_folder, show.html = FALSE)
        },
        error = function(e) {
          showNotification(paste0('There was an error in motif enrichment: ', e), type = "error", duration = NULL)
          return(NULL)
        })
      }
      # output
      output$me_enriched_table <- DT::renderDataTable({
        withProgress(message = 'Loading in progress',
                     detail = 'This may take a while...', value = 1, {
                       DT::datatable(rv$me_results,extensions = 'Buttons',
                                     options = list(
                                       pageLength = 10,
                                       lengthMenu = c(10, 20, 100),
                                       scrollX = FALSE,
                                       dom = 'lfrtipB',
                                       buttons = c('copy', 'csv', 'excel')
                                     ))})
      })
      # enriched motif
      output$me_enriched_down <- downloadHandler(
        filename =  function() {
          paste('DEbPeak_diffpeak', input$me_reg_type, input$me_method, 'motif.tar', sep = "_")
        },
        content = function(file) {
          tar(tarfile = file,files = motif_out_folder)
        }
      )
      remove_modal_spinner()
    }
  })

  ###################################  * Motif comparison  ###################################
  observeEvent(input$mc_run,{
    show_modal_spinner(spin = "trinity-rings",
                       text = HTML("<span style='font-size:125%; font-family: sans-serif;'><br>Analysis in progress ...<br>This might take a while.<br>Please wait a minute.</span>"))

    if (!isTruthy(input$mc_source)) {
      showNotification("Please provide the source motif file!", type = "error", duration = NULL)
    }
    if (!isTruthy(input$mc_target)) {
      showNotification("Please provide the target motif file!", type = "error", duration = NULL)
    }
    # run
    mc_folder = file.path(tempdir(), paste("MotifComparison", as.numeric(Sys.time()), sep = "_"))
    rv$mc_results <- tryCatch({
      MotifComparison(source.motif = input$mc_source$datapath, target.motif = input$mc_target$datapath, tomtom.path = tomtom_path,
                      tomtom.paras = input$mc_other_paras, out.folder = mc_folder, show.html = FALSE)
    },
    error = function(e) {
      showNotification(paste0('There was an error in motif comparison: ', e), type = "error", duration = NULL)
      return(NULL)
    })
    # output
    output$mc_table <- DT::renderDataTable({
      withProgress(message = 'Loading in progress',
                   detail = 'This may take a while...', value = 1, {
                     DT::datatable(rv$mc_results,extensions = 'Buttons',
                                   options = list(
                                     pageLength = 10,
                                     lengthMenu = c(10, 20, 100),
                                     scrollX = FALSE,
                                     dom = 'lfrtipB',
                                     buttons = c('copy', 'csv', 'excel')
                                   ))})
    })
    # enriched motif
    output$mc_down <- downloadHandler(
      filename =  function() {
        'DEbPeak_motif_comparison_results.tar'
      },
      content = function(file) {
        tar(tarfile = file, files = mc_folder)
      }
    )
    remove_modal_spinner()
  })

  ###################################   Utils    ###################################
  ###################################     * Gene ID Conversion    ###################################
  # read count matrix for gene ID conversion
  ConvertFile=reactive({
    if(isTruthy(input$utils_convert_input)){
      count_data = read.table(input$utils_convert_input$datapath,header = T,sep = "\t", check.names = FALSE)
    }else{
      if(input$utils_convert_load_data == TRUE){
        count_file = file.path(volumes["example"],"debchip_count.txt")
        count_data = read.table(count_file,header = T,sep = "\t", check.names = FALSE)
      }else{
        showNotification("Please provide the file for gene ID conversion!", type = "error", duration = NULL)
        count_data = data.frame()
      }
    }
    output <- list(convert_data=count_data)
  })

  observeEvent(input$utils_convert_run,{
    show_modal_spinner(spin = "trinity-rings",
                       text = HTML("<span style='font-size:125%; font-family: sans-serif;'><br>Analysis in progress ...<br>This might take a while.<br>Please wait a minute.</span>"))
    if (isTruthy(input$utils_convert_gene_key)) {
      gene_key = input$utils_convert_gene_key
    }else{
      gene_key = NULL
    }
    if(!isTruthy(input$utils_target_gene_type)){
      showNotification("Please select the target gene ID types!", type = "error", duration = NULL)
    }
    if (!isTruthy(rv$org.list$OrgDB)) {
      showNotification("Please prepare genome and annotations (Configuration) first, require OrgDB!", type = "error", duration = NULL)
    }
    # get convert results
    rv$convert_res= tryCatch({
      IDConversion(df = ConvertFile()$convert_data, gene.type = input$utils_convert_gene_type, org.anno.list = rv$org.list, gene.key = gene_key,
                   data.type = input$utils_data_type, target.gene.type = input$utils_target_gene_type, sort.key = NULL)
    },
    error = function(e) {
      showNotification(paste0('There was an error in gene ID conversion: ', e), type = "error", duration = NULL)
      return(NULL)
    })
    # output convert results
    output$utils_convert_table <- DT::renderDataTable({
      withProgress(message = 'Loading in progress',
                   detail = 'This may take a while...', value = 1, {
                     DT::datatable(rv$convert_res,extensions = 'Buttons',
                                   options = list(
                                     pageLength = 10,
                                     lengthMenu = c(10, 20, 100),
                                     scrollX = FALSE,
                                     dom = 'lfrtipB',
                                     buttons = c('copy', 'csv', 'excel')
                                   ))})
    })
    output$utils_convert_table_down <- downloadHandler(
      filename =  function() {
        'DEbPeak_geneID_conversion.xlsx'
      },
      content = function(file) {
        openxlsx::write.xlsx(x = rv$convert_res, row.names=TRUE, file = file)
      }
    )

    remove_modal_spinner()
  })

  ###################################     * Count normalization    ###################################
  observeEvent(input$utils_normalize_run,{
    show_modal_spinner(spin = "trinity-rings",
                       text = HTML("<span style='font-size:125%; font-family: sans-serif;'><br>Analysis in progress ...<br>This might take a while.<br>Please wait a minute.</span>"))
    # check inputs
    if(isTruthy(input$utils_count_matrix_input)){
      count_file = input$utils_count_matrix_input$datapath
    }else{
      if(input$utils_normalize_load_data == TRUE){
        count_file = file.path(volumes["example"],"debchip_count.txt")
      }else{
        showNotification("Please upload the count matrix file!", type = "error", duration = NULL)
        count_file = NULL
      }
    }
    if(isTruthy(input$utils_sample_meta_input)){
      meta_file = input$utils_sample_meta_input$datapath
    }else{
      if(input$utils_normalize_load_data == TRUE){
        meta_file=file.path(volumes["example"],"debchip_meta.txt")
      }else{
        showNotification("Please upload the sample metadata file!", type = "error", duration = NULL)
        meta_file = NULL
      }
    }
    if (isTruthy(input$utils_sample_group_key)) {
      group_key = input$utils_sample_group_key
    }else{
      group_key = NULL
    }
    if(input$utils_normalize_method %in% c("RPKM", "TPM")){
      if (!isTruthy(rv$org.list$TxDb)) {
        showNotification("Please prepare genome and annotations (Configuration) first for RPKM/TPM, require TxDb!", type = "error", duration = NULL)
      }
    }
    # prepare dds
    dds = tryCatch({
      Load2DDS(meta.file = meta_file, group.key = group_key, count.file = count_file)
    },
    error = function(e) {
      showNotification(paste0('There was an error in preparing dds: ', e), type = "error", duration = NULL)
      return(NULL)
    })
    # get normalized results
    rv$norm_res = tryCatch({
      normalization_res = CountNormalization(daobj = dds, org.anno.list = rv$org.list, gene.length.file = NULL, norm.type = input$utils_normalize_method)
      # round the normalized counts
      round(normalization_res, 2)
    },
    error = function(e) {
      showNotification(paste0('There was an error in normalization: ', e), type = "error", duration = NULL)
      return(NULL)
    })
    # output normalized results
    output$utils_normalize_table <- DT::renderDataTable({
      withProgress(message = 'Loading in progress',
                   detail = 'This may take a while...', value = 0, {
                     DT::datatable(rv$norm_res,extensions = 'Buttons',
                                   options = list(
                                     pageLength = 10,
                                     lengthMenu = c(10, 20, 100),
                                     scrollX = FALSE,
                                     dom = 'lfrtipB',
                                     buttons = c('copy', 'csv', 'excel')
                                   ))})
    })
    output$utils_normalize_table_down <- downloadHandler(
      filename =  function() {
        paste('DEbPeak', input$utils_normalize_method, "normalized_counts.xlsx", sep = "_")
      },
      content = function(file) {
        openxlsx::write.xlsx(x = rv$norm_res, row.names=TRUE, file = file)
      }
    )

    remove_modal_spinner()
  })

  ###################################     * Enrichment Plot    ###################################
  observeEvent(input$utils_enrichplot_run,{
    show_modal_spinner(spin = "trinity-rings",
                       text = HTML("<span style='font-size:125%; font-family: sans-serif;'><br>Analysis in progress ...<br>This might take a while.<br>Please wait a minute.</span>"))
    # check inputs
    if(isTruthy(input$utils_enrichplot_fea_res)){
      fea_file = input$utils_enrichplot_fea_res$datapath
      fea_res = openxlsx::read.xlsx(xlsxFile = fea_file, check.names = FALSE)
    }else{
      if(input$utils_enrichplot_load_data == TRUE){
        fea_file = file.path(volumes["example"],"fea_viz.xlsx")
        fea_res = openxlsx::read.xlsx(xlsxFile = fea_file, check.names = FALSE)
      }else{
        showNotification("Please provide the file containing functional enrichment results!", type = "error", duration = NULL)
        fea_file = NULL
        fea_res = data.frame()
      }
    }
    # prepare signif
    if(input$utils_enrichplot_signif == "none"){
      enrich_signif = NULL
    }else{
      enrich_signif = input$utils_enrichplot_signif
    }
    # process color
    enrich_grad_color=unlist(lapply(strsplit(x=input$utils_enrichplot_grad_color,split = ","), function(x){gsub(pattern = " +",replacement = "",x=x)}))
    # create bar plot
    rv$enrich_bar_plot = tryCatch({
      EnrichPlot(fe.res = fea_res, signif = enrich_signif, show.num = input$utils_enrichplot_show_num, grad.col.vec = enrich_grad_color,
                 fill.color = input$utils_enrichplot_fill_color, str.width = input$utils_enrichplot_term_width, plot.type = "bar", save = FALSE)
    },
    error = function(e) {
      showNotification(paste0('There was an error in creating bar plot: ', e), type = "error", duration = NULL)
      return(NULL)
    })
    # create dot plot
    rv$enrich_dot_plot = tryCatch({
      EnrichPlot(fe.res = fea_res, signif = enrich_signif, show.num = input$utils_enrichplot_show_num, grad.col.vec = enrich_grad_color,
                 fill.color = input$utils_enrichplot_fill_color, str.width = input$utils_enrichplot_term_width, plot.type = "dot", save = FALSE)
    },
    error = function(e) {
      showNotification(paste0('There was an error in creating dot plot: ', e), type = "error", duration = NULL)
      return(NULL)
    })
    # output bar plot
    utils_enrichplot_bar_plot_w <- Waiter$new(id = "utils_enrichplot_bar_plot", html = spin_loader(), color = "white")
    output$utils_enrichplot_bar_plot <- renderPlot({
      utils_enrichplot_bar_plot_w$show()
      rv$enrich_bar_plot
    }, height = input$utils_enrichplot_bar_plot_height, width = input$utils_enrichplot_bar_plot_width)
    output$utils_enrichplot_bar_plot_down <- downloadHandler(
      filename =  function() {
        'DEbPeak_select_enrich_bar_plot.pdf'
      },
      content = function(file) {
        par(mar=c(1,1,1,1))
        pdf(file = file,width = input$utils_enrichplot_bar_plot_width/100,height = input$utils_enrichplot_bar_plot_height/100)
        print(rv$enrich_bar_plot)
        dev.off()
      }
    )
    # output dot plot
    utils_enrichplot_dot_plot_w <- Waiter$new(id = "utils_enrichplot_dot_plot", html = spin_loader(), color = "white")
    output$utils_enrichplot_dot_plot <- renderPlot({
      utils_enrichplot_dot_plot_w$show()
      rv$enrich_dot_plot
    }, height = input$utils_enrichplot_dot_plot_height, width = input$utils_enrichplot_dot_plot_width)
    output$utils_enrichplot_dot_plot_down <- downloadHandler(
      filename =  function() {
        'DEbPeak_select_enrich_dot_plot.pdf'
      },
      content = function(file) {
        par(mar=c(1,1,1,1))
        pdf(file = file,width = input$utils_enrichplot_dot_plot_width/100,height = input$utils_enrichplot_dot_plot_height/100)
        print(rv$enrich_dot_plot)
        dev.off()
      }
    )

    remove_modal_spinner()
  })

  ###################################   Peak data   ###################################
  LoadPeakInfo = reactive({
    if(input$peak_data_source == "Upload"){
      if(isTruthy(input$peak_input)){
        peak_files = input$peak_input$datapath
        if(length(peak_files) > 1){
          peak_data_list = lapply(1:nrow(input$peak_input), function(x) {
            x.df = ReadFilePeak(file.path = peak_files[x], data.type = "peak")
            if(nrow(x.df) > 0){
              x.overview = apply(x.df[1, ], 1, function(x) {paste(x, collapse = ",")}) %>% as.vector()
              x.num = nrow(x.df)
            }else{
              x.overview = ""
              x.num = 0
            }
            data.frame(File = input$peak_input$name[x], Overview = x.overview, Number = x.num)
          })
          peak_data = do.call(rbind, peak_data_list)
        }else{
          peak_data = ReadFilePeak(file.path = peak_files, data.type = "peak")
          peak_files = NULL
        }
      }else{
        if(input$peak_load_data == TRUE){
          peak_data = ReadFilePeak(file.path = file.path(volumes["example"],"debchip_peaks.bed"), data.type = "peak")
        }else{
          showNotification("Please use the example data or upload the peak files!", type = "error", duration = NULL)
          peak_data = data.frame()
        }
        peak_files = NULL
      }
    }else if(input$peak_data_source == "GEO"){
      if(isTruthy(input$peak_geo_supp_fr)){peak_geo_supp_fr = input$peak_geo_supp_fr} else{peak_geo_supp_fr = NULL}
      if(isTruthy(input$peak_geo_supp_ec)){peak_geo_supp_ec = as.vector(sapply(strsplit(input$peak_geo_supp_ec, ",")[[1]], function(x) {trimws(x)}))} else{peak_geo_supp_ec = ""}
      out_folder = file.path(tempdir(), paste("ParseGEOPeak", as.numeric(Sys.time()), sep = "_"))
      peak_geo = ParseGEOPeak(acce = trimws(input$peak_geo_acce), timeout = 3600000, supp.idx = input$peak_geo_supp_index, file.regex = peak_geo_supp_fr,
                              data.type = "peak", extra.cols = peak_geo_supp_ec, out.folder = out_folder, load2dds = FALSE)
      if(class(peak_geo) == "data.frame"){
        peak_data = peak_geo
        peak_files = NULL
      }else{
        peak_files = list.files(out_folder, full.names = TRUE)
        peak_data_list = lapply(peak_files, function(x) {
          x.df = ReadFilePeak(file.path = x, data.type = "peak", extra.cols = peak_geo_supp_ec)
          if(nrow(x.df) > 0){
            x.overview = apply(x.df[1, ], 1, function(x) {paste(x, collapse = ",")}) %>% as.vector()
            x.num = nrow(x.df)
          }else{
            x.overview = ""
            x.num = 0
          }
          data.frame(File = basename(x), Overview = x.overview, Number = x.num)
        })
        peak_data = do.call(rbind, peak_data_list)
      }
    }
    output <- list(peak_data = peak_data, peak_files = peak_files)
  })
  ###################################    * Upload peak sets    ###################################
  observeEvent(input$peak_upload_data,{
    rv$upload_peak_res = tryCatch({
      LoadPeakInfo()
    },
    error = function(e) {
      showNotification(paste0('There was an error in loading peak data: ', e), type = "error", duration = NULL)
      return(NULL)
    })
    # output count matrix
    output$data_peak_set <- DT::renderDataTable({
      withProgress(message = 'Loading in progress',
                   detail = 'This may take a while...', value = 1, {
                     DT::datatable(rv$upload_peak_res$peak_data,extensions = 'Buttons',
                                   options = list(
                                     pageLength = 10,
                                     lengthMenu = c(10, 20, 100),
                                     scrollX = FALSE,
                                     dom = 'lfrtipB',
                                     buttons = c('copy', 'csv', 'excel')
                                   ))})
    })
  })

  ###################################    * GEO peak sets    ###################################
  observeEvent(input$peak_geo_run,{
    show_modal_spinner(spin = "trinity-rings",
                       text = HTML("<span style='font-size:125%; font-family: sans-serif;'><br>Download GEO data in progress ...<br>This might take a while.<br>Please wait a minute.</span>"))
    # check inputs
    if(!isTruthy(input$peak_geo_acce)){
      showNotification("Please provide the GEO accession!", type = "error", duration = NULL)
    }
    rv$geo_peak_res = tryCatch({
      LoadPeakInfo()
    },
    error = function(e) {
      showNotification(paste0('There was an error in loading peak data from GEO: ', e), type = "error", duration = NULL)
      return(NULL)
    })
    # sample metadata
    Sys.setenv("VROOM_CONNECTION_SIZE" = 131072 * 600)
    rv$peak_geo_meta = tryCatch({
      ExtractGEOMeta(acce = trimws(input$peak_geo_acce))
    },
    error = function(e) {
      showNotification(paste0('There was an error in parsing GEO metadata: ', e), type = "error", duration = NULL)
      return(NULL)
    })
    # output count matrix
    output$peak_geo_set <- DT::renderDataTable({
      withProgress(message = 'Loading in progress',
                   detail = 'This may take a while...', value = 1, {
                     DT::datatable(rv$geo_peak_res$peak_data,extensions = 'Buttons',
                                   options = list(
                                     pageLength = 10,
                                     lengthMenu = c(10, 20, 100),
                                     scrollX = FALSE,
                                     dom = 'lfrtipB',
                                     buttons = c('copy', 'csv', 'excel')
                                   ))})
    })
    # write matrix to file
    output$peak_geo_matrix_down <- downloadHandler(
      filename =  function() {
       paste0('DEbPeak_', trimws(input$peak_geo_acce), '_peaks.xlsx')
      },
      content = function(file) {
        openxlsx::write.xlsx(x = rv$geo_peak_res$peak_data, row.names=TRUE, file = file, row.names = FALSE)
      }
    )
    # output raw sample metadata
    output$peak_geo_sample_meta_raw <- DT::renderDataTable({
      withProgress(message = 'Loading in progress',
                   detail = 'This may take a while...', value = 1, {
                     DT::datatable(rv$peak_geo_meta, extensions = 'Buttons',
                                   options = list(
                                     pageLength = 10,
                                     lengthMenu = c(10, 20, 100),
                                     scrollX = FALSE,
                                     dom = 'lfrtipB',
                                     buttons = c('copy', 'csv', 'excel')
                                   ))})
    })
    # write raw metadata to file
    output$peak_geo_sample_meta_raw_down <- downloadHandler(
      filename =  function() {
        paste0('DEbPeak_', trimws(input$peak_geo_acce), '_metadata.xlsx', row.names = FALSE)
      },
      content = function(file) {
        openxlsx::write.xlsx(x = rv$peak_geo_meta, row.names=TRUE, file = file)
      }
    )
    remove_modal_spinner()
  })

  ###################################     * Consensus peak    ###################################
  observeEvent(input$peak_cp_run,{
    show_modal_spinner(spin = "trinity-rings",
                       text = HTML("<span style='font-size:125%; font-family: sans-serif;'><br>Analysis in progress ...<br>This might take a while.<br>Please wait a minute.</span>"))
    # get peak
    peak_res = tryCatch({
      LoadPeakInfo()
    },
    error = function(e) {
      showNotification(paste0('There was an error in loading peak data: ', e), type = "error", duration = NULL)
      return(NULL)
    })
    if(is.null(peak_res$peak_files)){
      showNotification("There was only one peak file, skip consensus peak generation!", type = "message", duration = NULL)
      rv$peak_cp_res = peak_res$peak_data
    }else{
      rv$peak_cp_res = tryCatch({
        GetConsensusPeak(peak.file = peak_res$peak_files, mspc.path = mspc_path, rep.type = input$peak_cp_rep_type, stringency.threshold = input$peak_cp_st,
                         weak.threshold = input$peak_cp_wt, gamma = input$peak_cp_gamma, alpha = input$peak_cp_alpha, min.overlap.num = input$peak_cp_overlap,
                         multiple.intersections = input$peak_cp_mi, parallelism.degree = 1)
      },
      error = function(e) {
        showNotification(paste0('There was an error in consensus peak generation: ', e), type = "error", duration = NULL)
        return(NULL)
      })
    }
    # output normalized results
    output$peak_cp_table <- DT::renderDataTable({
      withProgress(message = 'Loading in progress',
                   detail = 'This may take a while...', value = 1, {
                     DT::datatable(rv$peak_cp_res,extensions = 'Buttons',
                                   options = list(
                                     pageLength = 10,
                                     lengthMenu = c(10, 20, 100),
                                     scrollX = FALSE,
                                     dom = 'lfrtipB',
                                     buttons = c('copy', 'csv', 'excel')
                                   ))})
    })
    output$peak_cp_table_down <- downloadHandler(
      filename =  function() {
        'DEbPeak_consensus_peaks.xlsx'
      },
      content = function(file) {
        write.xlsx(x = rv$peak_cp_res, row.names=TRUE, file = file, row.names = FALSE)
      }
    )

    remove_modal_spinner()
  })

  ###################################     * Peak profile    ###################################
  # Peak profile
  observeEvent(input$peak_pp_run,{
    show_modal_spinner(spin = "trinity-rings",
                       text = HTML("<span style='font-size:125%; font-family: sans-serif;'><br>Analysis in progress ...<br>This might take a while.<br>Please wait a minute.</span>"))
    # check the inputs
    if (!isTruthy(rv$peak_cp_res)) {
      showNotification("Please perform consensus peak generation first!", type = "error", duration = NULL)
    }
    if (!isTruthy(rv$org.list$TxDb)) {
      showNotification("Please prepare genome and annotations (Configuration) first, require TxDb!", type = "error", duration = NULL)
    }
    # deal with nbin
    if(input$peak_pp_nbin == 0){
      nbin = NULL
    }else{
      nbin = input$peak_pp_nbin
    }
    if(isTruthy(input$peak_pp_weight)){weight_col = input$peak_pp_weight} else{weight_col = NULL}

    # create peak profile
    rv$peak.profile = tryCatch({
      PeakProfile(peak.df = rv$peak_cp_res, org.anno.list = rv$org.list, weight.col = weight_col, up.dist = input$peak_pp_up_dist, down.dist = input$peak_pp_down_dist,
                  color = input$peak_pp_color, conf = input$peak_pp_conf, up.rel = input$peak_pp_up_rel, down.rel = input$peak_pp_down_rel, by = input$peak_pp_by,
                  region.type = input$peak_pp_region_type, nbin = nbin)
    },
    error = function(e) {
      showNotification(paste0('There was an error in peak profile: ', e), type = "error", duration = NULL)
      return(NULL)
    })
    # output heatmap of ChIP binding to TSS regions
    peak_pp_heatmap_plot_w <- Waiter$new(id = "peak_pp_heatmap_plot", html = spin_loader(), color = "white")
    output$peak_pp_heatmap_plot <- renderPlot({
      peak_pp_heatmap_plot_w$show()
      rv$peak.profile$peak.heatmap
    }, height = input$peak_pp_heatmap_plot_height, width = input$peak_pp_heatmap_plot_width)
    output$peak_pp_heatmap_plot_down <- downloadHandler(
      filename =  function() {
        'DEbPeak_peak_profile_heatmap_plot.pdf'
      },
      content = function(file) {
        par(mar=c(1,1,1,1))
        pdf(file = file,width = input$peak_pp_heatmap_plot_width/100,height = input$peak_pp_heatmap_plot_height/100)
        print(rv$peak.profile$peak.heatmap)
        dev.off()
      }
    )
    # output Average Profile of ChIP peaks binding to TSS region
    peak_pp_average_plot_w <- Waiter$new(id = "peak_pp_average_plot", html = spin_loader(), color = "white")
    output$peak_pp_average_plot <- renderPlot({
      peak_pp_average_plot_w$show()
      rv$peak.profile$avg.profile.plot
    }, height = input$peak_pp_average_plot_height, width = input$peak_pp_average_plot_width)
    output$peak_pp_average_plot_down <- downloadHandler(
      filename =  function() {
        'DEbPeak_peak_profile_average_plot.pdf'
      },
      content = function(file) {
        par(mar=c(1,1,1,1))
        pdf(file = file,width = input$peak_pp_average_plot_width/100,height = input$peak_pp_average_plot_height/100)
        print(rv$peak.profile$avg.profile.plot)
        dev.off()
      }
    )
    # Profile of ChIP peaks binding to different regions
    peak_pp_region_plot_w <- Waiter$new(id = "peak_pp_region_plot", html = spin_loader(), color = "white")
    output$peak_pp_region_plot <- renderPlot({
      peak_pp_region_plot_w$show()
      rv$peak.profile$peak.type.profile
    }, height = input$peak_pp_region_plot_height, width = input$peak_pp_region_plot_width)
    output$peak_pp_region_plot_down <- downloadHandler(
      filename =  function() {
        'DEbPeak_peak_profile_region_plot.pdf'
      },
      content = function(file) {
        par(mar=c(1,1,1,1))
        pdf(file = file,width = input$peak_pp_region_plot_width/100,height = input$peak_pp_region_plot_height/100)
        print(rv$peak.profile$peak.type.profile)
        dev.off()
      }
    )
    remove_modal_spinner()
  })

  ###################################     * Peak annotation    ###################################
  observeEvent(input$peak_pa_run,{
    show_modal_spinner(spin = "trinity-rings",
                       text = HTML("<span style='font-size:125%; font-family: sans-serif;'><br>Analysis in progress ...<br>This might take a while.<br>Please wait a minute.</span>"))
    # check the inputs
    if (!isTruthy(rv$peak_cp_res)) {
      showNotification("Please perform consensus peak generation first!", type = "error", duration = NULL)
    }
    if (!isTruthy(rv$org.list$TxDb)) {
      showNotification("Please prepare genome and annotations (Configuration) first, require TxDb!", type = "error", duration = NULL)
    }
    # annotation
    rv$peak.annotation = tryCatch({
      PeakAnno(peak.df = rv$peak_cp_res, org.anno.list = rv$org.list, up.dist = input$peak_pa_up_dist, down.dist = input$peak_pa_down_dist,
               peak.seqstyle = input$peak_pa_seq_type, txdb.seqstyle = input$peak_pa_txdb_seqtype)
    },
    error = function(e) {
      showNotification(paste0('There was an error in peak annotation: ', e), type = "error", duration = NULL)
      return(NULL)
    })
    # output peak annotation results
    output$peak_pa_anno_table <- DT::renderDataTable({
      withProgress(message = 'Loading in progress',
                   detail = 'This may take a while...', value = 1, {
                     DT::datatable(rv$peak.annotation$df,extensions = 'Buttons',
                                   options = list(
                                     pageLength = 10,
                                     lengthMenu = c(10, 20, 100),
                                     scrollX = FALSE,
                                     dom = 'lfrtipB',
                                     buttons = c('copy', 'csv', 'excel')
                                   ))})
    })
    output$peak_pa_anno_table_down <- downloadHandler(
      filename =  function() {
        'DEbPeak_consenesus_peak_annotation.xlsx'
      },
      content = function(file) {
        write.xlsx(x = rv$peak.annotation$df, row.names=TRUE, file = file, row.names = FALSE)
      }
    )
    # output genomic annotation distribution
    peak_pa_pie_plot_w <- Waiter$new(id = "peak_pa_pie_plot", html = spin_loader(), color = "white")
    output$peak_pa_pie_plot <- renderPlot({
      peak_pa_pie_plot_w$show()
      rv$peak.annotation$plots$pie
    }, height = input$peak_pa_pie_plot_height, width = input$peak_pa_pie_plot_width)
    output$peak_pa_pie_plot_down <- downloadHandler(
      filename =  function() {
        'DEbPeak_consenesus_peak_annotation_pie_plot.pdf'
      },
      content = function(file) {
        par(mar=c(1,1,1,1))
        pdf(file = file,width = input$peak_pa_pie_plot_width/100,height = input$peak_pa_pie_plot_height/100)
        print(rv$peak.annotation$plots$pie)
        dev.off()
      }
    )
    # output distribution of TF-binding loci relative to TSS
    peak_pa_distribution_plot_w <- Waiter$new(id = "peak_pa_distribution_plot", html = spin_loader(), color = "white")
    output$peak_pa_distribution_plot <- renderPlot({
      peak_pa_distribution_plot_w$show()
      rv$peak.annotation$plots$distribution
    }, height = input$peak_pa_distribution_plot_height, width = input$peak_pa_distribution_plot_width)
    output$peak_pa_distribution_plot_down <- downloadHandler(
      filename =  function() {
        'DEbPeak_consenesus_peak_annotation_distribution_plot.pdf'
      },
      content = function(file) {
        par(mar=c(1,1,1,1))
        pdf(file = file,width = input$peak_pa_distribution_plot_width/100,height = input$peak_pa_distribution_plot_height/100)
        print(rv$peak.annotation$plots$distribution)
        dev.off()
      }
    )
    # annotation overlap
    peak_pa_upset_plot_w <- Waiter$new(id = "peak_pa_upset_plot", html = spin_loader(), color = "white")
    output$peak_pa_upset_plot <- renderPlot({
      peak_pa_upset_plot_w$show()
      rv$peak.annotation$plots$upset
    }, height = input$peak_pa_upset_plot_height, width = input$peak_pa_upset_plot_width)
    output$peak_pa_upset_plot_down <- downloadHandler(
      filename =  function() {
        'DEbPeak_consenesus_peak_annotation_upset_plot.pdf'
      },
      content = function(file) {
        par(mar=c(1,1,1,1))
        pdf(file = file,width = input$peak_pa_upset_plot_width/100,height = input$peak_pa_upset_plot_height/100)
        print(rv$peak.annotation$plots$upset)
        dev.off()
      }
    )

    remove_modal_spinner()
  })

  ###################################  * Motif analysis  ###################################
  ###################################  ** Motif enrichment  ###################################
  # motif enrichment
  observeEvent(input$peak_me_run,{
    show_modal_spinner(spin = "trinity-rings",
                       text = HTML("<span style='font-size:125%; font-family: sans-serif;'><br>Analysis in progress ...<br>This might take a while.<br>Please wait a minute.</span>"))
    # check the inputs
    if (!isTruthy(rv$peak.annotation)) {
      showNotification("Please perform peak annotation first!", type = "error", duration = NULL)
    }
    peak_df = rv$peak.annotation$df %>%
      dplyr::filter(anno == input$peak_me_anno_key)
    peak_df = peak_df[, c("seqnames", "start", "end")]
    # run
    if(input$peak_me_method == "HOMER"){
      if(input$peak_me_genome == "custom"){
        if (!isTruthy(input$peak_me_genome_file)) {
          showNotification("Please provide the genome fasta file!", type = "error", duration = NULL)
        }
        genome_info = input$peak_me_genome_file$datapath
      }else{
        genome_info = input$peak_me_genome
      }
    }else{
      if (!isTruthy(input$peak_me_genome_file2)) {
        showNotification("Please provide the genome fasta file!", type = "error", duration = NULL)
      }
      if (!isTruthy(input$peak_me_motif_db)) {
        showNotification("Please provide the motif file!", type = "error", duration = NULL)
      }
      genome_info = input$peak_me_genome_file2$datapath
    }
    # run
    motif_tmpdir <- tempdir()
    if(input$peak_me_method == "HOMER"){
      motif_out_folder = file.path(motif_tmpdir, paste("HOMER_consensus", as.numeric(Sys.time()), sep = "_"))
      rv$peak_me_results <- tryCatch({
        MotifDiscovery(genome = genome_info, peak.df = peak_df,
                       method = "HOMER", method.path = homer_path, method.paras = input$peak_me_other_paras,
                       out.folder = motif_out_folder, show.html = FALSE)
      },
      error = function(e) {
        showNotification(paste0('There was an error in motif enrichment: ', e), type = "error", duration = NULL)
        return(NULL)
      })
    }else{
      motif_out_folder = file.path(motif_tmpdir, paste("MEMEChIP_consensus", as.numeric(Sys.time()), sep = "_"))
      rv$peak_me_results <- tryCatch({
        MotifDiscovery(genome = genome_info, peak.df = peak_df,
                       method = "MEMEChIP", method.path = memechip_path, method.paras = input$peak_me_other_paras, motif.db = input$peak_me_motif_db,
                       bedtools.path = bedtools_path, perl.lib.path = perl_lib_path, out.folder = motif_out_folder, show.html = FALSE)
      },
      error = function(e) {
        showNotification(paste0('There was an error in motif enrichment: ', e), type = "error", duration = NULL)
        return(NULL)
      })
    }
    # output
    output$peak_me_enriched_table <- DT::renderDataTable({
      withProgress(message = 'Loading in progress',
                   detail = 'This may take a while...', value = 1, {
                     DT::datatable(rv$peak_me_results,extensions = 'Buttons',
                                   options = list(
                                     pageLength = 10,
                                     lengthMenu = c(10, 20, 100),
                                     scrollX = FALSE,
                                     dom = 'lfrtipB',
                                     buttons = c('copy', 'csv', 'excel')
                                   ))})
    })
    # enriched motif
    output$peak_me_enriched_down <- downloadHandler(
      filename =  function() {
        paste('DEbPeak_consensus', input$peak_me_method, 'motif.tar', sep = "_")
      },
      content = function(file) {
        tar(tarfile = file,files = motif_out_folder)
      }
    )
    remove_modal_spinner()
  })

  ###################################  ** Motif comparison  ###################################
  observeEvent(input$peak_mc_run,{
    show_modal_spinner(spin = "trinity-rings",
                       text = HTML("<span style='font-size:125%; font-family: sans-serif;'><br>Analysis in progress ...<br>This might take a while.<br>Please wait a minute.</span>"))

    if (!isTruthy(input$peak_mc_source)) {
      showNotification("Please provide the source motif file!", type = "error", duration = NULL)
    }
    if (!isTruthy(input$peak_mc_target)) {
      showNotification("Please provide the target motif file!", type = "error", duration = NULL)
    }
    # run
    peak_mc_folder = file.path(tempdir(), paste("MotifComparison", as.numeric(Sys.time()), sep = "_"))
    rv$peak_mc_results <- tryCatch({
      MotifComparison(source.motif = input$peak_mc_source$datapath, target.motif = input$peak_mc_target$datapath, tomtom.path = tomtom_path,
                      tomtom.paras = input$peak_mc_other_paras, out.folder = peak_mc_folder, show.html = FALSE)
    },
    error = function(e) {
      showNotification(paste0('There was an error in motif comparison: ', e), type = "error", duration = NULL)
      return(NULL)
    })
    # output
    output$peak_mc_table <- DT::renderDataTable({
      withProgress(message = 'Loading in progress',
                   detail = 'This may take a while...', value = 1, {
                     DT::datatable(rv$peak_mc_results,extensions = 'Buttons',
                                   options = list(
                                     pageLength = 10,
                                     lengthMenu = c(10, 20, 100),
                                     scrollX = FALSE,
                                     dom = 'lfrtipB',
                                     buttons = c('copy', 'csv', 'excel')
                                   ))})
    })
    # enriched motif
    output$peak_mc_down <- downloadHandler(
      filename =  function() {
        'DEbPeak_motif_comparison_results.tar'
      },
      content = function(file) {
        tar(tarfile = file, files = peak_mc_folder)
      }
    )
    remove_modal_spinner()
  })

  ###################################  Infer TFs (RNA-seq)  ###################################
  ###################################  * TF enrichment  ###################################
  observeEvent(input$rna_tf_run,{
    show_modal_spinner(spin = "trinity-rings",
                       text = HTML("<span style='font-size:125%; font-family: sans-serif;'><br>Analysis in progress ...<br>This might take a while.<br>Please wait a minute.</span>"))
    # check the inputs
    if(input$rna_tf_method %in% c("ChEA3", "BART2")){
      if (!isTruthy(rv$org.list$OrgDB)) {
        showNotification("Please prepare genome and annotations (Configuration) first, require OrgDB!", type = "error", duration = NULL)
      }
      org_list = rv$org.list
    }else{
      org_list = NULL
    }
    # genes
    if(isTruthy(input$rna_tf_gene)){
      rna_tf_gf = input$rna_tf_gene$datapath
      genes_df = read.table(rna_tf_gf, sep = "\t")
      genes_vec = genes_df[, 1]
    }else{
      if(input$rna_tf_load_data == TRUE){
        rna_tf_gf = file.path(volumes["example"],"TF_enrichment_genes.txt")
        genes_df = read.table(rna_tf_gf, sep = "\t")
        genes_vec = genes_df[, 1]
      }else{
        showNotification("Please provide the gene file!", type = "error", duration = NULL)
        genes_vec = NULL
      }
    }
    # control genes
    if(input$rna_tf_method == "TFEA.ChIP"){
      if(isTruthy(input$rna_tf_control_gene)){
        rna_tf_cgf = input$rna_tf_control_gene$datapath
        ctrl_genes_df = read.table(rna_tf_cgf, sep = "\t")
        ctrl_genes = ctrl_genes_df[, 1]
      }else{
        if(input$rna_tf_load_data == TRUE){
          rna_tf_cgf = file.path(volumes["example"],"TF_enrichment_control_genes.txt")
          ctrl_genes_df = read.table(rna_tf_cgf, sep = "\t")
          ctrl_genes = ctrl_genes_df[, 1]
        }else{
          showNotification("Please provide the control gene file!", type = "error", duration = NULL)
          ctrl_genes = NULL
        }
      }
    }else{
      ctrl_genes = NULL
    }
    # options
    if(input$rna_tf_filter == 0){
      rna_tf_filter = NULL
    }else{
      rna_tf_filter = input$rna_tf_filter
    }
    # label TFs
    if(isTruthy(input$rna_tf_vis_label)){
      label_tfs = unlist(lapply(strsplit(x=input$rna_tf_vis_label,split = ","), function(x){gsub(pattern = " +",replacement = "",x=x)}))
    }else{
      label_tfs = NULL
    }
    # run enrichment
    rv$rna_tf_res <- tryCatch({
      InferRegulator(genes = genes_vec, org.anno.list = org_list, control.genes = ctrl_genes,
                     method = input$rna_tf_method, projet.name = "DEbPeak",
                     library = input$rna_tf_library, bart2.path = bart2_path, filter.threshold = rna_tf_filter)
    },
    error = function(e) {
      showNotification(paste0('There was an error in TF enrichment: ', e), type = "error", duration = NULL)
      return(NULL)
    })
    # visualize
    rv$rna_tf_vis <- tryCatch({
      RegulatorPlot(infer.res = rv$rna_tf_res, method = input$rna_tf_method,
                    point.alpha = input$rna_tf_vis_alpha,
                    label.tf = label_tfs, label.color = input$rna_tf_vis_color)
    },
    error = function(e) {
      showNotification(paste0('There was an error in visualizing TF enrichment results: ', e), type = "error", duration = NULL)
      return(NULL)
    })
    rv$rna_tf_vis_i <- tryCatch({
      RegulatorPloti(infer.res = rv$rna_tf_res, method = input$rna_tf_method,
                     point.alpha = input$rna_tf_vis_alpha)
    },
    error = function(e) {
      showNotification(paste0('There was an error in visualizing TF enrichment results (interactive): ', e), type = "error", duration = NULL)
      return(NULL)
    })

    # output
    output$rna_tf_table <- DT::renderDataTable({
      withProgress(message = 'Loading in progress',
                   detail = 'This may take a while...', value = 1, {
                     DT::datatable(rv$rna_tf_res,extensions = 'Buttons',
                                   options = list(
                                     pageLength = 10,
                                     lengthMenu = c(10, 20, 100),
                                     scrollX = FALSE,
                                     dom = 'lfrtipB',
                                     buttons = c('copy', 'csv', 'excel')
                                   ))})
    })
    output$rna_tf_table_down <- downloadHandler(
      filename =  function() {
        paste('DEbPeak', input$rna_tf_method, "TF_enrichment.xlsx", sep = "_")
      },
      content = function(file) {
        openxlsx::write.xlsx(x = rv$rna_tf_res, row.names=FALSE, file = file, row.names = FALSE)
      }
    )
    # interactive
    rna_tf_plot_i_w <- Waiter$new(id = "rna_tf_plot_i", html = spin_loader(), color = "white")
    output$rna_tf_plot_i <- renderPlotly({
      rna_tf_plot_i_w$show()
      rv$rna_tf_vis_i
    })
    # plot
    rna_tf_plot_w <- Waiter$new(id = "rna_tf_plot", html = spin_loader(), color = "white")
    output$rna_tf_plot <- renderPlot({
      rna_tf_plot_w$show()
      rv$rna_tf_vis
    }, height = input$rna_tf_vis_height, width = input$rna_tf_vis_width)
    output$rna_tf_plot_down <- downloadHandler(
      filename =  function() {
        paste('DEbPeak', input$rna_tf_method, "TF_enrichment_plot.pdf", sep = "_")
      },
      content = function(file) {
        par(mar=c(1,1,1,1))
        pdf(file = file,width = input$rna_tf_vis_width/100,height = input$rna_tf_vis_height/100)
        print(rv$rna_tf_vis)
        dev.off()
      }
    )

    remove_modal_spinner()
  })
  ###################################  * Motif enrichment  ###################################
  observeEvent(input$rna_tf_me_run,{
    show_modal_spinner(spin = "trinity-rings",
                       text = HTML("<span style='font-size:125%; font-family: sans-serif;'><br>Analysis in progress ...<br>This might take a while.<br>Please wait a minute.</span>"))
    # check the inputs
    if (!isTruthy(rv$org.list$TxDb) || !isTruthy(rv$org.list$BSgenome)) {
      showNotification("Please prepare genome and annotations (Configuration) first, require TxDb and BSgenome!", type = "error", duration = NULL)
    }
    # genes
    if(isTruthy(input$rna_tf_me_gene)){
      rna_tf_me_gf = input$rna_tf_me_gene$datapath
      genes_df = read.table(rna_tf_me_gf, sep = "\t")
      genes_vec = genes_df[, 1]
    }else{
      if(input$rna_tf_me_load_data == TRUE){
        rna_tf_me_gf = file.path(volumes["example"],"Genes_for_motif_enrichment_and_targets.txt")
        genes_df = read.table(rna_tf_me_gf, sep = "\t")
        genes_vec = genes_df[, 1]
      }else{
        showNotification("Please provide the gene file!", type = "error", duration = NULL)
        genes_vec = NULL
      }
    }
    # genome
    if(input$rna_tf_me_method == "HOMER"){
      if(input$rna_tf_me_genome == "custom"){
        if (!isTruthy(input$rna_tf_me_genome_file)) {
          showNotification("Please provide the genome fasta file!", type = "error", duration = NULL)
        }
        genome_info = input$rna_tf_me_genome_file$datapath
      }else{
        genome_info = input$rna_tf_me_genome
      }
    }else{
      if (!isTruthy(input$rna_tf_me_genome_file2)) {
        showNotification("Please provide the genome fasta file!", type = "error", duration = NULL)
      }
      if (!isTruthy(input$rna_tf_me_motif_db)) {
        showNotification("Please provide the motif file!", type = "error", duration = NULL)
      }
      genome_info = input$rna_tf_me_genome_file2$datapath
    }
    # run
    motif_tmpdir <- tempdir()
    if(input$rna_tf_me_method == "HOMER"){
      motif_out_folder = file.path(motif_tmpdir, paste("HOMER_MD4RNA", as.numeric(Sys.time()), sep = "_"))
      rv$rna_tf_me_results <- tryCatch({
        MD4RNA(genes = genes_vec, org.anno.list = rv$org.list, genome = genome_info, up.dist = input$rna_tf_me_up_dist, down.dist = input$rna_tf_me_down_dist,
               method = "HOMER", method.path = homer_path, method.paras = input$rna_tf_me_other_paras, out.folder = motif_out_folder, show.html = FALSE)
      },
      error = function(e) {
        showNotification(paste0('There was an error in motif enrichment: ', e), type = "error", duration = NULL)
        return(NULL)
      })
    }else{
      motif_out_folder = file.path(motif_tmpdir, paste("MEMEChIP_MD4RNA", as.numeric(Sys.time()), sep = "_"))
      rv$rna_tf_me_results <- tryCatch({
        MD4RNA(genes = genes_vec, org.anno.list = rv$org.list, genome = genome_info, up.dist = input$rna_tf_me_up_dist, down.dist = input$rna_tf_me_down_dist,
               method = "MEMEChIP", method.path = memechip_path, method.paras = input$rna_tf_me_other_paras, motif.db = input$rna_tf_me_motif_db,
               bedtools.path = bedtools_path, perl.lib.path = perl_lib_path, out.folder = motif_out_folder, show.html = FALSE)
      },
      error = function(e) {
        showNotification(paste0('There was an error in motif enrichment: ', e), type = "error", duration = NULL)
        return(NULL)
      })
    }
    # output
    output$rna_tf_me_enriched_table <- DT::renderDataTable({
      withProgress(message = 'Loading in progress',
                   detail = 'This may take a while...', value = 1, {
                     DT::datatable(rv$rna_tf_me_results,extensions = 'Buttons',
                                   options = list(
                                     pageLength = 10,
                                     lengthMenu = c(10, 20, 100),
                                     scrollX = FALSE,
                                     dom = 'lfrtipB',
                                     buttons = c('copy', 'csv', 'excel')
                                   ))})
    })
    # enriched motif
    output$rna_tf_me_enriched_down <- downloadHandler(
      filename =  function() {
        paste('DEbPeak_MD4RNA', input$rna_tf_me_method, 'motif.tar', sep = "_")
      },
      content = function(file) {
        tar(tarfile = file,files = motif_out_folder)
      }
    )
    remove_modal_spinner()
  })

  ###################################  Infer targets (RNA-seq)  ###################################
  ###################################  * Infer  ###################################
  observeEvent(input$rna_tg_run,{
    show_modal_spinner(spin = "trinity-rings",
                       text = HTML("<span style='font-size:125%; font-family: sans-serif;'><br>Analysis in progress ...<br>This might take a while.<br>Please wait a minute.</span>"))
    # check the inputs
    if (!isTruthy(rv$org.list$TxDb) || !isTruthy(rv$org.list$BSgenome)) {
      showNotification("Please prepare genome and annotations (Configuration) first, require TxDb and BSgenome!", type = "error", duration = NULL)
    }
    # genes
    if(isTruthy(input$rna_tg_gene)){
      rna_tg_gf = input$rna_tg_gene$datapath
      genes_df = read.table(rna_tg_gf, sep = "\t")
      genes_vec = genes_df[, 1]
    }else{
      if(input$rna_tg_load_data == TRUE){
        rna_tg_gf = file.path(volumes["example"],"Genes_for_motif_enrichment_and_targets.txt")
        genes_df = read.table(rna_tg_gf, sep = "\t")
        genes_vec = genes_df[, 1]
      }else{
        showNotification("Please provide the gene file!", type = "error", duration = NULL)
        genes_vec = NULL
      }
    }
    # prepare motifs
    if(input$rna_tg_motif_source == 'JASPAR'){
      if(isTruthy(input$rna_tg_motif_id)){
        motif_list = tryCatch({
          PrepareMotif(source = "JASPAR", JASPAR.db = "JASPAR2020::JASPAR2020", motif.id = input$rna_tg_motif_id)
        },
        error = function(e) {
          showNotification(paste0('There was an error in preparing motif from JASPAR: ', e), type = "error", duration = NULL)
          return(NULL)
        })
      }else{
        showNotification("Please provide the motif ID!", type = "error", duration = NULL)
        motif_list = NULL
      }
    }else{
      if(isTruthy(input$rna_tg_motif_regex)){
        motif_list = tryCatch({
          all.am = PrepareMotif(source = "chromVARmotifs", set.name = input$rna_tg_motif_source)
          use.idx = grep(pattern = input$rna_tg_motif_regex, x = names(all.am), ignore.case = TRUE)
          all.am[use.idx]
        },
        error = function(e) {
          showNotification(paste0('There was an error in preparing motif from chromVARmotifs: ', e), type = "error", duration = NULL)
          return(NULL)
        })
      }else{
        showNotification("Please provide the motif regex!", type = "error", duration = NULL)
        motif_list = NULL
      }
    }
    # infer targets
    rv$rna_tg_res <- tryCatch({
      MapGene2Motif(genes = genes_vec, motif.list = motif_list, org.anno.list = rv$org.list, up.dist = input$rna_tg_up_dist, down.dist = input$rna_tg_down_dist, pvalue = input$rna_tg_pvalue)
    },
    error = function(e) {
      showNotification(paste0('There was an error in target inference: ', e), type = "error", duration = NULL)
      return(NULL)
    })
    # output
    output$rna_tg_table <- DT::renderDataTable({
      withProgress(message = 'Loading in progress',
                   detail = 'This may take a while...', value = 1, {
                     DT::datatable(rv$rna_tg_res,extensions = 'Buttons',
                                   options = list(
                                     pageLength = 10,
                                     lengthMenu = c(10, 20, 100),
                                     scrollX = FALSE,
                                     dom = 'lfrtipB',
                                     buttons = c('copy', 'csv', 'excel')
                                   ))})
    })
    output$rna_tg_table_down <- downloadHandler(
      filename =  function() {
        'DEbPeak_rnaseq_infer_targets.xlsx'
      },
      content = function(file) {
        openxlsx::write.xlsx(x = rv$rna_tg_res, row.names=FALSE, file = file, row.names = FALSE)
      }
    )

    if(input$rna_tg_motif_source != 'JASPAR'){
      updateSelectInput(session, "rna_tg_go_motif", choices=unique(rv$rna_tg_res$motif))
    }

    remove_modal_spinner()
  })

  ###################################  * FEA  ###################################
  observeEvent(input$rna_tg_fea_run,{
    show_modal_spinner(spin = "trinity-rings",
                       text = HTML("<span style='font-size:125%; font-family: sans-serif;'><br>Analysis in progress ...<br>This might take a while.<br>Please wait a minute.</span>"))
    # check inputs
    if (!isTruthy(rv$rna_tg_res)) {
      showNotification("Please infer targets first!", type = "error", duration = NULL)
    }
    if (!isTruthy(rv$org.list$OrgDB)) {
      showNotification("Please prepare genome and annotations (Configuration) first, require OrgDB!", type = "error", duration = NULL)
    }
    if(input$rna_tg_motif_source == 'JASPAR'){
      gene_vec = rv$rna_tg_res$gene_id
      reg = gsub("[^\\p{L}\\p{N}_]", "_", unique(rv$rna_tg_res$motif), perl = TRUE)
    }else{
      gene_vec = rv$rna_tg_res[rv$rna_tg_res$motif == input$rna_tg_go_motif, "gene_id"]
      reg = gsub("[^\\p{L}\\p{N}_]", "_", unique(input$rna_tg_go_motif), perl = TRUE)
    }
    # run
    rv$rna_tg_fea_res = tryCatch({
      SingleFE(genes = gene_vec, out.folder = NULL, regulation = reg, org.anno.list = rv$org.list, gene.type = input$rna_tg_go_gene_type,
               enrich.type = "GO", go.type = input$rna_tg_go_type, enrich.pvalue = input$rna_tg_go_enrich_pvalue, enrich.qvalue = input$rna_tg_go_enrich_qvalue,
               padj.method = input$rna_tg_go_padj_method, show.term = input$rna_tg_go_show_term, str.width = input$rna_tg_go_term_width, save = FALSE)
    },
    error = function(e) {
      showNotification(paste0('There was an error in GO enrichment: ', e), type = "error", duration = NULL)
      return(NULL)
    })
    # table
    output$rna_tg_go_table <- DT::renderDataTable({
      withProgress(message = 'Loading in progress',
                   detail = 'This may take a while...', value = 1, {
                     DT::datatable(rv$rna_tg_fea_res$GO$table, extensions = 'Buttons',
                                   options = list(
                                     pageLength = 10,
                                     lengthMenu = c(10, 20, 100),
                                     scrollX = FALSE,
                                     dom = 'lfrtipB',
                                     buttons = c('copy', 'csv', 'excel')
                                   ))})
    })
    output$rna_tg_go_table_down <- downloadHandler(
      filename =  function() {
        paste('DEbPeak_rna_infer_targets', reg, "GO_results.xlsx", sep = "_")
      },
      content = function(file) {
        openxlsx::write.xlsx(x = rv$rna_tg_fea_res$GO$table, row.names=TRUE, file = file)
      }
    )
    # plot
    rna_tg_go_plot_w <- Waiter$new(id = "rna_tg_go_plot", html = spin_loader(), color = "white")
    output$rna_tg_go_plot <- renderPlot({
      rna_tg_go_plot_w$show()
      rv$rna_tg_fea_res$GO$plot
    }, height = input$rna_tg_go_plot_height, width = input$rna_tg_go_plot_width)
    output$rna_tg_go_plot_down <- downloadHandler(
      filename =  function() {
        paste('DEbPeak_rna_infer_targets', reg, "GO_results.pdf", sep = "_")
      },
      content = function(file) {
        par(mar=c(1,1,1,1))
        pdf(file = file,width = input$rna_tg_go_plot_width/100,height = input$rna_tg_go_plot_height/100)
        print(rv$rna_tg_fea_res$GO$plot)
        dev.off()
      }
    )

    remove_modal_spinner()
  })

  ###################################  Infer GRN (RNA-seq)  ###################################
  ###################################  * Preprocessing  ###################################
  # update group information
  RNAGRNMetaInfo = reactive({
    # sample metadata
    if(isTruthy(input$rna_grn_meta)){
      rna_grn_sf = input$rna_grn_meta$datapath
      rna_grn_meta = read.table(file = rna_grn_sf, header = TRUE, sep = "\t")
    }else{
      if(input$rna_grn_pp_load_data == TRUE){
        rna_grn_sf = file.path(volumes["example"],"GRN_RNA_meta.txt")
        rna_grn_meta = read.table(file = rna_grn_sf, header = TRUE, sep = "\t")
      }else{
        showNotification("Please provide the sample metadata file!", type = "error", duration = NULL)
        rna_grn_sf = NULL
        rna_grn_meta = data.frame()
      }
    }
    output <- list(meta_data=rna_grn_meta, meta_file = rna_grn_sf)
  })
  observe({
    updateSelectInput(session, "rna_grn_group_key", choices=colnames(RNAGRNMetaInfo()$meta_data))
    updateSelectInput(session, "rna_grn_batch", choices=colnames(RNAGRNMetaInfo()$meta_data))
    updateSelectInput(session, "wgcna_trait_col", choices=colnames(RNAGRNMetaInfo()$meta_data))
  })

  observeEvent(input$rna_grn_pp_run,{
    show_modal_spinner(spin = "trinity-rings",
                       text = HTML("<span style='font-size:125%; font-family: sans-serif;'><br>Analysis in progress ...<br>This might take a while.<br>Please wait a minute.</span>"))
    # count matrix file
    if(isTruthy(input$rna_grn_cnt)){
      rna_grn_cf = input$rna_grn_cnt$datapath
    }else{
      if(input$rna_grn_pp_load_data == TRUE){
        rna_grn_cf = file.path(volumes["example"],"GRN_RNA_rawCount_symbol.txt")
      }else{
        showNotification("Please provide the count matrix file!", type = "error", duration = NULL)
        rna_grn_cf = NULL
      }
    }
    if(input$rna_grn_rpca_method == "none"){
      outlier_flag = FALSE
      rna_grn_rpca_method = "PcaGrid"
    }else{
      outlier_flag = TRUE
      rna_grn_rpca_method = input$rna_grn_rpca_method
    }
    if(input$rna_grn_batch == input$rna_grn_group_key){
      rna_grn_batch = NULL
    }else{
      rna_grn_batch = input$rna_grn_batch
    }
    # preprocessing
    if(input$rna_grn_cnt_type == 'raw'){
      rna_grn_pp_res_list = tryCatch({
        PP4GRN(meta.file = RNAGRNMetaInfo()$meta_file, group.key = input$rna_grn_group_key, count.file = rna_grn_cf, count.type = 'raw',
               outlier.detection = outlier_flag, rpca.method = rna_grn_rpca_method, rpca.pc.num = input$rna_grn_compute_pc, batch = rna_grn_batch,
               gene.count.filter = input$rna_grn_gene_count, transform.method = input$rna_grn_transform_method, gene.frac.filter = input$rna_grn_gene_frac,
               gene.var.filter = input$rna_grn_gene_var, sample.frac.filter = input$rna_grn_sam_frac, return.raw = FALSE)
      },
      error = function(e) {
        showNotification(paste0('There was an error in preprocessing the count matrix: ', e), type = "error", duration = NULL)
        return(NULL)
      })
      rv$rna_grn_pp_res$mat = rna_grn_pp_res_list$mat
      rv$rna_grn_pp_res$plots = rna_grn_pp_res_list
      rv$rna_grn_pp_res$plots$mat = NULL
      # cpm
      rna_grn_cpm_w <- Waiter$new(id = "rna_grn_cpm", html = spin_loader(), color = "white")
      output$rna_grn_cpm <- renderPlot({
        rna_grn_cpm_w$show()
        rv$rna_grn_pp_res$plots$CPM
      }, height = input$rna_grn_cpm_plot_height, width = input$rna_grn_cpm_plot_width)
      output$rna_grn_cpm_down <- downloadHandler(
        filename =  function() {
          'DEbPeak_grn_preprocessing_cpm_plot.pdf'
        },
        content = function(file) {
          par(mar=c(1,1,1,1))
          pdf(file = file,width = input$rna_grn_cpm_plot_width/100,height = input$rna_grn_cpm_plot_height/100)
          print(rv$rna_grn_pp_res$plots$CPM)
          dev.off()
        }
      )
      # saturation
      rna_grn_saturation_w <- Waiter$new(id = "rna_grn_saturation", html = spin_loader(), color = "white")
      output$rna_grn_saturation <- renderPlot({
        rna_grn_saturation_w$show()
        rv$rna_grn_pp_res$plots$Saturation
      }, height = input$rna_grn_saturation_plot_height, width = input$rna_grn_saturation_plot_width)
      output$rna_grn_saturation_down <- downloadHandler(
        filename =  function() {
          'DEbPeak_grn_preprocessing_saturation_plot.pdf'
        },
        content = function(file) {
          par(mar=c(1,1,1,1))
          pdf(file = file,width = input$rna_grn_saturation_plot_width/100,height = input$rna_grn_saturation_plot_height/100)
          print(rv$rna_grn_pp_res$plots$Saturation)
          dev.off()
        }
      )
      # clustering
      rna_grn_clustering_w <- Waiter$new(id = "rna_grn_clustering", html = spin_loader(), color = "white")
      output$rna_grn_clustering <- renderPlot({
        rna_grn_clustering_w$show()
        rv$rna_grn_pp_res$plots$SampleCorrelation
      }, height = input$rna_grn_clustering_plot_height, width = input$rna_grn_clustering_plot_width)
      output$rna_grn_clustering_down <- downloadHandler(
        filename =  function() {
          'DEbPeak_grn_preprocessing_sample_plot.pdf'
        },
        content = function(file) {
          par(mar=c(1,1,1,1))
          pdf(file = file,width = input$rna_grn_clustering_plot_width/100,height = input$rna_grn_clustering_plot_height/100)
          print(rv$rna_grn_pp_res$plots$SampleCorrelation)
          dev.off()
        }
      )
      # pca
      rna_grn_pca_w <- Waiter$new(id = "rna_grn_pca", html = spin_loader(), color = "white")
      output$rna_grn_pca <- renderPlot({
        rna_grn_pca_w$show()
        rv$rna_grn_pp_res$plots$PCA
      }, height = input$rna_grn_pca_plot_height, width = input$rna_grn_pca_plot_width)
      output$rna_grn_pca_down <- downloadHandler(
        filename =  function() {
          'DEbPeak_grn_preprocessing_pca_plot.pdf'
        },
        content = function(file) {
          par(mar=c(1,1,1,1))
          pdf(file = file,width = input$rna_grn_pca_plot_width/100,height = input$rna_grn_pca_plot_height/100)
          print(rv$rna_grn_pp_res$plots$PCA)
          dev.off()
        }
      )
      # mat
      output$rna_grn_trans_table <- DT::renderDataTable({
        withProgress(message = 'Loading in progress',
                     detail = 'This may take a while...', value = 1, {
                       DT::datatable(rv$rna_grn_pp_res$mat, extensions = 'Buttons',
                                     options = list(
                                       pageLength = 10,
                                       lengthMenu = c(10, 20, 100),
                                       scrollX = FALSE,
                                       dom = 'lfrtipB',
                                       buttons = c('copy', 'csv', 'excel')
                                     ))})
      })
      output$rna_grn_trans_table_down <- downloadHandler(
        filename =  function() {
          'DEbPeak_grn_preprocessing_transform_mat.xlsx'
        },
        content = function(file) {
          openxlsx::write.xlsx(x = rv$rna_grn_pp_res$mat, file = file)
        }
      )
    }else{
      rv$rna_grn_pp_res$mat = tryCatch({
        PP4GRN(meta.file = RNAGRNMetaInfo()$meta_file, group.key = input$rna_grn_group_key, count.file = rna_grn_cf, count.type = 'normalized',
               gene.count.filter = input$rna_grn_gene_count, gene.frac.filter = input$rna_grn_gene_frac,
               gene.var.filter = input$rna_grn_gene_var, sample.frac.filter = input$rna_grn_sam_frac)
      },
      error = function(e) {
        showNotification(paste0('There was an error in preprocessing the count matrix: ', e), type = "error", duration = NULL)
        return(NULL)
      })
      # output
      output$rna_grn_norm_table <- DT::renderDataTable({
        withProgress(message = 'Loading in progress',
                     detail = 'This may take a while...', value = 1, {
                       DT::datatable(rv$rna_grn_pp_res$mat, extensions = 'Buttons',
                                     options = list(
                                       pageLength = 10,
                                       lengthMenu = c(10, 20, 100),
                                       scrollX = FALSE,
                                       dom = 'lfrtipB',
                                       buttons = c('copy', 'csv', 'excel')
                                     ))})
      })
      output$rna_grn_norm_table_down <- downloadHandler(
        filename =  function() {
          'DEbPeak_grn_preprocessing_norm_filtered_mat.xlsx'
        },
        content = function(file) {
          openxlsx::write.xlsx(x = rv$rna_grn_pp_res$mat, file = file)
        }
      )
    }

    remove_modal_spinner()
  })
  ###################################  * GENIE3/ARACNe-AP/ARACNe  ###################################
  ###################################  ** infer  ###################################
  observeEvent(input$rna_grn_infer_run,{
    show_modal_spinner(spin = "trinity-rings",
                       text = HTML("<span style='font-size:125%; font-family: sans-serif;'><br>Analysis in progress ...<br>This might take a while.<br>Please wait a minute.</span>"))
    # check inputs
    if (!isTruthy(rv$rna_grn_pp_res$mat)) {
      showNotification("Please run preprocessing first!", type = "error", duration = NULL)
    }
    if(input$rna_grn_infer_top == 0){
      select_top = NULL
    }else{
      select_top = input$rna_grn_infer_top
    }
    if(input$rna_grn_infer_consolidate_correction == "true"){
      consolidate_correction = TRUE
    }else{
      consolidate_correction = FALSE
    }
    # TF file
    if(isTruthy(input$rna_grn_infer_tf)){
      rna_grn_tf = input$rna_grn_infer_tf$datapath
      tf_df = read.table(rna_grn_tf, sep = "\t")
      tf_vec = tf_df[, 1]
    }else{
      if(input$rna_grn_infer_load_data == TRUE){
        rna_grn_tf = file.path(volumes["example"],"GRN_RNA_TF.txt")
        tf_df = read.table(rna_grn_tf, sep = "\t")
        tf_vec = tf_df[, 1]
      }else{
        showNotification("Please provide the TF file!", type = "error", duration = NULL)
        tf_vec = NULL
      }
    }
    valid.genes = intersect(rownames(rv$rna_grn_pp_res$mat), tf_vec)
    if(length(valid.genes) == 0){
      showNotification("There is no overlap between TFs and the genes in count matrix, please check the gene ID type!", type = "error", duration = NULL)
    }
    # run
    if(input$rna_grn_infer_method == "GENIE3"){
      rv$rna_grn_infer_res = tryCatch({
        InferGRN(count.mat = rv$rna_grn_pp_res$mat, regulators = tf_vec, method = "GENIE3", nCores = input$rna_grn_infer_thread,
                 select.top = select_top, select.threshold = input$rna_grn_infer_threshold)
      },
      error = function(e) {
        showNotification(paste0('There was an error in GRN inference using GENIE3: ', e), type = "error", duration = NULL)
        return(NULL)
      })
    }else if (input$rna_grn_infer_method == "ARACNe"){
      rv$rna_grn_infer_res = tryCatch({
        InferGRN(count.mat = rv$rna_grn_pp_res$mat, regulators = tf_vec, method = "ARACNe", eps = input$rna_grn_infer_eps,
                 select.top = select_top, select.threshold = input$rna_grn_infer_threshold)
      },
      error = function(e) {
        showNotification(paste0('There was an error in GRN inference using ARACNe: ', e), type = "error", duration = NULL)
        return(NULL)
      })
    }else{
      aracneap_folder = file.path(tempdir(), paste("ARACNeAP", as.numeric(Sys.time()), sep = "_"))
      rv$rna_grn_infer_res = tryCatch({
        InferGRN(count.mat = rv$rna_grn_pp_res$mat, regulators = tf_vec, method = "ARACNe-AP", java.path = java_path,
                 out.folder = aracneap_folder, mi.pvalue = input$rna_grn_infer_mipvalue, bootstrap.num = input$rna_grn_infer_bootstrap,
                 consolidate.pvalue = input$rna_grn_infer_consolidate_pvalue, consolidate.correction = consolidate_correction,
                 threads = input$rna_grn_infer_thread, select.top = select_top, select.threshold = input$rna_grn_infer_threshold)
      },
      error = function(e) {
        showNotification(paste0('There was an error in GRN inference using ARACNe-AP: ', e), type = "error", duration = NULL)
        return(NULL)
      })
    }
    # output
    output$rna_grn_infer_table <- DT::renderDataTable({
      withProgress(message = 'Loading in progress',
                   detail = 'This may take a while...', value = 1, {
                     DT::datatable(rv$rna_grn_infer_res, extensions = 'Buttons',
                                   options = list(
                                     pageLength = 10,
                                     lengthMenu = c(10, 20, 100),
                                     scrollX = FALSE,
                                     dom = 'lfrtipB',
                                     buttons = c('copy', 'csv', 'excel')
                                   ))})
    })
    output$rna_grn_infer_table_down <- downloadHandler(
      filename =  function() {
        paste('DEbPeak_grn', input$rna_grn_infer_method, "res.xlsx", sep = "_")
      },
      content = function(file) {
        openxlsx::write.xlsx(x = rv$rna_grn_infer_res, row.names=FALSE, file = file)
      }
    )

    remove_modal_spinner()
  })

  ############################  ** TF-target network  ############################
  observeEvent(input$rna_grn_infer_viz_run,{
    show_modal_spinner(spin = "trinity-rings",
                       text = HTML("<span style='font-size:125%; font-family: sans-serif;'><br>Analysis in progress ...<br>This might take a while.<br>Please wait a minute.</span>"))
    # check inputs
    if (!isTruthy(rv$rna_grn_infer_res)) {
      showNotification("Please run GRN inference first!", type = "error", duration = NULL)
    }
    if(isTruthy(input$rna_grn_infer_viz_subset)){
      viz_subset = unlist(lapply(strsplit(x=input$rna_grn_infer_viz_subset,split = ","), function(x){gsub(pattern = " +",replacement = "",x=x)}))
    }else{
      viz_subset = NULL
    }
    if(isTruthy(input$rna_grn_infer_viz_label)){
      viz_label = unlist(lapply(strsplit(x=input$rna_grn_infer_viz_label,split = ","), function(x){gsub(pattern = " +",replacement = "",x=x)}))
    }else{
      viz_label = NULL
    }
    node_color = unlist(lapply(strsplit(x=input$rna_grn_infer_viz_nc,split = ","), function(x){gsub(pattern = " +",replacement = "",x=x)}))
    node_size = unlist(lapply(strsplit(x=input$rna_grn_infer_viz_ns,split = ","), function(x){gsub(pattern = " +",replacement = "",x=x)})) %>% as.numeric()
    rv$rna_grn_infer_viz_res = tryCatch({
      GRNPlot(grn.res = rv$rna_grn_infer_res, method = input$rna_grn_infer_method,
              subset.genes = viz_subset, weight.threshold = input$rna_grn_infer_viz_threshold,
              show.labels = viz_label, layout = input$rna_grn_infer_viz_layout,
              edge.width = input$rna_grn_infer_viz_ew, edge.color = input$rna_grn_infer_viz_ec, edge.alpha = input$rna_grn_infer_viz_ea,
              node.size.vec = node_size, node.color.vec = node_color, node.alpha = input$rna_grn_infer_viz_na,
              node.label.size = input$rna_grn_infer_viz_nls, node.label.color = input$rna_grn_infer_viz_nlc, node.label.len = input$rna_grn_infer_viz_nll)
    },
    error = function(e) {
      showNotification(paste0('There was an error in visualizing GRN inference results: ', e), type = "error", duration = NULL)
      return(NULL)
    })
    # output
    rna_grn_infer_viz_plot_w <- Waiter$new(id = "rna_grn_infer_viz_plot", html = spin_loader(), color = "white")
    output$rna_grn_infer_viz_plot <- renderPlot({
      rna_grn_infer_viz_plot_w$show()
      rv$rna_grn_infer_viz_res
    }, height = input$rna_grn_infer_viz_height, width = input$rna_grn_infer_viz_width)
    output$rna_grn_infer_viz_plot_down <- downloadHandler(
      filename =  function() {
        paste('DEbPeak_grn', input$rna_grn_infer_method, "plot.pdf", sep = "_")
      },
      content = function(file) {
        par(mar=c(1,1,1,1))
        pdf(file = file,width = input$rna_grn_infer_viz_width/100,height = input$rna_grn_infer_viz_height/100)
        print(rv$rna_grn_infer_viz_res)
        dev.off()
      }
    )

    remove_modal_spinner()
  })

  ###################################  * WGCNA  ###################################
  ParseOtherParas <- function(s) {
    s <- trimws(s)
    if (s == "") return(list())
    exprs <- tryCatch(rlang::parse_exprs(s),
                      error = function(e) stop(conditionMessage(e)))
    if (!all(vapply(exprs, rlang::is_call, logical(1), name = "=")))
      stop("The other parameters should be 'name = value' format")
    set_names(
      lapply(exprs, function(e) eval(e[[3]])),
      vapply(exprs, function(e) rlang::as_string(e[[2]]), "")
    )
  }
  ###################################  ** infer  ###################################
  observeEvent(input$wgcna_run,{
    show_modal_spinner(spin = "trinity-rings",
                       text = HTML("<span style='font-size:125%; font-family: sans-serif;'><br>Analysis in progress ...<br>This might take a while.<br>Please wait a minute.</span>"))
    # check inputs
    if (!isTruthy(rv$rna_grn_pp_res$mat)) {
      showNotification("Please run preprocessing first!", type = "error", duration = NULL)
    }
    if(isTruthy(input$wgcna_trait_col)){
      wgcna_trait_col = input$wgcna_trait_col
      if(length(wgcna_trait_col) > 1){
        wgcna_trait_col_used = paste(wgcna_trait_col, collapse = " + ")
      }else{
        wgcna_trait_col_used = wgcna_trait_col
      }
      wgcna_trait_formula = as.formula(paste0("~ 0 + ", wgcna_trait_col_used))
      trait_mat = as.data.frame(stats::model.matrix(wgcna_trait_formula, data = RNAGRNMetaInfo()$meta_data))
    }else{
      showNotification(paste0('Please select the Trait column to perform module-trait association analysis: ', e), type = "error", duration = NULL)
      trait_mat = NULL
      wgcna_trait_col = NULL
    }
    if(input$wgcna_soft_threshold == 0){
      wgcna_soft_threshold = NULL
    }else{
      wgcna_soft_threshold = input$wgcna_soft_threshold
    }
    wgcna_power_vec = eval(parse(text = input$wgcna_power_vec))
    if(isTruthy(input$wgcna_other_paras)){
      wgcna_other_paras = tryCatch({
        ParseOtherParas(input$wgcna_other_paras)
      },
      error = function(e) {
        showNotification(paste0('There was an error in parsing other parameters: ', e), type = "error", duration = NULL)
        return(NULL)
      })
    }else{
      wgcna_other_paras = NULL
    }
    if(is.null(wgcna_other_paras)){
      rv$wgcna_res = tryCatch({
        RunWGCNA(count.mat = rv$rna_grn_pp_res$mat, soft.threshold = wgcna_soft_threshold, power.vec = wgcna_power_vec, Rsquared.cut = input$wgcna_rsquared,
                 cor.method = input$wgcna_cor_method, net.type = input$wgcna_net_type, trait.mat = trait_mat, trait.col = NULL)
      },
      error = function(e) {
        showNotification(paste0('There was an error in WGCNA: ', e), type = "error", duration = NULL)
        return(NULL)
      })
    }else{
      rv$wgcna_res = tryCatch({
        exec(RunWGCNA, count.mat = rv$rna_grn_pp_res$mat, soft.threshold = wgcna_soft_threshold, power.vec = wgcna_power_vec, Rsquared.cut = input$wgcna_rsquared,
             cor.method = input$wgcna_cor_method, net.type = input$wgcna_net_type, trait.mat = trait_mat, trait.col = NULL, !!!wgcna_other_paras)
      },
      error = function(e) {
        showNotification(paste0('There was an error in WGCNA: ', e), type = "error", duration = NULL)
        return(NULL)
      })
    }
    # module eigengene plot
    if(is.null(wgcna_trait_col)){
      showNotification(paste0('Please select the Trait column to visualize module eigengenes across traits: ', e), type = "error", duration = NULL)
      me_plot = ggplot() +
        theme_void() +
        geom_text(aes(0, 0, label = "N/A")) +
        xlab(NULL)
    }else{
      if(length(wgcna_trait_col) > 1){
        me_plot_list = lapply(wgcna_trait_col, function(x){
          tryCatch({
            MEPlot(wgcna.res = rv$wgcna_res, trait.df = RNAGRNMetaInfo()$meta_data, trait.col = x, module.vec = NULL,
                   type = input$wgcna_me_plot_type, fill.color.vec = NULL, scale = TRUE)
          },
          error = function(e) {
            showNotification(paste0('There was an error in WGCNA: ', e), type = "error", duration = NULL)
            ggplot() +
              theme_void() +
              geom_text(aes(0, 0, label = "N/A")) +
              xlab(NULL)
          })
        })
        me_plot = patchwork::wrap_plots(me_plot_list)
      }else{
        me_plot = tryCatch({
          MEPlot(wgcna.res = rv$wgcna_res, trait.df = RNAGRNMetaInfo()$meta_data, trait.col = wgcna_trait_col, module.vec = NULL,
                 type = input$wgcna_me_plot_type, fill.color.vec = NULL, scale = TRUE)
        },
        error = function(e) {
          showNotification(paste0('There was an error in WGCNA: ', e), type = "error", duration = NULL)
          ggplot() +
            theme_void() +
            geom_text(aes(0, 0, label = "N/A")) +
            xlab(NULL)
        })
      }
    }
    rv$wgcna_res$MEPlot = me_plot
    # output
    if(input$wgcna_soft_threshold == 0){
      # soft threshold
      wgcna_soft_threshold_plot_w <- Waiter$new(id = "wgcna_soft_threshold_plot", html = spin_loader(), color = "white")
      output$wgcna_soft_threshold_plot <- renderPlot({
        wgcna_soft_threshold_plot_w$show()
        rv$wgcna_res$sft.threshold.plot
      }, height = input$wgcna_soft_threshold_height, width = input$wgcna_soft_threshold_width)
      output$wgcna_soft_threshold_plot_down <- downloadHandler(
        filename =  function() {
          'DEbPeak_wgcna_soft_threshold_plot.pdf'
        },
        content = function(file) {
          par(mar=c(1,1,1,1))
          pdf(file = file,width = input$wgcna_soft_threshold_width/100,height = input$wgcna_soft_threshold_height/100)
          print(rv$wgcna_res$sft.threshold.plot)
          dev.off()
        }
      )
    }
    # module size
    output$wgcna_module_size_table <- DT::renderDataTable({
      withProgress(message = 'Loading in progress',
                   detail = 'This may take a while...', value = 1, {
                     DT::datatable(rv$wgcna_res$net.stat$module.gene.stat, extensions = 'Buttons',
                                   options = list(
                                     pageLength = 10,
                                     lengthMenu = c(10, 20, 100),
                                     scrollX = FALSE,
                                     dom = 'lfrtipB',
                                     buttons = c('copy', 'csv', 'excel')
                                   ))})
    })
    output$wgcna_module_size_table_down <- downloadHandler(
      filename =  function() {
        'DEbPeak_wgcna_module_size.xlsx'
      },
      content = function(file) {
        openxlsx::write.xlsx(x = rv$wgcna_res$net.stat$module.gene.stat, row.names=FALSE, file = file)
      }
    )
    # module gene
    output$wgcna_module_genes_table <- DT::renderDataTable({
      withProgress(message = 'Loading in progress',
                   detail = 'This may take a while...', value = 1, {
                     DT::datatable(rv$wgcna_res$module.gene.df, extensions = 'Buttons',
                                   options = list(
                                     pageLength = 10,
                                     lengthMenu = c(10, 20, 100),
                                     scrollX = FALSE,
                                     dom = 'lfrtipB',
                                     buttons = c('copy', 'csv', 'excel')
                                   ))})
    })
    output$wgcna_module_genes_table_down <- downloadHandler(
      filename =  function() {
        'DEbPeak_wgcna_module_gene.xlsx'
      },
      content = function(file) {
        openxlsx::write.xlsx(x = rv$wgcna_res$module.gene.df, row.names=FALSE, file = file)
      }
    )
    # module cor plot
    wgcna_module_cor_plot_w <- Waiter$new(id = "wgcna_module_cor_plot", html = spin_loader(), color = "white")
    output$wgcna_module_cor_plot <- renderPlot({
      wgcna_module_cor_plot_w$show()
      rv$wgcna_res$net.stat$MEs.cor.heatmap
    }, height = input$wgcna_module_cor_height, width = input$wgcna_module_cor_width)
    output$wgcna_module_cor_plot_down <- downloadHandler(
      filename =  function() {
        'DEbPeak_wgcna_module_correlation_plot.pdf'
      },
      content = function(file) {
        par(mar=c(1,1,1,1))
        pdf(file = file,width = input$wgcna_module_cor_width/100,height = input$wgcna_module_cor_height/100)
        print(rv$wgcna_res$net.stat$MEs.cor.heatmap)
        dev.off()
      }
    )
    # module size plot
    wgcna_module_size_plot_w <- Waiter$new(id = "wgcna_module_size_plot", html = spin_loader(), color = "white")
    output$wgcna_module_size_plot <- renderPlot({
      wgcna_module_size_plot_w$show()
      rv$wgcna_res$net.stat$module.gene.stat.plot
    }, height = input$wgcna_module_size_height, width = input$wgcna_module_size_width)
    output$wgcna_module_size_plot_down <- downloadHandler(
      filename =  function() {
        'DEbPeak_wgcna_module_size_plot.pdf'
      },
      content = function(file) {
        par(mar=c(1,1,1,1))
        pdf(file = file,width = input$wgcna_module_size_width/100,height = input$wgcna_module_size_height/100)
        print(rv$wgcna_res$net.stat$module.gene.stat.plot)
        dev.off()
      }
    )
    # module eigengene plot
    wgcna_me_plot_w <- Waiter$new(id = "wgcna_me_plot", html = spin_loader(), color = "white")
    output$wgcna_me_plot <- renderPlot({
      wgcna_me_plot_w$show()
      rv$wgcna_res$MEPlot
    }, height = input$wgcna_module_eigengene_height, width = input$wgcna_module_eigengene_width)
    output$wgcna_me_plot_down <- downloadHandler(
      filename =  function() {
        'DEbPeak_wgcna_module_eigengene_plot.pdf'
      },
      content = function(file) {
        par(mar=c(1,1,1,1))
        pdf(file = file,width = input$wgcna_module_eigengene_width/100,height = input$wgcna_module_eigengene_height/100)
        print(rv$wgcna_res$MEPlot)
        dev.off()
      }
    )
    # module-trait
    if(!is.null(trait_mat)){
      # module-trait pcc
      output$wgcna_mt_pcc_table <- DT::renderDataTable({
        withProgress(message = 'Loading in progress',
                     detail = 'This may take a while...', value = 1, {
                       DT::datatable(rv$wgcna_res$module.trait$module.trait.pcc, extensions = 'Buttons',
                                     options = list(
                                       pageLength = 10,
                                       lengthMenu = c(10, 20, 100),
                                       scrollX = FALSE,
                                       dom = 'lfrtipB',
                                       buttons = c('copy', 'csv', 'excel')
                                     ))})
      })
      output$wgcna_mt_pcc_table_down <- downloadHandler(
        filename =  function() {
          'DEbPeak_wgcna_module_trait_pcc.xlsx'
        },
        content = function(file) {
          openxlsx::write.xlsx(x = rv$wgcna_res$module.trait$module.trait.pcc, file = file)
        }
      )
      # module-trait pcc pvalue
      output$wgcna_mt_pccp_table <- DT::renderDataTable({
        withProgress(message = 'Loading in progress',
                     detail = 'This may take a while...', value = 1, {
                       DT::datatable(rv$wgcna_res$module.trait$module.trait.pvalue, extensions = 'Buttons',
                                     options = list(
                                       pageLength = 10,
                                       lengthMenu = c(10, 20, 100),
                                       scrollX = FALSE,
                                       dom = 'lfrtipB',
                                       buttons = c('copy', 'csv', 'excel')
                                     ))})
      })
      output$wgcna_mt_pccp_table_down <- downloadHandler(
        filename =  function() {
          'DEbPeak_wgcna_module_trait_pcc_pvalue.xlsx'
        },
        content = function(file) {
          openxlsx::write.xlsx(x = rv$wgcna_res$module.trait$module.trait.pvalue, file = file)
        }
      )
      # module-trait association
      wgcna_mt_ass_plot_w <- Waiter$new(id = "wgcna_mt_ass_plot", html = spin_loader(), color = "white")
      output$wgcna_mt_ass_plot <- renderPlot({
        wgcna_mt_ass_plot_w$show()
        rv$wgcna_res$module.trait$module.trait.plot
      }, height = input$wgcna_module_trait_height, width = input$wgcna_module_trait_width)
      output$wgcna_mt_ass_plot_down <- downloadHandler(
        filename =  function() {
          'DEbPeak_wgcna_module_trait_association_plot.pdf'
        },
        content = function(file) {
          par(mar=c(1,1,1,1))
          pdf(file = file,width = input$wgcna_module_trait_width/100,height = input$wgcna_module_trait_height/100)
          print(rv$wgcna_res$module.trait$module.trait.plot)
          dev.off()
        }
      )
    }

    updateSelectInput(session, "wgcna_go_module", choices=setdiff(unique(rv$wgcna_res$module.gene.df$Module), "MEgrey"))
    updateSelectInput(session, "wgcna_e2c_module", choices=setdiff(unique(rv$wgcna_res$module.gene.df$Module), "MEgrey"))
    updateSelectInput(session, "wgcna_inte_module", choices=setdiff(unique(rv$wgcna_res$module.gene.df$Module), "MEgrey"))
    updateSelectInput(session, "wgcna_viz_module", choices=setdiff(unique(rv$wgcna_res$module.gene.df$Module), "MEgrey"))

    remove_modal_spinner()
  })

  ###################################  ** hub genes  ###################################
  observeEvent(input$wgcna_hub_run,{
    show_modal_spinner(spin = "trinity-rings",
                       text = HTML("<span style='font-size:125%; font-family: sans-serif;'><br>Analysis in progress ...<br>This might take a while.<br>Please wait a minute.</span>"))
    # check inputs
    if (!isTruthy(rv$wgcna_res)) {
      showNotification("Please run WGCNA first!", type = "error", duration = NULL)
    }
    mm.connectivity.gs = rv$wgcna_res$mm.connectivity.gs
    connectivity.threshold = input$wgcna_connect_threshold
    mm.threshold = input$wgcna_mm_threshold
    mm.pvalue.threshold = input$wgcna_mm_pvalue_threshold
    # filter hub genes
    if (connectivity.threshold == 0) {
      mm.connectivity.gs.filtered <- mm.connectivity.gs
    } else if (connectivity.threshold >= 1) {
      mm.connectivity.gs.filtered <- mm.connectivity.gs %>%
        tibble::rownames_to_column(var = "Gene") %>%
        dplyr::group_by(.data[["Module"]]) %>%
        dplyr::arrange(desc(.data[["kWithin"]])) %>%
        dplyr::top_n(connectivity.threshold, wt = .data[["kWithin"]]) %>%
        tibble::column_to_rownames(var = "Gene")
    } else if (connectivity.threshold < 1) {
      mm.connectivity.gs.filtered <- mm.connectivity.gs %>%
        tibble::rownames_to_column(var = "Gene") %>%
        dplyr::group_by(.data[["Module"]]) %>%
        dplyr::arrange(desc(.data[["kWithin"]])) %>%
        dplyr::top_frac(connectivity.threshold, wt = .data[["kWithin"]]) %>%
        tibble::column_to_rownames(var = "Gene")
    }
    if (mm.threshold == 0) {
      mm.connectivity.gs.filtered <- mm.connectivity.gs.filtered
    } else {
      mm.connectivity.gs.filtered <- mm.connectivity.gs.filtered %>%
        dplyr::filter(abs(ModuleMembership) >= mm.threshold)
    }
    if (mm.pvalue.threshold == 0) {
      mm.connectivity.gs.filtered <- mm.connectivity.gs.filtered
    } else {
      mm.connectivity.gs.filtered <- mm.connectivity.gs.filtered %>%
        dplyr::filter(ModuleMembership.pvalue <= mm.pvalue.threshold)
    }
    rv$wgcna_hub_genes = mm.connectivity.gs.filtered
    # MM & Connectivity & Gene significance
    output$wgcna_mm_connect_gs_table <- DT::renderDataTable({
      withProgress(message = 'Loading in progress',
                   detail = 'This may take a while...', value = 1, {
                     DT::datatable(rv$wgcna_res$mm.connectivity.gs, extensions = 'Buttons',
                                   options = list(
                                     pageLength = 10,
                                     lengthMenu = c(10, 20, 100),
                                     scrollX = FALSE,
                                     dom = 'lfrtipB',
                                     buttons = c('copy', 'csv', 'excel')
                                   ))})
    })
    output$wgcna_mm_connect_gs_table_down <- downloadHandler(
      filename =  function() {
        'DEbPeak_wgcna_mm_connectivity_gs.xlsx'
      },
      content = function(file) {
        openxlsx::write.xlsx(x = rv$wgcna_res$mm.connectivity.gs, file = file)
      }
    )
    # Hub genes
    output$wgcna_hub_genes_table <- DT::renderDataTable({
      withProgress(message = 'Loading in progress',
                   detail = 'This may take a while...', value = 1, {
                     DT::datatable(rv$wgcna_hub_genes, extensions = 'Buttons',
                                   options = list(
                                     pageLength = 10,
                                     lengthMenu = c(10, 20, 100),
                                     scrollX = FALSE,
                                     dom = 'lfrtipB',
                                     buttons = c('copy', 'csv', 'excel')
                                   ))})
    })
    output$wgcna_hub_genes_table_down <- downloadHandler(
      filename =  function() {
        'DEbPeak_wgcna_hub_genes.xlsx'
      },
      content = function(file) {
        openxlsx::write.xlsx(x = rv$wgcna_hub_genes, file = file)
      }
    )

    remove_modal_spinner()
  })

  ###################################  ** FEA  ###################################
  observeEvent(input$wgcna_fea_run,{
    show_modal_spinner(spin = "trinity-rings",
                       text = HTML("<span style='font-size:125%; font-family: sans-serif;'><br>Analysis in progress ...<br>This might take a while.<br>Please wait a minute.</span>"))
    # check inputs
    if (!isTruthy(rv$wgcna_res)) {
      showNotification("Please run WGCNA first!", type = "error", duration = NULL)
    }
    if (!isTruthy(rv$org.list$OrgDB)) {
      showNotification("Please prepare genome and annotations (Configuration) first, require OrgDB!", type = "error", duration = NULL)
    }
    module_gene_df = rv$wgcna_res$module.gene.df
    gene_vec = module_gene_df[module_gene_df$Module == input$wgcna_go_module, "Gene"]
    # run
    rv$wgcna_fea_res = tryCatch({
      SingleFE(genes = gene_vec, out.folder = NULL, regulation = input$wgcna_go_module, org.anno.list = rv$org.list, gene.type = input$wgcna_go_gene_type,
               enrich.type = "GO", go.type = input$wgcna_go_type, enrich.pvalue = input$wgcna_go_enrich_pvalue, enrich.qvalue = input$wgcna_go_enrich_qvalue,
               padj.method = input$wgcna_go_padj_method, show.term = input$wgcna_go_show_term, str.width = input$wgcna_go_term_width, save = FALSE)
    },
    error = function(e) {
      showNotification(paste0('There was an error in GO enrichment: ', e), type = "error", duration = NULL)
      return(NULL)
    })
    # table
    output$wgcna_go_table <- DT::renderDataTable({
      withProgress(message = 'Loading in progress',
                   detail = 'This may take a while...', value = 1, {
                     DT::datatable(rv$wgcna_fea_res$GO$table, extensions = 'Buttons',
                                   options = list(
                                     pageLength = 10,
                                     lengthMenu = c(10, 20, 100),
                                     scrollX = FALSE,
                                     dom = 'lfrtipB',
                                     buttons = c('copy', 'csv', 'excel')
                                   ))})
    })
    output$wgcna_go_table_down <- downloadHandler(
      filename =  function() {
        paste('DEbPeak_wgcna', input$wgcna_go_module, "GO_results.xlsx", sep = "_")
      },
      content = function(file) {
        openxlsx::write.xlsx(x = rv$wgcna_fea_res$GO$table, row.names=TRUE, file = file)
      }
    )
    # plot
    wgcna_go_plot_w <- Waiter$new(id = "wgcna_go_plot", html = spin_loader(), color = "white")
    output$wgcna_go_plot <- renderPlot({
      wgcna_go_plot_w$show()
      rv$wgcna_fea_res$GO$plot
    }, height = input$wgcna_go_plot_height, width = input$wgcna_go_plot_width)
    output$wgcna_go_plot_down <- downloadHandler(
      filename =  function() {
        paste('DEbPeak_wgcna', input$wgcna_go_module, "GO_results.pdf", sep = "_")
      },
      content = function(file) {
        par(mar=c(1,1,1,1))
        pdf(file = file,width = input$wgcna_go_plot_width/100,height = input$wgcna_go_plot_height/100)
        print(rv$wgcna_fea_res$GO$plot)
        dev.off()
      }
    )

    remove_modal_spinner()
  })

  ############################  ** network  ############################
  observeEvent(input$wgcna_viz_run,{
    show_modal_spinner(spin = "trinity-rings",
                       text = HTML("<span style='font-size:125%; font-family: sans-serif;'><br>Analysis in progress ...<br>This might take a while.<br>Please wait a minute.</span>"))
    # check inputs
    if (!isTruthy(rv$wgcna_res)) {
      showNotification("Please run WGCNA first!", type = "error", duration = NULL)
    }
    # export to igraph
    rv$wgcna_e2i_res = tryCatch({
      ExportWGCNANetwork(wgcna.res = rv$wgcna_res, module.vec = input$wgcna_viz_module,
                         out.to = "igraph", threshold = input$wgcna_viz_threshold)
    },
    error = function(e) {
      showNotification(paste0('There was an error in exporting to igraph: ', e), type = "error", duration = NULL)
      return(NULL)
    })
    if(isTruthy(input$wgcna_viz_subset)){
      viz_subset = unlist(lapply(strsplit(x=input$wgcna_viz_subset,split = ","), function(x){gsub(pattern = " +",replacement = "",x=x)}))
    }else{
      viz_subset = NULL
    }
    if(isTruthy(input$wgcna_viz_label)){
      viz_label = unlist(lapply(strsplit(x=input$wgcna_viz_label,split = ","), function(x){gsub(pattern = " +",replacement = "",x=x)}))
    }else{
      viz_label = NULL
    }
    if(isTruthy(input$wgcna_viz_tf)){
      tf_vec = unlist(lapply(strsplit(x=input$wgcna_viz_tf,split = ","), function(x){gsub(pattern = " +",replacement = "",x=x)}))
    }else{
      tf_vec = NULL
    }
    node_color = unlist(lapply(strsplit(x=input$wgcna_viz_nc,split = ","), function(x){gsub(pattern = " +",replacement = "",x=x)}))
    node_size = unlist(lapply(strsplit(x=input$wgcna_viz_ns,split = ","), function(x){gsub(pattern = " +",replacement = "",x=x)})) %>% as.numeric()
    rv$wgcna_viz_res = tryCatch({
      GRNPlot(grn.res = rv$wgcna_e2i_res$OutData[[input$wgcna_viz_module]], method = "WGCNA",
              subset.genes = viz_subset, weight.threshold = 0,
              tf.vec = tf_vec, show.labels = viz_label, layout = input$wgcna_viz_layout,
              edge.width = input$wgcna_viz_ew, edge.color = input$wgcna_viz_ec, edge.alpha = input$wgcna_viz_ea,
              node.size.vec = node_size, node.color.vec = node_color, node.alpha = input$wgcna_viz_na,
              node.label.size = input$wgcna_viz_nls, node.label.color = input$wgcna_viz_nlc, node.label.len = input$wgcna_viz_nll)
    },
    error = function(e) {
      showNotification(paste0('There was an error in visualizing WGCNA results: ', e), type = "error", duration = NULL)
      return(NULL)
    })
    # output
    wgcna_viz_plot_w <- Waiter$new(id = "wgcna_viz_plot", html = spin_loader(), color = "white")
    output$wgcna_viz_plot <- renderPlot({
      wgcna_viz_plot_w$show()
      rv$wgcna_viz_res
    }, height = input$wgcna_viz_height, width = input$wgcna_viz_width)
    output$wgcna_viz_plot_down <- downloadHandler(
      filename =  function() {
        paste('DEbPeak_wgcna', input$wgcna_viz_module, "plot.pdf", sep = "_")
      },
      content = function(file) {
        par(mar=c(1,1,1,1))
        pdf(file = file,width = input$wgcna_viz_width/100,height = input$wgcna_viz_height/100)
        print(rv$wgcna_viz_res)
        dev.off()
      }
    )

    remove_modal_spinner()
  })

  ###################################  ** export to cytoscape  ###################################
  observeEvent(input$wgcna_e2c_run,{
    show_modal_spinner(spin = "trinity-rings",
                       text = HTML("<span style='font-size:125%; font-family: sans-serif;'><br>Analysis in progress ...<br>This might take a while.<br>Please wait a minute.</span>"))
    # check inputs
    if (!isTruthy(rv$wgcna_res)) {
      showNotification("Please run WGCNA first!", type = "error", duration = NULL)
    }
    # export
    out_folder = file.path(tempdir(), paste("WGCNAExport", as.numeric(Sys.time()), sep = "_"))
    rv$wgcna_e2c_res = tryCatch({
      ExportWGCNANetwork(wgcna.res = rv$wgcna_res, module.vec = input$wgcna_e2c_module,
                         out.to = "cytoscape", out.folder = out_folder, threshold = input$wgcna_e2c_threshold)
    },
    error = function(e) {
      showNotification(paste0('There was an error in exporting to Cytoscape: ', e), type = "error", duration = NULL)
      return(NULL)
    })
    # edge
    output$wgcna_e2c_edge_table <- DT::renderDataTable({
      withProgress(message = 'Loading in progress',
                   detail = 'This may take a while...', value = 1, {
                     DT::datatable(rv$wgcna_e2c_res$OutData[[input$wgcna_e2c_module]][["edgeData"]], extensions = 'Buttons',
                                   options = list(
                                     pageLength = 10,
                                     lengthMenu = c(10, 20, 100),
                                     scrollX = FALSE,
                                     dom = 'lfrtipB',
                                     buttons = c('copy', 'csv', 'excel')
                                   ))})
    })
    output$wgcna_e2c_edge_table_down <- downloadHandler(
      filename =  function() {
        paste('DEbPeak_wgcna', input$wgcna_e2c_module, "cytoscape_edgeData.xlsx", sep = "_")
      },
      content = function(file) {
        openxlsx::write.xlsx(x = rv$wgcna_e2c_res$OutData[[input$wgcna_e2c_module]][["edgeData"]], row.names=FALSE, file = file)
      }
    )
    # node
    output$wgcna_e2c_node_table <- DT::renderDataTable({
      withProgress(message = 'Loading in progress',
                   detail = 'This may take a while...', value = 1, {
                     DT::datatable(rv$wgcna_e2c_res$OutData[[input$wgcna_e2c_module]][["nodeData"]], extensions = 'Buttons',
                                   options = list(
                                     pageLength = 10,
                                     lengthMenu = c(10, 20, 100),
                                     scrollX = FALSE,
                                     dom = 'lfrtipB',
                                     buttons = c('copy', 'csv', 'excel')
                                   ))})
    })
    output$wgcna_e2c_node_table_down <- downloadHandler(
      filename =  function() {
        paste('DEbPeak_wgcna', input$wgcna_e2c_module, "cytoscape_nodeData.xlsx", sep = "_")
      },
      content = function(file) {
        openxlsx::write.xlsx(x = rv$wgcna_e2c_res$OutData[[input$wgcna_e2c_module]][["nodeData"]], row.names=FALSE, file = file)
      }
    )

    remove_modal_spinner()
  })

  ###################################  * Module TF  ###################################
  observeEvent(input$wgcna_inte_run,{
    show_modal_spinner(spin = "trinity-rings",
                       text = HTML("<span style='font-size:125%; font-family: sans-serif;'><br>Analysis in progress ...<br>This might take a while.<br>Please wait a minute.</span>"))
    # check inputs
    if (!isTruthy(rv$wgcna_res)) {
      showNotification("Please run WGCNA first!", type = "error", duration = NULL)
    }
    if (!isTruthy(rv$rna_grn_infer_res)) {
      showNotification("Please run GENIE3/ARACNeAP first!", type = "error", duration = NULL)
    }
    # run
    rv$module_tf_res = tryCatch({
      ModuleTF(wgcna.res = rv$wgcna_res, reg.res = rv$rna_grn_infer_res, method = input$wgcna_inte_method)
    },
    error = function(e) {
      showNotification(paste0('There was an error in combining WGCNA and GENIE3/ARACNeAP: ', e), type = "error", duration = NULL)
      return(NULL)
    })
    # output
    output$wgcna_inte_tm_table <- DT::renderDataTable({
      withProgress(message = 'Loading in progress',
                   detail = 'This may take a while...', value = 1, {
                     DT::datatable(rv$module_tf_res, extensions = 'Buttons',
                                   options = list(
                                     pageLength = 10,
                                     lengthMenu = c(10, 20, 100),
                                     scrollX = FALSE,
                                     dom = 'lfrtipB',
                                     buttons = c('copy', 'csv', 'excel')
                                   ))})
    })
    output$wgcna_inte_tm_table_down <- downloadHandler(
      filename =  function() {
        paste('DEbPeak_module_tf', input$wgcna_inte_method, "res.xlsx", sep = "_")
      },
      content = function(file) {
        openxlsx::write.xlsx(x = rv$module_tf_res, row.names=TRUE, file = file)
      }
    )

    remove_modal_spinner()
  })
  # plot
  observeEvent(input$wgcna_inte_plot_run,{
    show_modal_spinner(spin = "trinity-rings",
                       text = HTML("<span style='font-size:125%; font-family: sans-serif;'><br>Analysis in progress ...<br>This might take a while.<br>Please wait a minute.</span>"))
    # check inputs
    if (!isTruthy(rv$module_tf_res)) {
      showNotification("Please run ModuleTF first!", type = "error", duration = NULL)
    }
    # run
    rv$module_tf_plot_res = tryCatch({
      ModuleTFPlot(combine.res = rv$module_tf_res, module = input$wgcna_inte_module, show.tf.num = input$wgcna_inte_show, plot.type = input$wgcna_inte_type, fill.color = input$wgcna_inte_color)
    },
    error = function(e) {
      showNotification(paste0('There was an error in visualizing module TF: ', e), type = "error", duration = NULL)
      ggplot() +
        theme_void() +
        geom_text(aes(0, 0, label = "N/A")) +
        xlab(NULL)
    })
    # output
    wgcna_inte_plot_w <- Waiter$new(id = "wgcna_inte_plot", html = spin_loader(), color = "white")
    output$wgcna_inte_plot <- renderPlot({
      wgcna_inte_plot_w$show()
      rv$module_tf_plot_res
    }, height = input$wgcna_inte_plot_height, width = input$wgcna_inte_plot_width)
    output$wgcna_inte_plot_down <- downloadHandler(
      filename =  function() {
        paste('DEbPeak_wgcna', input$wgcna_inte_module, "_TF.pdf", sep = "_")
      },
      content = function(file) {
        par(mar=c(1,1,1,1))
        pdf(file = file,width = input$wgcna_inte_plot_width/100,height = input$wgcna_inte_plot_height/100)
        print(rv$module_tf_plot_res)
        dev.off()
      }
    )

    remove_modal_spinner()
  })

  ############################  InferTFs (ATAC-seq)  ############################
  ############################  * Motif enrichment  ############################
  observeEvent(input$atac_tf_me_run,{
    show_modal_spinner(spin = "trinity-rings",
                       text = HTML("<span style='font-size:125%; font-family: sans-serif;'><br>Analysis in progress ...<br>This might take a while.<br>Please wait a minute.</span>"))
    # check the inputs
    if(isTruthy(input$atac_tf_me_da)){
      atac_tf_me_daf = input$atac_tf_me_da$datapath
      da_res = openxlsx::read.xlsx(atac_tf_me_daf, rowNames = T)
    }else{
      if(input$atac_tf_me_load_data == TRUE){
        atac_tf_me_daf = file.path(volumes["example"],"atac_da_res.xlsx")
        da_res = openxlsx::read.xlsx(atac_tf_me_daf, rowNames = T)
      }else{
        showNotification("Please provide the differential analysis results, you can run 'DA' in 'Basic data analysis' ('Count-based data')!", type = "error", duration = NULL)
        da_res = data.frame()
      }
    }
    # generate da_list
    da_list = list(AllResults = da_res,
                   paras = list(signif = input$atac_tf_me_signif, signif.threshold = input$atac_tf_me_signif_threshold,
                                l2fc.threshold = input$atac_tf_me_lgc_threshold))
    # genome
    if(input$atac_tf_me_method == "HOMER"){
      if(input$atac_tf_me_genome == "custom"){
        if (!isTruthy(input$atac_tf_me_genome_file)) {
          showNotification("Please provide the genome fasta file!", type = "error", duration = NULL)
        }
        genome_info = input$atac_tf_me_genome_file$datapath
      }else{
        genome_info = input$atac_tf_me_genome
      }
    }else{
      if (!isTruthy(input$atac_tf_me_genome_file2)) {
        showNotification("Please provide the genome fasta file!", type = "error", duration = NULL)
      }
      if (!isTruthy(input$atac_tf_me_motif_db)) {
        showNotification("Please provide the motif file!", type = "error", duration = NULL)
      }
      genome_info = input$atac_tf_me_genome_file2$datapath
    }
    # run
    motif_tmpdir <- tempdir()
    if(input$atac_tf_me_method == "HOMER"){
      motif_out_folder = file.path(motif_tmpdir, paste("HOMER_ATACTF", as.numeric(Sys.time()), sep = "_"))
      rv$atac_tf_me_results <- tryCatch({
        MotifDiscovery(genome = genome_info, diff.list = da_list, motif.key = input$atac_tf_me_reg_type,
                       method = "HOMER", method.path = homer_path, method.paras = input$atac_tf_me_other_paras, out.folder = motif_out_folder, show.html = FALSE)
      },
      error = function(e) {
        showNotification(paste0('There was an error in motif enrichment: ', e), type = "error", duration = NULL)
        return(NULL)
      })
    }else{
      motif_out_folder = file.path(motif_tmpdir, paste("MEMEChIP_ATACTF", as.numeric(Sys.time()), sep = "_"))
      rv$atac_tf_me_results <- tryCatch({
        MotifDiscovery(genome = genome_info, diff.list = da_list, motif.key = input$atac_tf_me_reg_type,
                       method = "MEMEChIP", method.path = memechip_path, method.paras = input$atac_tf_me_other_paras, motif.db = input$atac_tf_me_motif_db,
                       bedtools.path = bedtools_path, perl.lib.path = perl_lib_path, out.folder = motif_out_folder, show.html = FALSE)
      },
      error = function(e) {
        showNotification(paste0('There was an error in motif enrichment: ', e), type = "error", duration = NULL)
        return(NULL)
      })
    }
    # output
    output$atac_tf_me_enriched_table <- DT::renderDataTable({
      withProgress(message = 'Loading in progress',
                   detail = 'This may take a while...', value = 1, {
                     DT::datatable(rv$atac_tf_me_results,extensions = 'Buttons',
                                   options = list(
                                     pageLength = 10,
                                     lengthMenu = c(10, 20, 100),
                                     scrollX = FALSE,
                                     dom = 'lfrtipB',
                                     buttons = c('copy', 'csv', 'excel')
                                   ))})
    })
    # enriched motif
    output$atac_tf_me_enriched_down <- downloadHandler(
      filename =  function() {
        paste('DEbPeak_ATACTF', input$atac_tf_me_method, 'motif.tar', sep = "_")
      },
      content = function(file) {
        tar(tarfile = file,files = motif_out_folder)
      }
    )
    remove_modal_spinner()
  })

  ############################  * Differential deviation  ############################
  # update group information
  DEVIAMetaInfo = reactive({
    # sample metadata
    if(isTruthy(input$devia_meta)){
      devia_sf = input$devia_meta$datapath
      devia_meta = read.table(file = devia_sf, header = TRUE, sep = "\t")
    }else{
      if(input$devia_load_data == TRUE){
        devia_sf = file.path(volumes["example"],"atac_meta.txt")
        devia_meta = read.table(file = devia_sf, header = TRUE, sep = "\t")
      }else{
        showNotification("Please provide the sample metadata file!", type = "error", duration = NULL)
        devia_sf = NULL
        devia_meta = data.frame()
      }
    }
    output <- list(meta_data=devia_meta, meta_file = devia_sf)
  })
  observe({
    updateSelectInput(session, "devia_group_key", choices=colnames(DEVIAMetaInfo()$meta_data))
  })
  output$devia_ref_group_ui <- renderUI( {
    h5(selectInput(inputId = "devia_ref_group", label=HTML(paste0("<h5><b style='color:red;'>Ref group:</b>",add_help("devia_ref_group_help"),"</h5>")), choices=unique(as.character(DEVIAMetaInfo()$meta_data[,input$devia_group_key]))))
  })
  # run
  observeEvent(input$devia_run,{
    show_modal_spinner(spin = "trinity-rings",
                       text = HTML("<span style='font-size:125%; font-family: sans-serif;'><br>Analysis in progress ...<br>This might take a while.<br>Please wait a minute.</span>"))
    # check inputs
    if (!isTruthy(rv$org.list$BSgenome)) {
      showNotification("Please prepare genome and annotations (Configuration) first, require BSgenome!", type = "error", duration = NULL)
    }
    # count matrix file
    if(isTruthy(input$devia_cnt)){
      devia_cf = input$devia_cnt$datapath
    }else{
      if(input$devia_load_data == TRUE){
        devia_cf = file.path(volumes["example"],"atac_rawCount.txt")
      }else{
        showNotification("Please provide the count matrix file!", type = "error", duration = NULL)
        devia_cf = NULL
      }
    }
    # prepare dds
    dds = tryCatch({
      Load2DDS(meta.file = DEVIAMetaInfo()$meta_file, group.key = input$devia_group_key, count.file = devia_cf)
    },
    error = function(e) {
      showNotification(paste0('There was an error in preparing dds: ', e), type = "error", duration = NULL)
      return(NULL)
    })
    # prepare motif
    motif_list = tryCatch({
      PrepareMotif(source = "chromVARmotifs", set.name = input$devia_motif)
    },
    error = function(e) {
      showNotification(paste0('There was an error in preparing motif from chromVARmotifs: ', e), type = "error", duration = NULL)
      return(NULL)
    })
    # run
    rv$chromvar_res = tryCatch({
      RunchromVAR(daobj = dds, org.anno.list = rv$org.list, motif = motif_list, min.count = input$devia_min_counts, group.key = input$devia_group_key,
                  ref.group = input$devia_ref_group, signif = input$devia_signif, signif.threshold = input$devia_signif_threshold)
    },
    error = function(e) {
      showNotification(paste0('There was an error in differential deviation analysis: ', e), type = "error", duration = NULL)
      return(NULL)
    })
    # all
    output$devia_res_table <- DT::renderDataTable({
      withProgress(message = 'Loading in progress',
                   detail = 'This may take a while...', value = 1, {
                     DT::datatable(rv$chromvar_res$DiffDeviationAll, extensions = 'Buttons',
                                   options = list(
                                     pageLength = 10,
                                     lengthMenu = c(10, 20, 100),
                                     scrollX = FALSE,
                                     dom = 'lfrtipB',
                                     buttons = c('copy', 'csv', 'excel')
                                   ))})
    })
    output$devia_res_table_down <- downloadHandler(
      filename =  function() {
        'DEbPeak_chromVar_all_results.xlsx'
      },
      content = function(file) {
        openxlsx::write.xlsx(x = rv$chromvar_res$DiffDeviationAll, row.names=TRUE, file = file)
      }
    )
    # up
    output$devia_up_table <- DT::renderDataTable({
      withProgress(message = 'Loading in progress',
                   detail = 'This may take a while...', value = 1, {
                     DT::datatable(rv$chromvar_res$UpSigResults, extensions = 'Buttons',
                                   options = list(
                                     pageLength = 10,
                                     lengthMenu = c(10, 20, 100),
                                     scrollX = FALSE,
                                     dom = 'lfrtipB',
                                     buttons = c('copy', 'csv', 'excel')
                                   ))})
    })
    output$devia_up_table_down <- downloadHandler(
      filename =  function() {
        'DEbPeak_chromVar_up_results.xlsx'
      },
      content = function(file) {
        openxlsx::write.xlsx(x = rv$chromvar_res$UpSigResults, row.names=TRUE, file = file)
      }
    )
    # down
    output$devia_down_table <- DT::renderDataTable({
      withProgress(message = 'Loading in progress',
                   detail = 'This may take a while...', value = 1, {
                     DT::datatable(rv$chromvar_res$DownSigResults, extensions = 'Buttons',
                                   options = list(
                                     pageLength = 10,
                                     lengthMenu = c(10, 20, 100),
                                     scrollX = FALSE,
                                     dom = 'lfrtipB',
                                     buttons = c('copy', 'csv', 'excel')
                                   ))})
    })
    output$devia_down_table_down <- downloadHandler(
      filename =  function() {
        'DEbPeak_chromvar_down_results.xlsx'
      },
      content = function(file) {
        openxlsx::write.xlsx(x = rv$chromvar_res$DownSigResults, row.names=TRUE, file = file)
      }
    )

    remove_modal_spinner()
  })
  # plot
  observe({
    if (input$devia_vis_reg == "Up") {
      updateSelectInput(session, "devia_vis_label", choices = unique(rv$chromvar_res$UpSigResults$name))
    } else if (input$devia_vis_reg == "Down") {
      updateSelectInput(session, "devia_vis_label", choices = unique(rv$chromvar_res$DownSigResults$name))
    }
  })
  observeEvent(input$devia_plot_run,{
    show_modal_spinner(spin = "trinity-rings",
                       text = HTML("<span style='font-size:125%; font-family: sans-serif;'><br>Analysis in progress ...<br>This might take a while.<br>Please wait a minute.</span>"))
    # check inputs
    if (!isTruthy(rv$chromvar_res)) {
      showNotification("Please run Differential deviation first!", type = "error", duration = NULL)
    }
    # run
    rv$chromvar_plot_res = tryCatch({
      RegulatorPlot(infer.res = rv$chromvar_res, method = "chromVAR",
                    reg = input$devia_vis_reg, point.alpha = input$devia_vis_alpha,
                    label.tf = input$devia_vis_label, label.color = input$devia_vis_color)
    },
    error = function(e) {
      showNotification(paste0('There was an error in visualizing differential deviation analysis results: ', e), type = "error", duration = NULL)
      ggplot() +
        theme_void() +
        geom_text(aes(0, 0, label = "N/A")) +
        xlab(NULL)
    })
    rv$chromvar_plot_i <- tryCatch({
      RegulatorPloti(infer.res = rv$chromvar_res, method = "chromVAR",
                     reg = input$devia_vis_reg, point.alpha = input$devia_vis_alpha)
    },
    error = function(e) {
      showNotification(paste0('There was an error in visualizing differential deviation analysis results (interactive): ', e), type = "error", duration = NULL)
      return(NULL)
    })
    # interactive
    devia_plot_i_w <- Waiter$new(id = "devia_plot_i", html = spin_loader(), color = "white")
    output$devia_plot_i <- renderPlotly({
      devia_plot_i_w$show()
      rv$chromvar_plot_i
    })
    # plot
    devia_plot_w <- Waiter$new(id = "devia_plot", html = spin_loader(), color = "white")
    output$devia_plot <- renderPlot({
      devia_plot_w$show()
      rv$chromvar_plot_res
    }, height = input$devia_plot_height, width = input$devia_plot_width)
    output$devia_plot_down <- downloadHandler(
      filename =  function() {
        'DEbPeak_chromvar_plot.pdf'
      },
      content = function(file) {
        par(mar=c(1,1,1,1))
        pdf(file = file,width = input$devia_plot_width/100,height = input$devia_plot_height/100)
        print(rv$chromvar_plot_res)
        dev.off()
      }
    )

    remove_modal_spinner()
  })

  ############################  * TF-CRE network  ############################
  observeEvent(input$atac_viz_map_run,{
    show_modal_spinner(spin = "trinity-rings",
                       text = HTML("<span style='font-size:125%; font-family: sans-serif;'><br>Analysis in progress ...<br>This might take a while.<br>Please wait a minute.</span>"))
    # check the inputs
    if (!isTruthy(rv$org.list$BSgenome)) {
      showNotification("Please prepare genome and annotations (Configuration) first, require BSgenome!", type = "error", duration = NULL)
    }
    # peaks
    if(isTruthy(input$atac_viz_peak)){
      peak_file = input$atac_viz_peak$datapath
      peaks_df = read.table(peak_file, sep = "\t")
      peaks_vec = peaks_df[, 1]
    }else{
      if(input$atac_viz_load_data == TRUE){
        peak_file = file.path(volumes["example"],"atac_UpPeak.txt")
        peaks_df = read.table(peak_file, sep = "\t")
        peaks_vec = peaks_df[, 1]
      }else{
        showNotification("Please provide the peak file!", type = "error", duration = NULL)
        peaks_vec = NULL
      }
    }
    # prepare motifs
    if(input$atac_viz_motif_source == 'JASPAR'){
      if(isTruthy(input$atac_viz_motif_id)){
        motif_list = tryCatch({
          PrepareMotif(source = "JASPAR", JASPAR.db = "JASPAR2020::JASPAR2020", motif.id = input$atac_viz_motif_id)
        },
        error = function(e) {
          showNotification(paste0('There was an error in preparing motif from JASPAR: ', e), type = "error", duration = NULL)
          return(NULL)
        })
      }else{
        showNotification("Please provide the motif ID!", type = "error", duration = NULL)
        motif_list = NULL
      }
    }else{
      if(isTruthy(input$atac_viz_motif_regex)){
        motif_list = tryCatch({
          all.am = PrepareMotif(source = "chromVARmotifs", set.name = input$atac_viz_motif_source)
          use.idx = grep(pattern = input$atac_viz_motif_regex, x = names(all.am), ignore.case = TRUE)
          all.am[use.idx]
        },
        error = function(e) {
          showNotification(paste0('There was an error in preparing motif from chromVARmotifs: ', e), type = "error", duration = NULL)
          return(NULL)
        })
      }else{
        showNotification("Please provide the motif regex!", type = "error", duration = NULL)
        motif_list = NULL
      }
    }
    # infer targets
    rv$atac_map_res <- tryCatch({
      MapPeak2Motif(motif.list = motif_list, org.anno.list = rv$org.list, peak.vec = peaks_vec, pvalue = input$atac_viz_pvalue)
    },
    error = function(e) {
      showNotification(paste0('There was an error in mapping peaks to motifs: ', e), type = "error", duration = NULL)
      return(NULL)
    })
    # output
    output$atac_viz_table <- DT::renderDataTable({
      withProgress(message = 'Loading in progress',
                   detail = 'This may take a while...', value = 1, {
                     DT::datatable(rv$atac_map_res,extensions = 'Buttons',
                                   options = list(
                                     pageLength = 10,
                                     lengthMenu = c(10, 20, 100),
                                     scrollX = FALSE,
                                     dom = 'lfrtipB',
                                     buttons = c('copy', 'csv', 'excel')
                                   ))})
    })
    output$atac_viz_table_down <- downloadHandler(
      filename =  function() {
        'DEbPeak_atac_tf_cre_network.xlsx'
      },
      content = function(file) {
        openxlsx::write.xlsx(x = rv$atac_map_res, row.names=FALSE, file = file, row.names = FALSE)
      }
    )

    updateSelectInput(session, "atac_viz_subset_motif", choices=unique(rv$atac_map_res$motif))
    updateSelectInput(session, "atac_viz_label_motif", choices=unique(rv$atac_map_res$motif))

    remove_modal_spinner()
  })
  # plot
  observeEvent(input$atac_viz_run,{
    show_modal_spinner(spin = "trinity-rings",
                       text = HTML("<span style='font-size:125%; font-family: sans-serif;'><br>Analysis in progress ...<br>This might take a while.<br>Please wait a minute.</span>"))
    # check inputs
    if (!isTruthy(rv$atac_map_res)) {
      showNotification("Please run TF-CRE network first!", type = "error", duration = NULL)
    }
    # subset
    if(isTruthy(input$atac_viz_subset_peak)){
      viz_subset_peak = unlist(lapply(strsplit(x=input$atac_viz_subset_peak,split = ","), function(x){gsub(pattern = " +",replacement = "",x=x)}))
    }else{
      viz_subset_peak = NULL
    }
    if(isTruthy(input$atac_viz_subset_motif)){
      viz_subset = c(viz_subset_peak, input$atac_viz_subset_motif)
    }else{
      viz_subset = viz_subset_peak
    }
    # label
    if(isTruthy(input$atac_viz_label_peak)){
      viz_label_peak = unlist(lapply(strsplit(x=input$atac_viz_label_peak,split = ","), function(x){gsub(pattern = " +",replacement = "",x=x)}))
    }else{
      viz_label_peak = NULL
    }
    if(isTruthy(input$atac_viz_label_motif)){
      viz_label = c(viz_label_peak, input$atac_viz_label_motif)
    }else{
      viz_label = viz_label_peak
    }
    node_color = unlist(lapply(strsplit(x=input$atac_viz_nc,split = ","), function(x){gsub(pattern = " +",replacement = "",x=x)}))
    node_size = unlist(lapply(strsplit(x=input$atac_viz_ns,split = ","), function(x){gsub(pattern = " +",replacement = "",x=x)})) %>% as.numeric()
    # run
    rv$atac_viz_res = tryCatch({
      GRNPlot(grn.res = rv$atac_map_res, method = "MapMotif",
              subset.genes = viz_subset, weight.threshold = input$atac_viz_threshold,
              tf.vec = NULL, show.labels = viz_label, layout = input$atac_viz_layout,
              edge.width = input$atac_viz_ew, edge.color = input$atac_viz_ec, edge.alpha = input$atac_viz_ea,
              node.size.vec = node_size, node.color.vec = node_color, node.alpha = input$atac_viz_na,
              node.label.size = input$atac_viz_nls, node.label.color = input$atac_viz_nlc, node.label.len = input$atac_viz_nll)
    },
    error = function(e) {
      showNotification(paste0('There was an error in visualizing TF-CRE network: ', e), type = "error", duration = NULL)
      return(NULL)
    })
    # output
    atac_viz_plot_w <- Waiter$new(id = "atac_viz_plot", html = spin_loader(), color = "white")
    output$atac_viz_plot <- renderPlot({
      atac_viz_plot_w$show()
      rv$atac_viz_res
    }, height = input$atac_viz_height, width = input$atac_viz_width)
    output$atac_viz_plot_down <- downloadHandler(
      filename =  function() {
        'DEbPeak_atac_tf_cre_network.pdf'
      },
      content = function(file) {
        par(mar=c(1,1,1,1))
        pdf(file = file,width = input$atac_viz_width/100,height = input$atac_viz_height/100)
        print(rv$atac_viz_res)
        dev.off()
      }
    )

    remove_modal_spinner()
  })

  ############################  Infer targets (multi-omics)  ############################
  ############################  * Infer  ############################
  InteInferInfo = reactive({
    # da results
    if(isTruthy(input$inte_infer_da)){
      inte_infer_daf = input$inte_infer_da$datapath
      da_res = openxlsx::read.xlsx(inte_infer_daf, rowNames = T)
    }else{
      if(input$inte_infer_method == "FixedCutoff"){
        if(input$inte_infer_load_data == TRUE){
          inte_infer_daf = file.path(volumes["example"],"debchip_da_res.xlsx")
          da_res = openxlsx::read.xlsx(inte_infer_daf, rowNames = T)
        }else{
          showNotification("Please provide the differential analysis results, you can run 'DA' in 'Basic data analysis' ('Count-based data')!", type = "error", duration = NULL)
          da_res = data.frame()
        }
      }else{
        if(input$inte_beta_load_data == TRUE){
          inte_infer_daf = file.path(volumes["example"],"BETA_da_res.xlsx")
          da_res = openxlsx::read.xlsx(inte_infer_daf, rowNames = T)
        }else{
          showNotification("Please provide the differential analysis results, you can run 'DA' in 'Basic data analysis' ('Count-based data')!", type = "error", duration = NULL)
          da_res = data.frame()
        }
      }
    }
    # chip results
    if(isTruthy(input$inte_infer_pa)){
      inte_infer_paf = input$inte_infer_pa$datapath
      pa_res = openxlsx::read.xlsx(inte_infer_paf, rowNames = F)
    }else{
      if(input$inte_infer_method == "FixedCutoff"){
        if(input$inte_infer_load_data == TRUE){
          inte_infer_paf = file.path(volumes["example"],"debchip_chip_anno.xlsx")
          pa_res = openxlsx::read.xlsx(inte_infer_paf, rowNames = F)
        }else{
          showNotification("Please provide the peak annotation results, you can run 'PeakAnnotation' in 'Basic data analysis' ('Peak-based data')!", type = "error", duration = NULL)
          pa_res = data.frame()
        }
      }else{
        if(input$inte_beta_load_data == TRUE){
          inte_infer_paf = file.path(volumes["example"],"BETA_peaks.xlsx")
          pa_res = openxlsx::read.xlsx(inte_infer_paf, rowNames = F)
        }else{
          showNotification("Please provide the peak annotation results, you can run 'PeakAnnotation' in 'Basic data analysis' ('Peak-based data')!", type = "error", duration = NULL)
          pa_res = data.frame()
        }
      }
    }
    # atac results
    if(isTruthy(input$inte_infer_pa2)){
      inte_infer_paf2 = input$inte_infer_pa2$datapath
      pa_res2 = openxlsx::read.xlsx(inte_infer_paf2, rowNames = F)
    }else{
      pa_res2 = data.frame()
    }
    output <- list(da_res = da_res, pa_res = pa_res, pa_res2 = pa_res2)
  })
  observe({
    if(input$inte_infer_method == "FixedCutoff"){
      updateSelectInput(session, "inte_infer_rna_merge", choices=c("none", setdiff(colnames(InteInferInfo()$da_res), c("baseMean", "log2FoldChange", "lfcSE", "stat", "pvalue", "padj"))))
      updateSelectInput(session, "inte_infer_chip_merge", choices=setdiff(colnames(InteInferInfo()$pa_res),
                                                                          c("seqnames", "start", "end", "width", "strand", "name", "score", "annotation",
                                                                            "geneChr", "geneStart", "geneEnd", "geneLength", "geneStrand", "transcriptId", "distanceToTSS", "anno")))
      if(nrow(InteInferInfo()$pa_res2) >= 1){
        updateSelectInput(session, "inte_infer_atac_merge", choices=setdiff(colnames(InteInferInfo()$pa_res2),
                                                                            c("seqnames", "start", "end", "width", "strand", "name", "score", "annotation",
                                                                              "geneChr", "geneStart", "geneEnd", "geneLength", "geneStrand", "transcriptId", "distanceToTSS", "anno")))
        updateSelectInput(session, "infer_inte_me_peak", choices=c("Peak_ChIP", "Peak_ATAC"))
      }else{
        updateSelectInput(session, "infer_inte_me_peak", choices="Peak")
      }
    }else{
      updateSelectInput(session, "inte_beta_rna_gk", choices=c("none", setdiff(colnames(InteInferInfo()$da_res), c("baseMean", "log2FoldChange", "lfcSE", "stat", "pvalue", "padj"))))
      updateSelectInput(session, "infer_inte_me_key", choices=c("UpPeaks", "DownPeaks"))
    }
  })
  # run
  observeEvent(input$inte_infer_run,{
    show_modal_spinner(spin = "trinity-rings",
                       text = HTML("<span style='font-size:125%; font-family: sans-serif;'><br>Analysis in progress ...<br>This might take a while.<br>Please wait a minute.</span>"))

    if(input$inte_infer_method == "FixedCutoff"){
      # generate da_list
      da_list = list(AllResults = InteInferInfo()$da_res,
                     paras = list(signif = input$inte_infer_signif, signif.threshold = input$inte_infer_signif_threshold,
                                  l2fc.threshold = input$inte_infer_lgc_threshold))
      if(nrow(InteInferInfo()$pa_res2) == 0){
        # run
        rv$inte_infer_res = tryCatch({
          RNAbPeak(rna.list = da_list, peak.res = InteInferInfo()$pa_res, peak.mode = "consensus", peak.anno.key = input$inte_infer_anno_key,
                   rna.merge.key = input$inte_infer_rna_merge, peak.merge.key = input$inte_infer_chip_merge, enhancer = FALSE)
        },
        error = function(e) {
          showNotification(paste0('There was an error in integrating RNA-seq with ChIP-seq data: ', e), type = "error", duration = NULL)
          return(NULL)
        })
        # plot
        rv$inte_infer_plot = tryCatch({
          InteVenn(inte.res = rv$inte_infer_res, inte.type = "RNAbPeak", peak.type = "ChIP", peak.mode = "consensus")
        },
        error = function(e) {
          showNotification(paste0('There was an error in visualizing the integration results: ', e), type = "error", duration = NULL)
          return(NULL)
        })
      }else{
        # run
        rv$inte_infer_res = tryCatch({
          RNAbCA(rna.list = da_list, chip.peak.res = InteInferInfo()$pa_res, atac.peak.res = InteInferInfo()$pa_res2, rna.merge.key = input$inte_infer_rna_merge,
                 chip.merge.key = input$inte_infer_chip_merge, atac.merge.key = input$inte_infer_atac_merge, peak.anno.key = input$inte_infer_anno_key)
        },
        error = function(e) {
          showNotification(paste0('There was an error in integrating RNA-seq, ChIP-seq, and ATAC-seq data: ', e), type = "error", duration = NULL)
          return(NULL)
        })
        # plot
        rv$inte_infer_plot = tryCatch({
          InteVenn(inte.res = rv$inte_infer_res, inte.type = "RNAbCA")
        },
        error = function(e) {
          showNotification(paste0('There was an error in visualizing the integration results: ', e), type = "error", duration = NULL)
          return(NULL)
        })
      }
      # table
      output$inte_infer_table <- DT::renderDataTable({
        withProgress(message = 'Loading in progress',
                     detail = 'This may take a while...', value = 1, {
                       DT::datatable(rv$inte_infer_res,extensions = 'Buttons',
                                     options = list(
                                       pageLength = 10,
                                       lengthMenu = c(10, 20, 100),
                                       scrollX = FALSE,
                                       dom = 'lfrtipB',
                                       buttons = c('copy', 'csv', 'excel')
                                     ))})
      })
      output$inte_infer_table_down <- downloadHandler(
        filename =  function() {
          'DEbPeak_multiOmics_infer_targets.xlsx'
        },
        content = function(file) {
          openxlsx::write.xlsx(x = rv$inte_infer_res, row.names=FALSE, file = file)
        }
      )
      # plot
      inte_infer_venn_w <- Waiter$new(id = "inte_infer_venn", html = spin_loader(), color = "white")
      output$inte_infer_venn <- renderPlot({
        inte_infer_venn_w$show()
        rv$inte_infer_plot
      }, height = input$inte_infer_plot_height, width = input$inte_infer_plot_width)
      output$inte_infer_venn_down <- downloadHandler(
        filename =  function() {
          'DEbPeak_multiOmics_infer_targets_plot.pdf'
        },
        content = function(file) {
          par(mar=c(1,1,1,1))
          pdf(file = file,width = input$inte_infer_plot_width/100,height = input$inte_infer_plot_height/100)
          print(rv$inte_infer_plot)
          dev.off()
        }
      )

      # update
      updateSelectInput(session, "infer_inte_fe_key", choices=unique(rv$inte_infer_res$Type))
      updateSelectInput(session, "infer_inte_gene_key", choices=setdiff(colnames(rv$inte_infer_res),
                                                                        c("Peak", "annotation", "anno", "log2FoldChange", "abundance", "signif", "regulation", "Type",
                                                                          "Peak_ChIP", "annotation_ChIP", "anno_ChIP", "log2FoldChange", "abundance", "signif", "regulation",
                                                                          "Type1", "Peak_ATAC", "annotation_ATAC", "anno_ATAC", "Type")))
      updateSelectInput(session, "infer_inte_me_key", choices=unique(rv$inte_infer_res$Type))
    }else{
      # gtf file
      if(input$inte_beta_genome == "custom"){
        if(isTruthy(input$inte_beta_genome_file)){
          inte_beta_gf = input$inte_beta_genome_file$datapath
        }else{
          if(input$inte_beta_load_data == TRUE){
            inte_beta_gf = file.path(volumes["example"],"c_elegans.PRJNA13758.WS245.annotations.used.gtf")
          }else{
            showNotification("For custom genome, you should provide the GTF file and add --gname2 in Other parameters!", type = "error", duration = NULL)
            inte_beta_gf = NULL
          }
        }
      }else{
        inte_beta_gf = NULL
      }
      # gene key
      if(input$inte_beta_rna_gk == "none"){
        inte_beta_rna_gk = NULL
      }else{
        inte_beta_rna_gk = input$inte_beta_rna_gk
      }
      # gname2
      if(!grepl(pattern = "gname2", x = input$inte_beta_paras)){
        showNotification("The row names of DA file are genes, you should add --gname2 in Other parameters (has been added automatically)!", type = "warning", duration = NULL)
        inte_beta_paras = paste(input$inte_beta_paras, "--gname2")
      }else{
        inte_beta_paras = input$inte_beta_paras
      }
      # generate da_list
      da_list = list(AllResults = InteInferInfo()$da_res, paras = list(signif = input$inte_infer_signif))
      # run
      out_folder = file.path(tempdir(), paste("BETA", as.numeric(Sys.time()), sep = "_"))
      rv$inte_infer_res = tryCatch({
        RunBETA(rna.list = da_list, peak.res = InteInferInfo()$pa_res, gene.key = inte_beta_rna_gk, rna.status = input$inte_beta_status, use.peak.cols = 3,
                beta.path = beta_path, genome = input$inte_beta_genome, gtf.file = inte_beta_gf, out.folder = out_folder,
                beta.paras = inte_beta_paras)
      },
      error = function(e) {
        showNotification(paste0('There was an error in integrating RNA-seq with ChIP-seq using BETA: ', e), type = "error", duration = NULL)
        return(NULL)
      })
      # UpTargets
      output$inte_beta_up_targets <- DT::renderDataTable({
        withProgress(message = 'Loading in progress',
                     detail = 'This may take a while...', value = 1, {
                       DT::datatable(rv$inte_infer_res$UpTargets,extensions = 'Buttons',
                                     options = list(
                                       pageLength = 10,
                                       lengthMenu = c(10, 20, 100),
                                       scrollX = FALSE,
                                       dom = 'lfrtipB',
                                       buttons = c('copy', 'csv', 'excel')
                                     ))})
      })
      output$inte_beta_up_targets_down <- downloadHandler(
        filename =  function() {
          'DEbPeak_multiOmics_infer_targets_beta_uptargets.xlsx'
        },
        content = function(file) {
          openxlsx::write.xlsx(x = rv$inte_infer_res$UpTargets, row.names=FALSE, file = file)
        }
      )
      # DownTargets
      output$inte_beta_down_targets <- DT::renderDataTable({
        withProgress(message = 'Loading in progress',
                     detail = 'This may take a while...', value = 1, {
                       DT::datatable(rv$inte_infer_res$DownTargets,extensions = 'Buttons',
                                     options = list(
                                       pageLength = 10,
                                       lengthMenu = c(10, 20, 100),
                                       scrollX = FALSE,
                                       dom = 'lfrtipB',
                                       buttons = c('copy', 'csv', 'excel')
                                     ))})
      })
      output$inte_beta_down_targets_down <- downloadHandler(
        filename =  function() {
          'DEbPeak_multiOmics_infer_targets_beta_downtargets.xlsx'
        },
        content = function(file) {
          openxlsx::write.xlsx(x = rv$inte_infer_res$DownTargets, row.names=FALSE, file = file)
        }
      )
      # UpPeaks
      output$inte_beta_up_peaks <- DT::renderDataTable({
        withProgress(message = 'Loading in progress',
                     detail = 'This may take a while...', value = 1, {
                       DT::datatable(rv$inte_infer_res$UpTargetsPeak,extensions = 'Buttons',
                                     options = list(
                                       pageLength = 10,
                                       lengthMenu = c(10, 20, 100),
                                       scrollX = FALSE,
                                       dom = 'lfrtipB',
                                       buttons = c('copy', 'csv', 'excel')
                                     ))})
      })
      output$inte_beta_up_peaks_down <- downloadHandler(
        filename =  function() {
          'DEbPeak_multiOmics_infer_targets_beta_uptargets_peaks.xlsx'
        },
        content = function(file) {
          openxlsx::write.xlsx(x = rv$inte_infer_res$UpTargetsPeak, row.names=FALSE, file = file)
        }
      )
      # DownPeaks
      output$inte_beta_down_peaks <- DT::renderDataTable({
        withProgress(message = 'Loading in progress',
                     detail = 'This may take a while...', value = 1, {
                       DT::datatable(rv$inte_infer_res$DownTargetsPeak,extensions = 'Buttons',
                                     options = list(
                                       pageLength = 10,
                                       lengthMenu = c(10, 20, 100),
                                       scrollX = FALSE,
                                       dom = 'lfrtipB',
                                       buttons = c('copy', 'csv', 'excel')
                                     ))})
      })
      output$inte_beta_down_peaks_down <- downloadHandler(
        filename =  function() {
          'DEbPeak_multiOmics_infer_targets_beta_downtargets_peaks.xlsx'
        },
        content = function(file) {
          openxlsx::write.xlsx(x = rv$inte_infer_res$DownTargetsPeak, row.names=FALSE, file = file)
        }
      )
      # download TAR
      output$inte_beta_tar_down <- downloadHandler(
        filename =  function() {
          'DEbPeak_multiOmics_infer_targets_beta.tar'
        },
        content = function(file) {
          tar(tarfile = file,files = out_folder)
        }
      )

      # update
      updateSelectInput(session, "infer_inte_gene_key", choices=setdiff(colnames(rv$inte_infer_res[[input$infer_beta_fe_key]]),
                                                                        c("Chroms", "txStart", "txEnd", "rank_product", "Strands", "reg_potential", "binding_rank", "expr_rank", "log2FC", "padj", "pvalue")))
    }

    remove_modal_spinner()
  })

  ###################################  * FEA  ###################################
  observeEvent(input$infer_inte_fea_run,{
    show_modal_spinner(spin = "trinity-rings",
                       text = HTML("<span style='font-size:125%; font-family: sans-serif;'><br>Analysis in progress ...<br>This might take a while.<br>Please wait a minute.</span>"))
    # check inputs
    if (!isTruthy(rv$inte_infer_res)) {
      showNotification("Please run target inference (InferTargets) first!", type = "error", duration = NULL)
    }
    if (!isTruthy(rv$org.list$OrgDB)) {
      showNotification("Please prepare genome and annotations (Configuration) first, require OrgDB!", type = "error", duration = NULL)
    }
    if(input$inte_infer_method == "FixedCutoff"){
      fe_key = input$infer_inte_fe_key
      rv$infer_inte_fea_res = tryCatch({
        InteFE(inte.res = rv$inte_infer_res, fe.key = fe_key, org.anno.list = rv$org.list, gene.key = input$infer_inte_gene_key,
               gene.type = input$infer_inte_go_gene_type, go.type = input$infer_inte_go_type, enrich.pvalue = input$infer_inte_go_enrich_pvalue, enrich.qvalue = input$infer_inte_go_enrich_qvalue,
               padj.method = input$infer_inte_go_padj_method, show.term = input$infer_inte_go_show_term, str.width = input$infer_inte_go_term_width, save = FALSE)
      },
      error = function(e) {
        showNotification(paste0('There was an error in GO enrichment: ', e), type = "error", duration = NULL)
        return(NULL)
      })
    }else{
      fe_key = input$infer_beta_fe_key
      fe_key_df = rv$inte_infer_res[[fe_key]]
      if(nrow(fe_key_df) == 0){
        showNotification(paste("There is no gene in", fe_key), type = "error", duration = NULL)
      }
      rv$infer_inte_fea_res = tryCatch({
        fe_gene_vec = fe_key_df[, input$infer_inte_gene_key]
        fe.res = SingleFE(genes = fe_gene_vec, out.folder = NULL, regulation = fe_key, org.anno.list = rv$org.list, gene.type = input$infer_inte_go_gene_type,
                          enrich.type = "GO", go.type = input$infer_inte_go_type, enrich.pvalue = input$infer_inte_go_enrich_pvalue, enrich.qvalue = input$infer_inte_go_enrich_qvalue,
                          padj.method = input$infer_inte_go_padj_method, show.term = input$infer_inte_go_show_term, str.width = input$infer_inte_go_term_width, save = FALSE)
        fe.res$GO
      },
      error = function(e) {
        showNotification(paste0('There was an error in GO enrichment: ', e), type = "error", duration = NULL)
        return(NULL)
      })
    }
    # table
    output$infer_inte_go_table <- DT::renderDataTable({
      withProgress(message = 'Loading in progress',
                   detail = 'This may take a while...', value = 1, {
                     DT::datatable(rv$infer_inte_fea_res$table, extensions = 'Buttons',
                                   options = list(
                                     pageLength = 10,
                                     lengthMenu = c(10, 20, 100),
                                     scrollX = FALSE,
                                     dom = 'lfrtipB',
                                     buttons = c('copy', 'csv', 'excel')
                                   ))})
    })
    output$infer_inte_go_table_down <- downloadHandler(
      filename =  function() {
        paste('DEbPeak_multiOmics_infer_targets', fe_key, "GO_results.xlsx", sep = "_")
      },
      content = function(file) {
        openxlsx::write.xlsx(x = rv$infer_inte_fea_res$table, row.names=TRUE, file = file)
      }
    )
    # plot
    infer_inte_go_plot_w <- Waiter$new(id = "infer_inte_go_plot", html = spin_loader(), color = "white")
    output$infer_inte_go_plot <- renderPlot({
      infer_inte_go_plot_w$show()
      rv$infer_inte_fea_res$plot
    }, height = input$infer_inte_go_plot_height, width = input$infer_inte_go_plot_width)
    output$infer_inte_go_plot_down <- downloadHandler(
      filename =  function() {
        paste('DEbPeak_multiOmics_infer_targets', fe_key, "GO_results.pdf", sep = "_")
      },
      content = function(file) {
        par(mar=c(1,1,1,1))
        pdf(file = file,width = input$infer_inte_go_plot_width/100,height = input$infer_inte_go_plot_height/100)
        print(rv$infer_inte_fea_res$plot)
        dev.off()
      }
    )

    remove_modal_spinner()
  })

  ############################  * Motif enrichment  ############################
  observeEvent(input$infer_inte_me_run,{
    show_modal_spinner(spin = "trinity-rings",
                       text = HTML("<span style='font-size:125%; font-family: sans-serif;'><br>Analysis in progress ...<br>This might take a while.<br>Please wait a minute.</span>"))
    # check inputs
    if (!isTruthy(rv$inte_infer_res)) {
      showNotification("Please run target inference (InferTargets) first", type = "error", duration = NULL)
    }
    # genome
    if(input$infer_inte_me_method == "HOMER"){
      if(input$infer_inte_me_genome == "custom"){
        if (!isTruthy(input$infer_inte_me_genome_file)) {
          showNotification("Please provide the genome fasta file!", type = "error", duration = NULL)
        }
        genome_info = input$infer_inte_me_genome_file$datapath
      }else{
        genome_info = input$infer_inte_me_genome
      }
    }else{
      if (!isTruthy(input$infer_inte_me_genome_file2)) {
        showNotification("Please provide the genome fasta file!", type = "error", duration = NULL)
      }
      if (!isTruthy(input$infer_inte_me_motif_db)) {
        showNotification("Please provide the motif file!", type = "error", duration = NULL)
      }
      genome_info = input$infer_inte_me_genome_file2$datapath
    }
    # motif enrichment
    if(input$inte_infer_method == "FixedCutoff"){
      # run
      if(input$infer_inte_me_method == "HOMER"){
        motif_out_folder = file.path(tempdir(), paste("HOMER_InteTarget", as.numeric(Sys.time()), sep = "_"))
        rv$infer_inte_me_results <- tryCatch({
          if(nrow(InteInferInfo()$pa_res2) == 0){
            MotifDiscovery(genome = genome_info, inte.res = rv$inte_infer_res, motif.key = input$infer_inte_me_key, peakbpeak = FALSE, rnabca = FALSE,
                           peak.mode = "consensus", peak.col = NULL, method = "HOMER",
                           method.path = homer_path, method.paras = input$infer_inte_me_other_paras, out.folder = motif_out_folder, show.html = FALSE)
          }else{
            MotifDiscovery(genome = genome_info, inte.res = rv$inte_infer_res, motif.key = input$infer_inte_me_key, peakbpeak = FALSE, rnabca = TRUE,
                           peak.col = input$infer_inte_me_peak, method = "HOMER",
                           method.path = homer_path, method.paras = input$infer_inte_me_other_paras, out.folder = motif_out_folder, show.html = FALSE)
          }
        },
        error = function(e) {
          showNotification(paste0('There was an error in motif enrichment: ', e), type = "error", duration = NULL)
          return(NULL)
        })
      }else{
        motif_out_folder = file.path(tempdir(), paste("MEMEChIP_InteTarget", as.numeric(Sys.time()), sep = "_"))
        rv$infer_inte_me_results <- tryCatch({
          if(nrow(InteInferInfo()$pa_res2) == 0){
            MotifDiscovery(genome = genome_info, inte.res = rv$inte_infer_res, motif.key = input$infer_inte_me_key, peakbpeak = FALSE, rnabca = FALSE,
                           peak.mode = "consensus", peak.col = NULL, method = "MEMEChIP",
                           method.path = memechip_path, method.paras = input$infer_inte_me_other_paras, motif.db = input$infer_inte_me_motif_db,
                           bedtools.path = bedtools_path, perl.lib.path = perl_lib_path, out.folder = motif_out_folder, show.html = FALSE)
          }else{
            MotifDiscovery(genome = genome_info, inte.res = rv$inte_infer_res, motif.key = input$infer_inte_me_key, peakbpeak = FALSE, rnabca = TRUE,
                           peak.col = input$infer_inte_me_peak, method = "MEMEChIP",
                           method.path = memechip_path, method.paras = input$infer_inte_me_other_paras, motif.db = input$infer_inte_me_motif_db,
                           bedtools.path = bedtools_path, perl.lib.path = perl_lib_path, out.folder = motif_out_folder, show.html = FALSE)
          }
        },
        error = function(e) {
          showNotification(paste0('There was an error in motif enrichment: ', e), type = "error", duration = NULL)
          return(NULL)
        })
      }
    }else{
      if(input$infer_inte_me_key == "UpPeaks"){
        me_key = "UpTargetsPeak"
      }else{
        me_key = "DownTargetsPeak"
      }
      peak_df_pre = rv$inte_infer_res[[me_key]]
      if(nrow(peak_df_pre) == 0){
        showNotification(paste("There is no gene in", input$infer_inte_me_key), type = "error", duration = NULL)
        peak_df = data.frame()
      }else{
        peak_df = peak_df_pre[,c("chrom", "pStart", "pEnd")]
      }
      colnames(peak_df) = c("chr", "start", "end")
      # run
      if(input$infer_inte_me_method == "HOMER"){
        motif_out_folder = file.path(tempdir(), paste("HOMER_InteTarget", as.numeric(Sys.time()), sep = "_"))
        rv$infer_inte_me_results <- tryCatch({
          MotifDiscovery(genome = genome_info, peak.df = peak_df, method = "HOMER",
                         method.path = homer_path, method.paras = input$infer_inte_me_other_paras, out.folder = motif_out_folder, show.html = FALSE)
        },
        error = function(e) {
          showNotification(paste0('There was an error in motif enrichment: ', e), type = "error", duration = NULL)
          return(NULL)
        })
      }else{
        motif_out_folder = file.path(tempdir(), paste("MEMEChIP_InteTarget", as.numeric(Sys.time()), sep = "_"))
        rv$infer_inte_me_results <- tryCatch({
          MotifDiscovery(genome = genome_info, peak.df = peak_df, method = "MEMEChIP",
                         method.path = memechip_path, method.paras = input$infer_inte_me_other_paras, motif.db = input$infer_inte_me_motif_db,
                         bedtools.path = bedtools_path, perl.lib.path = perl_lib_path, out.folder = motif_out_folder, show.html = FALSE)
        },
        error = function(e) {
          showNotification(paste0('There was an error in motif enrichment: ', e), type = "error", duration = NULL)
          return(NULL)
        })
      }
    }
    # output
    output$infer_inte_me_enriched_table <- DT::renderDataTable({
      withProgress(message = 'Loading in progress',
                   detail = 'This may take a while...', value = 1, {
                     DT::datatable(rv$infer_inte_me_results,extensions = 'Buttons',
                                   options = list(
                                     pageLength = 10,
                                     lengthMenu = c(10, 20, 100),
                                     scrollX = FALSE,
                                     dom = 'lfrtipB',
                                     buttons = c('copy', 'csv', 'excel')
                                   ))})
    })
    # enriched motif
    output$infer_inte_me_enriched_down <- downloadHandler(
      filename =  function() {
        paste('DEbPeak_multiOmics_infer_targets', input$infer_inte_me_key, input$infer_inte_me_method, 'motif.tar', sep = "_")
      },
      content = function(file) {
        tar(tarfile = file,files = motif_out_folder)
      }
    )
    remove_modal_spinner()
  })

  ############################  Infer TFs (multi-omics)  ############################
  ############################  * Infer  ############################
  InteTFInfo = reactive({
    # rna da results
    if(isTruthy(input$tf_inte_rna_da)){
      tf_inte_rna_daf = input$tf_inte_rna_da$datapath
      rna_da_res = openxlsx::read.xlsx(tf_inte_rna_daf, rowNames = T)
    }else{
      if(input$tf_inte_load_data == TRUE){
        tf_inte_rna_daf = file.path(volumes["example"],"rna_da_res.xlsx")
        rna_da_res = openxlsx::read.xlsx(tf_inte_rna_daf, rowNames = T)
      }else{
        showNotification("Please provide the differential analysis results of RNA-seq, you can run 'DA' in 'Basic data analysis' ('Count-based data')!", type = "error", duration = NULL)
        rna_da_res = data.frame()
      }
    }
    # peak da results
    if(isTruthy(input$tf_inte_peak_da)){
      tf_inte_peak_daf = input$tf_inte_peak_da$datapath
      peak_da_res = openxlsx::read.xlsx(tf_inte_peak_daf, rowNames = T)
    }else{
      if(input$tf_inte_load_data == TRUE){
        tf_inte_peak_daf = file.path(volumes["example"],"atac_da_res.xlsx")
        peak_da_res = openxlsx::read.xlsx(tf_inte_peak_daf, rowNames = T)
      }else{
        showNotification("Please provide the differential analysis results of peak count-based data, you can run 'DA' in 'Basic data analysis' ('Count-based data')!", type = "error", duration = NULL)
        peak_da_res = data.frame()
      }
    }
    output <- list(rna_da_res = rna_da_res, peak_da_res = peak_da_res)
  })
  observe({
    if(input$tf_inte_method == "region"){
      updateSelectInput(session, "tf_inte_rna_merge", choices=c("none", setdiff(colnames(InteTFInfo()$rna_da_res), c("baseMean", "log2FoldChange", "lfcSE", "stat", "pvalue", "padj"))))
      updateSelectInput(session, "tf_inte_peak_merge", choices=c("none", setdiff(colnames(InteTFInfo()$peak_da_res), c("baseMean", "log2FoldChange", "lfcSE", "stat", "pvalue", "padj"))))
    }else{
      if(input$tf_inte_dist == 0){
        updateSelectInput(session, "tf_inte_rna_merge2", choices=c("none", setdiff(colnames(InteTFInfo()$rna_da_res), c("baseMean", "log2FoldChange", "lfcSE", "stat", "pvalue", "padj"))))
        updateSelectInput(session, "tf_inte_peak_merge2", choices=c("none", setdiff(colnames(InteTFInfo()$peak_da_res), c("baseMean", "log2FoldChange", "lfcSE", "stat", "pvalue", "padj"))))
      }else{
        updateSelectInput(session, "tf_inte_rna_merge3", choices=c("none", setdiff(colnames(InteTFInfo()$rna_da_res), c("baseMean", "log2FoldChange", "lfcSE", "stat", "pvalue", "padj"))))
      }
    }
  })
  # run
  observeEvent(input$tf_inte_run,{
    show_modal_spinner(spin = "trinity-rings",
                       text = HTML("<span style='font-size:125%; font-family: sans-serif;'><br>Analysis in progress ...<br>This might take a while.<br>Please wait a minute.</span>"))
    # prepare list
    rna_da_list = list(AllResults = InteTFInfo()$rna_da_res,
                       paras = list(signif = input$tf_inte_rna_signif, signif.threshold = input$tf_inte_rna_signif_threshold,
                                    l2fc.threshold = input$tf_inte_rna_lgc_threshold))
    peak_da_list = list(AllResults = InteTFInfo()$peak_da_res,
                        paras = list(signif = input$tf_inte_peak_signif, signif.threshold = input$tf_inte_peak_signif_threshold,
                                     l2fc.threshold = input$tf_inte_peak_lgc_threshold))
    if(input$tf_inte_rna_merge == "none"){
      tf_inte_rna_merge = NULL
    }else{
      tf_inte_rna_merge = input$tf_inte_rna_merge
    }
    if(input$tf_inte_peak_merge == "none"){
      tf_inte_peak_merge = NULL
    }else{
      tf_inte_peak_merge = input$tf_inte_peak_merge
    }
    if(input$tf_inte_rna_merge2 == "none"){
      tf_inte_rna_merge2 = NULL
    }else{
      tf_inte_rna_merge2 = input$tf_inte_rna_merge2
    }
    if(input$tf_inte_peak_merge2 == "none"){
      tf_inte_peak_merge2 = NULL
    }else{
      tf_inte_peak_merge2 = input$tf_inte_peak_merge2
    }
    if(input$tf_inte_rna_merge3 == "none"){
      tf_inte_rna_merge3 = NULL
    }else{
      tf_inte_rna_merge3 = input$tf_inte_rna_merge3
    }
    # run
    if(input$tf_inte_method == "region"){
      rv$tf_inte_res = tryCatch({
        RNAbPeak(rna.list = rna_da_list, peak.res = peak_da_list, peak.mode = "diff", peak.anno.key = input$tf_inte_anno_key,
                 rna.merge.key = tf_inte_rna_merge, peak.merge.key = tf_inte_peak_merge, enhancer = FALSE)
      },
      error = function(e) {
        showNotification(paste0('There was an error in integrating RNA-seq with peak count-based data to infer TFs: ', e), type = "error", duration = NULL)
        return(NULL)
      })
    }else{
      if(input$tf_inte_dist == 0){
        rv$tf_inte_res = tryCatch({
          RNAbPeak(rna.list = rna_da_list, peak.res = peak_da_list, peak.mode = "diff", peak.anno.key = "All",
                   rna.merge.key = tf_inte_rna_merge2, peak.merge.key = tf_inte_peak_merge2, enhancer = FALSE)
        },
        error = function(e) {
          showNotification(paste0('There was an error in integrating RNA-seq with peak count-based data to infer TFs: ', e), type = "error", duration = NULL)
          return(NULL)
        })
      }else{
        # check TxDb
        if (!isTruthy(rv$org.list$TxDb)) {
          showNotification("Please prepare genome and annotations (Configuration) first, require TxDb!", type = "error", duration = NULL)
        }
        rv$tf_inte_res = tryCatch({
          RNAbPeak(rna.list = rna_da_list, peak.res = peak_da_list, peak.mode = "diff", rna.merge.key = tf_inte_rna_merge3, enhancer = TRUE,
                   org.anno.list = rv$org.list, dis.threshold = input$tf_inte_dist, n.cores = 1,
                   peak.seqstyle = input$tf_inte_seq_type, txdb.seqstyle = input$tf_inte_txdb_seqtype)
        },
        error = function(e) {
          showNotification(paste0('There was an error in integrating RNA-seq with peak count-based data to infer TFs: ', e), type = "error", duration = NULL)
          return(NULL)
        })
        updateSelectInput(session, "inte_cret_key", choices=unique(rv$tf_inte_res$Type))
        updateSelectInput(session, "inte_cret_gene_key", choices=setdiff(colnames(rv$tf_inte_res),
                                                                         c("Peak_Peak", "Peak_log2FoldChange", "Peak_abundance", "Peak_signif", "Peak_regulation", "RNA_log2FoldChange",
                                                                           "RNA_abundance", "RNA_signif", "RNA_regulation", "Type", "Peak_Near_Distance")))
      }
    }
    # table
    output$tf_inte_table <- DT::renderDataTable({
      withProgress(message = 'Loading in progress',
                   detail = 'This may take a while...', value = 1, {
                     DT::datatable(rv$tf_inte_res, extensions = 'Buttons',
                                   options = list(
                                     pageLength = 10,
                                     lengthMenu = c(10, 20, 100),
                                     scrollX = FALSE,
                                     dom = 'lfrtipB',
                                     buttons = c('copy', 'csv', 'excel')
                                   ))})
    })
    output$tf_inte_table_down <- downloadHandler(
      filename =  function() {
        paste('DEbPeak_multiOmics_infer_tfs', input$tf_inte_method, "res.xlsx", sep = "_")
      },
      content = function(file) {
        openxlsx::write.xlsx(x = rv$tf_inte_res, row.names=FALSE, file = file)
      }
    )
    # update
    updateSelectInput(session, "tf_inte_label_key", choices=setdiff(colnames(rv$tf_inte_res),
                                                                    c("Peak_Peak", "Peak_log2FoldChange", "Peak_abundance", "Peak_signif", "Peak_regulation", "RNA_log2FoldChange",
                                                                      "RNA_abundance", "RNA_signif", "RNA_regulation", "Type", "Peak_Near_Distance")))
    updateSelectInput(session, "tf_inte_fe_key", choices=unique(rv$tf_inte_res$Type))
    updateSelectInput(session, "tf_inte_gene_key", choices=setdiff(colnames(rv$tf_inte_res),
                                                                   c("Peak_Peak", "Peak_log2FoldChange", "Peak_abundance", "Peak_signif", "Peak_regulation", "RNA_log2FoldChange",
                                                                     "RNA_abundance", "RNA_signif", "RNA_regulation", "Type", "Peak_Near_Distance")))
    updateSelectInput(session, "tf_inte_me_key", choices=unique(rv$tf_inte_res$Type))
    updateSelectInput(session, "inte_tfcre_key", choices=unique(rv$tf_inte_res$Type))

    remove_modal_spinner()
  })

  # plot
  observeEvent(input$tf_inte_plot_run,{
    show_modal_spinner(spin = "trinity-rings",
                       text = HTML("<span style='font-size:125%; font-family: sans-serif;'><br>Analysis in progress ...<br>This might take a while.<br>Please wait a minute.</span>"))
    # check inputs
    if (!isTruthy(rv$tf_inte_res)) {
      showNotification("Please run TF inference (InferTFs) first", type = "error", duration = NULL)
    }
    # label gene
    if(isTruthy(input$tf_inte_label_gene)){
      tf_inte_label_gene = unlist(lapply(strsplit(x=input$tf_inte_label_gene,split = ","), function(x){gsub(pattern = " +",replacement = "",x=x)}))
      label_gene_df = data.frame(Gene = tf_inte_label_gene)
    }else{
      tf_inte_label_gene = NULL
      label_gene_df = NULL
    }
    tf_inte_color = unlist(lapply(strsplit(x=input$tf_inte_color,split = ","), function(x){gsub(pattern = " +",replacement = "",x=x)}))
    tf_inte_size = unlist(lapply(strsplit(x=input$tf_inte_size,split = ","), function(x){gsub(pattern = " +",replacement = "",x=x)})) %>% as.numeric()
    if(input$tf_inte_corr == "true"){
      tf_inte_corr = TRUE
    }else{
      tf_inte_corr = FALSE
    }
    # run
    rv$tf_inte_plot_res = tryCatch({
      InteDiffQuad(inte.res = rv$tf_inte_res, inte.type = "RNAbPeak",
                   point.alpha = input$tf_inte_alpha, point.size.vec = tf_inte_size,
                   l2fc.threshold.x = input$tf_inte_rna_lgc_threshold, l2fc.threshold.y = input$tf_inte_peak_lgc_threshold, linetype = 2,
                   point.color.vec = tf_inte_color, legend.pos = input$tf_inte_legend_position, show.corr = tf_inte_corr,
                   gene.key = input$tf_inte_label_key, label.df = label_gene_df)
    },
    error = function(e) {
      showNotification(paste0('There was an error in visualizing TF inference results: ', e), type = "error", duration = NULL)
      ggplot() +
        theme_void() +
        geom_text(aes(0, 0, label = "N/A")) +
        xlab(NULL)
    })
    rv$tf_inte_plot_i <- tryCatch({
      InteDiffQuadi(inte.res = rv$tf_inte_res, inte.type = "RNAbPeak", gene.key = input$tf_inte_label_key, point.alpha = input$tf_inte_alpha, point.size = 4,
                    l2fc.threshold.x = input$tf_inte_rna_lgc_threshold, l2fc.threshold.y = input$tf_inte_peak_lgc_threshold, linetype = 2, point.color.vec = tf_inte_color)
    },
    error = function(e) {
      showNotification(paste0('There was an error in visualizing TF inference results (interactive): ', e), type = "error", duration = NULL)
      return(NULL)
    })
    # interactive
    tf_inte_quad_i_w <- Waiter$new(id = "tf_inte_quad_i", html = spin_loader(), color = "white")
    output$tf_inte_quad_i <- renderPlotly({
      tf_inte_quad_i_w$show()
      rv$tf_inte_plot_i
    })
    # plot
    tf_inte_quad_w <- Waiter$new(id = "tf_inte_quad", html = spin_loader(), color = "white")
    output$tf_inte_quad <- renderPlot({
      tf_inte_quad_w$show()
      rv$tf_inte_plot_res
    }, height = input$tf_inte_plot_height, width = input$tf_inte_plot_width)
    output$tf_inte_quad_down <- downloadHandler(
      filename =  function() {
        'DEbPeak_multiOmics_infer_tfs_quad_plot.pdf'
      },
      content = function(file) {
        par(mar=c(1,1,1,1))
        pdf(file = file,width = input$tf_inte_plot_width/100,height = input$tf_inte_plot_height/100)
        print(rv$tf_inte_plot_res)
        dev.off()
      }
    )

    remove_modal_spinner()
  })

  ###################################  * FEA  ###################################
  observeEvent(input$tf_inte_fea_run,{
    show_modal_spinner(spin = "trinity-rings",
                       text = HTML("<span style='font-size:125%; font-family: sans-serif;'><br>Analysis in progress ...<br>This might take a while.<br>Please wait a minute.</span>"))
    # check inputs
    if (!isTruthy(rv$tf_inte_res)) {
      showNotification("Please run TF inference (InferTFs) first", type = "error", duration = NULL)
    }
    if (!isTruthy(rv$org.list$OrgDB)) {
      showNotification("Please prepare genome and annotations (Configuration) first, require OrgDB!", type = "error", duration = NULL)
    }
    # run
    rv$tf_inte_fea_res = tryCatch({
      InteFE(inte.res = rv$tf_inte_res, fe.key = input$tf_inte_fe_key, org.anno.list = rv$org.list, gene.key = input$tf_inte_gene_key,
             gene.type = input$tf_inte_go_gene_type, go.type = input$tf_inte_go_type, enrich.pvalue = input$tf_inte_go_enrich_pvalue, enrich.qvalue = input$tf_inte_go_enrich_qvalue,
             padj.method = input$tf_inte_go_padj_method, show.term = input$tf_inte_go_show_term, str.width = input$tf_inte_go_term_width, save = FALSE)
    },
    error = function(e) {
      showNotification(paste0('There was an error in GO enrichment: ', e), type = "error", duration = NULL)
      return(NULL)
    })
    # table
    output$tf_inte_go_table <- DT::renderDataTable({
      withProgress(message = 'Loading in progress',
                   detail = 'This may take a while...', value = 1, {
                     DT::datatable(rv$tf_inte_fea_res$table, extensions = 'Buttons',
                                   options = list(
                                     pageLength = 10,
                                     lengthMenu = c(10, 20, 100),
                                     scrollX = FALSE,
                                     dom = 'lfrtipB',
                                     buttons = c('copy', 'csv', 'excel')
                                   ))})
    })
    output$tf_inte_go_table_down <- downloadHandler(
      filename =  function() {
        paste('DEbPeak_multiOmics_infer_tfs', input$tf_inte_fe_key, "GO_results.xlsx", sep = "_")
      },
      content = function(file) {
        openxlsx::write.xlsx(x = rv$tf_inte_fea_res$table, row.names=TRUE, file = file)
      }
    )
    # plot
    tf_inte_go_plot_w <- Waiter$new(id = "tf_inte_go_plot", html = spin_loader(), color = "white")
    output$tf_inte_go_plot <- renderPlot({
      tf_inte_go_plot_w$show()
      rv$tf_inte_fea_res$plot
    }, height = input$tf_inte_go_plot_height, width = input$tf_inte_go_plot_width)
    output$tf_inte_go_plot_down <- downloadHandler(
      filename =  function() {
        paste('DEbPeak_multiOmics_infer_tfs', input$tf_inte_fe_key, "GO_results.pdf", sep = "_")
      },
      content = function(file) {
        par(mar=c(1,1,1,1))
        pdf(file = file,width = input$tf_inte_go_plot_width/100,height = input$tf_inte_go_plot_height/100)
        print(rv$tf_inte_fea_res$plot)
        dev.off()
      }
    )

    remove_modal_spinner()
  })

  ############################  * Motif enrichment  ############################
  observeEvent(input$tf_inte_me_run,{
    show_modal_spinner(spin = "trinity-rings",
                       text = HTML("<span style='font-size:125%; font-family: sans-serif;'><br>Analysis in progress ...<br>This might take a while.<br>Please wait a minute.</span>"))
    # check inputs
    if (!isTruthy(rv$tf_inte_res)) {
      showNotification("Please run TF inference (InferTFs) first", type = "error", duration = NULL)
    }
    # genome
    if(input$tf_inte_me_method == "HOMER"){
      if(input$tf_inte_me_genome == "custom"){
        if (!isTruthy(input$tf_inte_me_genome_file)) {
          showNotification("Please provide the genome fasta file!", type = "error", duration = NULL)
        }
        genome_info = input$tf_inte_me_genome_file$datapath
      }else{
        genome_info = input$tf_inte_me_genome
      }
    }else{
      if (!isTruthy(input$tf_inte_me_genome_file2)) {
        showNotification("Please provide the genome fasta file!", type = "error", duration = NULL)
      }
      if (!isTruthy(input$tf_inte_me_motif_db)) {
        showNotification("Please provide the motif file!", type = "error", duration = NULL)
      }
      genome_info = input$tf_inte_me_genome_file2$datapath
    }
    # motif enrichment
    # run
    if(input$tf_inte_me_method == "HOMER"){
      motif_out_folder = file.path(tempdir(), paste("HOMER_InteTFs", as.numeric(Sys.time()), sep = "_"))
      rv$tf_inte_me_results <- tryCatch({
        MotifDiscovery(genome = genome_info, inte.res = rv$tf_inte_res, motif.key = input$tf_inte_me_key,
                       peak.mode = "diff", method = "HOMER",
                       method.path = homer_path, method.paras = input$tf_inte_me_other_paras, out.folder = motif_out_folder, show.html = FALSE)
      },
      error = function(e) {
        showNotification(paste0('There was an error in motif enrichment: ', e), type = "error", duration = NULL)
        return(NULL)
      })
      updateSelectInput(session, "inte_tfcre_motif", choices=unique(rv$tf_inte_me_results[, "Motif Name"]))
    }else{
      motif_out_folder = file.path(tempdir(), paste("MEMEChIP_InteTFs", as.numeric(Sys.time()), sep = "_"))
      rv$tf_inte_me_results <- tryCatch({
        MotifDiscovery(genome = genome_info, inte.res = rv$tf_inte_res, motif.key = input$tf_inte_me_key,
                       peak.mode = "diff", method = "MEMEChIP",
                       method.path = memechip_path, method.paras = input$tf_inte_me_other_paras, motif.db = input$tf_inte_me_motif_db,
                       bedtools.path = bedtools_path, perl.lib.path = perl_lib_path, out.folder = motif_out_folder, show.html = FALSE)
      },
      error = function(e) {
        showNotification(paste0('There was an error in motif enrichment: ', e), type = "error", duration = NULL)
        return(NULL)
      })
    }
    # output
    output$tf_inte_me_enriched_table <- DT::renderDataTable({
      withProgress(message = 'Loading in progress',
                   detail = 'This may take a while...', value = 1, {
                     DT::datatable(rv$tf_inte_me_results,extensions = 'Buttons',
                                   options = list(
                                     pageLength = 10,
                                     lengthMenu = c(10, 20, 100),
                                     scrollX = FALSE,
                                     dom = 'lfrtipB',
                                     buttons = c('copy', 'csv', 'excel')
                                   ))})
    })
    # enriched motif
    output$tf_inte_me_enriched_down <- downloadHandler(
      filename =  function() {
        paste('DEbPeak_multiOmics_infer_tfs', input$tf_inte_me_key, input$tf_inte_me_method, 'motif.tar', sep = "_")
      },
      content = function(file) {
        tar(tarfile = file,files = motif_out_folder)
      }
    )
    remove_modal_spinner()
  })

  ############################  * Network  ############################
  ############################  ** TF-CRE  ############################
  observeEvent(input$inte_tfcre_map_run,{
    show_modal_spinner(spin = "trinity-rings",
                       text = HTML("<span style='font-size:125%; font-family: sans-serif;'><br>Analysis in progress ...<br>This might take a while.<br>Please wait a minute.</span>"))
    if(input$tf_inte_me_method == "HOMER"){
      # check the inputs
      if (!isTruthy(rv$org.list$BSgenome)) {
        showNotification("Please prepare genome and annotations (Configuration) first, require BSgenome!", type = "error", duration = NULL)
      }
      if (!isTruthy(rv$tf_inte_res)) {
        showNotification("Please run TF inference (InferTFs) first", type = "error", duration = NULL)
      }
      # prepare peak vec
      peaks_vec = rv$tf_inte_res[rv$tf_inte_res$Type == input$inte_tfcre_key, "Peak_Peak"]
      # prepare motif list
      motif_list = tryCatch({
        all.am = PrepareMotif(source = "chromVARmotifs", set.name = "homer_pwms")
        all.am[match(input$inte_tfcre_motif, names(all.am))]
      },
      error = function(e) {
        showNotification(paste0('There was an error in preparing motif from chromVARmotifs: ', e), type = "error", duration = NULL)
        return(NULL)
      })
      # infer targets
      rv$inte_tfcre_map_res <- tryCatch({
        MapPeak2Motif(motif.list = motif_list, org.anno.list = rv$org.list, peak.vec = peaks_vec, pvalue = input$inte_tfcre_pvalue)
      },
      error = function(e) {
        showNotification(paste0('There was an error in mapping peaks to motifs: ', e), type = "error", duration = NULL)
        return(NULL)
      })
      # output
      output$inte_tfcre_table <- DT::renderDataTable({
        withProgress(message = 'Loading in progress',
                     detail = 'This may take a while...', value = 1, {
                       DT::datatable(rv$inte_tfcre_map_res,extensions = 'Buttons',
                                     options = list(
                                       pageLength = 10,
                                       lengthMenu = c(10, 20, 100),
                                       scrollX = FALSE,
                                       dom = 'lfrtipB',
                                       buttons = c('copy', 'csv', 'excel')
                                     ))})
      })
      output$inte_tfcre_table_down <- downloadHandler(
        filename =  function() {
          'DEbPeak_multiOmics_infer_tfs_tfcre_network.xlsx'
        },
        content = function(file) {
          openxlsx::write.xlsx(x = rv$inte_tfcre_map_res, row.names=FALSE, file = file, row.names = FALSE)
        }
      )

      # update
      updateSelectInput(session, "inte_tfcre_subset_motif", choices=unique(rv$inte_tfcre_map_res$motif))
      updateSelectInput(session, "inte_tfcre_label_motif", choices=unique(rv$inte_tfcre_map_res$motif))

    }else{
      showNotification("The TF-CRE network is only available for motif enrichment using HOMER!", type = "error", duration = NULL)
    }

    remove_modal_spinner()
  })
  # plot
  observeEvent(input$inte_tfcre_run,{
    show_modal_spinner(spin = "trinity-rings",
                       text = HTML("<span style='font-size:125%; font-family: sans-serif;'><br>Analysis in progress ...<br>This might take a while.<br>Please wait a minute.</span>"))
    # check inputs
    if (!isTruthy(rv$inte_tfcre_map_res)) {
      showNotification("Please run TF-CRE network first!", type = "error", duration = NULL)
    }
    # subset
    if(isTruthy(input$inte_tfcre_subset_peak)){
      viz_subset_peak = unlist(lapply(strsplit(x=input$inte_tfcre_subset_peak,split = ","), function(x){gsub(pattern = " +",replacement = "",x=x)}))
    }else{
      viz_subset_peak = NULL
    }
    if(isTruthy(input$inte_tfcre_subset_motif)){
      viz_subset = c(viz_subset_peak, input$inte_tfcre_subset_motif)
    }else{
      viz_subset = viz_subset_peak
    }
    # label
    if(isTruthy(input$inte_tfcre_label_peak)){
      viz_label_peak = unlist(lapply(strsplit(x=input$inte_tfcre_label_peak,split = ","), function(x){gsub(pattern = " +",replacement = "",x=x)}))
    }else{
      viz_label_peak = NULL
    }
    if(isTruthy(input$inte_tfcre_label_motif)){
      viz_label = c(viz_label_peak, input$inte_tfcre_label_motif)
    }else{
      viz_label = viz_label_peak
    }
    node_color = unlist(lapply(strsplit(x=input$inte_tfcre_nc,split = ","), function(x){gsub(pattern = " +",replacement = "",x=x)}))
    node_size = unlist(lapply(strsplit(x=input$inte_tfcre_ns,split = ","), function(x){gsub(pattern = " +",replacement = "",x=x)})) %>% as.numeric()
    # run
    rv$inte_tfcre_res = tryCatch({
      GRNPlot(grn.res = rv$inte_tfcre_map_res, method = "MapMotif",
              subset.genes = viz_subset, weight.threshold = input$inte_tfcre_threshold,
              tf.vec = NULL, show.labels = viz_label, layout = input$inte_tfcre_layout,
              edge.width = input$inte_tfcre_ew, edge.color = input$inte_tfcre_ec, edge.alpha = input$inte_tfcre_ea,
              node.size.vec = node_size, node.color.vec = node_color, node.alpha = input$inte_tfcre_na,
              node.label.size = input$inte_tfcre_nls, node.label.color = input$inte_tfcre_nlc, node.label.len = input$inte_tfcre_nll)
    },
    error = function(e) {
      showNotification(paste0('There was an error in visualizing TF-CRE network: ', e), type = "error", duration = NULL)
      return(NULL)
    })
    # output
    inte_tfcre_plot_w <- Waiter$new(id = "inte_tfcre_plot", html = spin_loader(), color = "white")
    output$inte_tfcre_plot <- renderPlot({
      inte_tfcre_plot_w$show()
      rv$inte_tfcre_res
    }, height = input$inte_tfcre_height, width = input$inte_tfcre_width)
    output$inte_tfcre_plot_down <- downloadHandler(
      filename =  function() {
        'DEbPeak_multiOmics_infer_tfs_tfcre_network.pdf'
      },
      content = function(file) {
        par(mar=c(1,1,1,1))
        pdf(file = file,width = input$inte_tfcre_width/100,height = input$inte_tfcre_height/100)
        print(rv$inte_tfcre_res)
        dev.off()
      }
    )

    remove_modal_spinner()
  })
  ############################  ** CRE-target  ############################
  observeEvent(input$inte_cret_viz_run,{
    show_modal_spinner(spin = "trinity-rings",
                       text = HTML("<span style='font-size:125%; font-family: sans-serif;'><br>Analysis in progress ...<br>This might take a while.<br>Please wait a minute.</span>"))
    if(input$tf_inte_method == "distance" && input$tf_inte_dist > 0){
      # check inputs
      if (!isTruthy(rv$tf_inte_res)) {
        showNotification("Please run TF inference (InferTFs) first", type = "error", duration = NULL)
      }
      # subset
      if(isTruthy(input$inte_cret_subset_peak)){
        viz_subset_peak = unlist(lapply(strsplit(x=input$inte_cret_subset_peak,split = ","), function(x){gsub(pattern = " +",replacement = "",x=x)}))
      }else{
        viz_subset_peak = NULL
      }
      if(isTruthy(input$inte_cret_subset_gene)){
        viz_subset_gene = unlist(lapply(strsplit(x=input$inte_cret_subset_gene,split = ","), function(x){gsub(pattern = " +",replacement = "",x=x)}))
      }else{
        viz_subset_gene = NULL
      }
      # label
      if(isTruthy(input$inte_cret_label)){
        if(input$inte_cret_label == "true"){
          viz_label = TRUE
        }else{
          viz_label = unlist(lapply(strsplit(x=input$inte_cret_label,split = ","), function(x){gsub(pattern = " +",replacement = "",x=x)}))
        }
      }else{
        viz_label = NULL
      }
      node_color = unlist(lapply(strsplit(x=input$inte_cret_nc,split = ","), function(x){gsub(pattern = " +",replacement = "",x=x)}))
      node_size = unlist(lapply(strsplit(x=input$inte_cret_ns,split = ","), function(x){gsub(pattern = " +",replacement = "",x=x)})) %>% as.numeric()
      # run
      rv$inte_cret_res = tryCatch({
        InteNet(inte.res = rv$tf_inte_res, vis.key = input$inte_cret_key, gene.key = input$inte_cret_gene_key, subset.gene = viz_subset_gene, subset.peak = viz_subset_peak,
                show.labels = viz_label, layout = input$inte_cret_layout, edge.width = input$inte_cret_ew, edge.color = input$inte_cret_ec, edge.alpha = input$inte_cret_ea,
                node.size.vec = node_size, node.color.vec = node_color, node.alpha = input$inte_cret_na,
                node.label.size = input$inte_cret_nls, node.label.color = input$inte_cret_nlc, node.label.len = input$inte_cret_nll)
      },
      error = function(e) {
        showNotification(paste0('There was an error in visualizing CRE-target network: ', e), type = "error", duration = NULL)
        return(NULL)
      })
      # output
      inte_cret_plot_w <- Waiter$new(id = "inte_cret_plot", html = spin_loader(), color = "white")
      output$inte_cret_plot <- renderPlot({
        inte_cret_plot_w$show()
        rv$inte_cret_res
      }, height = input$inte_cret_height, width = input$inte_cret_width)
      output$inte_cret_plot_down <- downloadHandler(
        filename =  function() {
          'DEbPeak_multiOmics_infer_tfs_cretarget_network.pdf'
        },
        content = function(file) {
          par(mar=c(1,1,1,1))
          pdf(file = file,width = input$inte_cret_width/100,height = input$inte_cret_height/100)
          print(rv$inte_cret_res)
          dev.off()
        }
      )
    }else{
      showNotification("The CRE-target network is only available for assigning peaks to genes based on distance (not nearest genes and region-based)!", type = "error", duration = NULL)
    }

    remove_modal_spinner()
  })
  ############################  Infer GRN (multi-omics)  ############################
  ############################  * Infer  ############################
  observeEvent(input$grn_inte_run,{
    show_modal_spinner(spin = "trinity-rings",
                       text = HTML("<span style='font-size:125%; font-family: sans-serif;'><br>Analysis in progress ...<br>This might take a while.<br>Please wait a minute.</span>"))
    # check inputs
    if (!isTruthy(rv$org.list$BSgenome) || !isTruthy(rv$org.list$TxDb)) {
      showNotification("Please prepare genome and annotations (Configuration) first, require BSgenome and TxDb!", type = "error", duration = NULL)
    }
    # rna mat
    if(isTruthy(input$grn_inte_rna_mat)){
      rna_matf = input$grn_inte_rna_mat$datapath
    }else{
      if(input$grn_inte_load_data == TRUE){
        rna_matf = file.path(volumes["example"],"InteGRN_rna_rawCount.txt")
      }else{
        showNotification("Please provide the raw count matrix of RNA-seq!", type = "error", duration = NULL)
        rna_matf = NULL
      }
    }
    # prepare dds
    rna_dds = tryCatch({
      rna.mat = read.table(file = rna_matf, sep = "\t")
      Loading2DESeq2(mat = rna.mat, meta = NULL, group.key = NULL)
    },
    error = function(e) {
      showNotification(paste0('There was an error in preparing dds of RNA-seq: ', e), type = "error", duration = NULL)
      return(NULL)
    })
    # peak mat
    if(isTruthy(input$grn_inte_peak_mat)){
      peak_matf = input$grn_inte_peak_mat$datapath
    }else{
      if(input$grn_inte_load_data == TRUE){
        peak_matf = file.path(volumes["example"],"InteGRN_atac_rawCount.txt")
      }else{
        showNotification("Please provide the raw count matrix of RNA-seq!", type = "error", duration = NULL)
        peak_matf = NULL
      }
    }
    # prepare dds
    peak_dds = tryCatch({
      peak.mat = read.table(file = peak_matf, sep = "\t")
      Loading2DESeq2(mat = peak.mat, meta = NULL, group.key = NULL)
    },
    error = function(e) {
      showNotification(paste0('There was an error in preparing dds of peak count-based data: ', e), type = "error", duration = NULL)
      return(NULL)
    })
    # infer targets
    rv$grn_inte_res <- tryCatch({
      GenePeakCor(rna.list = list(daobj = rna_dds), peak.list = list(daobj = peak_dds), org.anno.list = rv$org.list, cor.method = input$grn_inte_cor_method,
                  cor.threshold = input$grn_inte_cor_threshold, dis.threshold = input$grn_inte_dist, n.cores = 1, peak.seqstyle = input$grn_inte_seq_type,
                  txdb.seqstyle = input$grn_inte_txdb_seqtype, bg.method = input$grn_inte_bg_method, bg.num = input$grn_inte_bg_num, padj.method = input$grn_inte_padj_method)
    },
    error = function(e) {
      showNotification(paste0('There was an error in calculating gene-peak correlations: ', e), type = "error", duration = NULL)
      return(NULL)
    })
    # output
    output$grn_inte_table <- DT::renderDataTable({
      withProgress(message = 'Loading in progress',
                   detail = 'This may take a while...', value = 1, {
                     DT::datatable(rv$grn_inte_res$cor,extensions = 'Buttons',
                                   options = list(
                                     pageLength = 10,
                                     lengthMenu = c(10, 20, 100),
                                     scrollX = FALSE,
                                     dom = 'lfrtipB',
                                     buttons = c('copy', 'csv', 'excel')
                                   ))})
    })
    output$grn_inte_table_down <- downloadHandler(
      filename =  function() {
        'DEbPeak_multiOmics_infer_grn_gene_peak_correlations.xlsx'
      },
      content = function(file) {
        openxlsx::write.xlsx(x = rv$grn_inte_res$cor, row.names=FALSE, file = file, row.names = FALSE)
      }
    )

    # update
    updateSelectInput(session, "grn_inte_viz_gene", choices=unique(rv$grn_inte_res$cor$Near_Gene))
    updateSelectInput(session, "grn_inte_viz_peak", choices=unique(rv$grn_inte_res$cor$Peak_Peak))

    remove_modal_spinner()
  })
  # plot
  observeEvent(input$grn_inte_plot_run,{
    show_modal_spinner(spin = "trinity-rings",
                       text = HTML("<span style='font-size:125%; font-family: sans-serif;'><br>Analysis in progress ...<br>This might take a while.<br>Please wait a minute.</span>"))
    # check inputs
    if (!isTruthy(rv$grn_inte_res)) {
      showNotification("Please run GRN inference (InferGRN) first", type = "error", duration = NULL)
    }
    # label gene
    if(isTruthy(input$grn_inte_label_gene)){
      grn_inte_label_gene = unlist(lapply(strsplit(x=input$grn_inte_label_gene,split = ","), function(x){gsub(pattern = " +",replacement = "",x=x)}))
    }else{
      grn_inte_label_gene = NULL
    }
    # label peak
    if(isTruthy(input$grn_inte_label_peak)){
      grn_inte_label_peak = unlist(lapply(strsplit(x=input$grn_inte_label_peak,split = ","), function(x){gsub(pattern = " +",replacement = "",x=x)}))
    }else{
      grn_inte_label_peak = NULL
    }
    group_color = unlist(lapply(strsplit(x=input$grn_inte_color,split = ","), function(x){gsub(pattern = " +",replacement = "",x=x)}))
    zscore_range = unlist(lapply(strsplit(x=input$grn_inte_range,split = ","), function(x){gsub(pattern = " +",replacement = "",x=x)})) %>% as.numeric()
    zscore_range_color = unlist(lapply(strsplit(x=input$grn_inte_range_color,split = ","), function(x){gsub(pattern = " +",replacement = "",x=x)}))
    # run
    rv$grn_inte_plot_res = tryCatch({
      # filter peak
      cor4plot = rv$grn_inte_res
      cor4plot$cor = cor4plot$cor %>%
        dplyr::filter(abs(Correlation) > input$grn_inte_heat_threshold) %>% dplyr::filter(Near_Distance < input$grn_inte_heat_dist) %>%
        dplyr::arrange(desc(Correlation))
      CorHeatmap(cor.res = cor4plot, mark.genes = grn_inte_label_gene, mark.peaks = grn_inte_label_peak, group.color.vec = group_color,
                 exp.range.vec = zscore_range, exp.color.vec = zscore_range_color, heatmap.height = input$grn_inte_heat_height,
                 heatmap.width = input$grn_inte_heat_width, col.gap = 2, legend.height = input$grn_inte_legend_height, link.height = input$grn_inte_link_height)
    },
    error = function(e) {
      showNotification(paste0('There was an error in visualizing GRN inference results: ', e), type = "error", duration = NULL)
      ggplot() +
        theme_void() +
        geom_text(aes(0, 0, label = "N/A")) +
        xlab(NULL)
    })
    # plot
    grn_inte_plot_w <- Waiter$new(id = "grn_inte_plot", html = spin_loader(), color = "white")
    output$grn_inte_plot <- renderPlot({
      grn_inte_plot_w$show()
      rv$grn_inte_plot_res
    }, height = input$grn_inte_height, width = input$grn_inte_width)
    output$grn_inte_plot_down <- downloadHandler(
      filename =  function() {
        'DEbPeak_multiOmics_infer_grn_gene_peak_correlations_heatmap.pdf'
      },
      content = function(file) {
        par(mar=c(1,1,1,1))
        pdf(file = file,width = input$grn_inte_width/100,height = input$grn_inte_height/100)
        print(rv$grn_inte_plot_res)
        dev.off()
      }
    )

    remove_modal_spinner()
  })
  ############################  * Visualize  ############################
  observeEvent(input$infergrn_inte_viz_run,{
    show_modal_spinner(spin = "trinity-rings",
                       text = HTML("<span style='font-size:125%; font-family: sans-serif;'><br>Analysis in progress ...<br>This might take a while.<br>Please wait a minute.</span>"))
    # check inputs
    if (!isTruthy(rv$grn_inte_res)) {
      showNotification("Please run GRN inference (InferGRN) first", type = "error", duration = NULL)
    }
    # run
    rv$grn_inte_viz_res = tryCatch({
      CorScatter(cor.res = rv$grn_inte_res, gene = input$grn_inte_viz_gene, peak = input$grn_inte_viz_peak)
    },
    error = function(e) {
      showNotification(paste0('There was an error in visualizing a given gene-peak correlation: ', e), type = "error", duration = NULL)
      ggplot() +
        theme_void() +
        geom_text(aes(0, 0, label = "N/A")) +
        xlab(NULL)
    })
    # plot
    grn_inte_viz_w <- Waiter$new(id = "grn_inte_viz", html = spin_loader(), color = "white")
    output$grn_inte_viz <- renderPlot({
      grn_inte_viz_w$show()
      rv$grn_inte_viz_res
    }, height = input$grn_inte_viz_height, width = input$grn_inte_viz_width)
    output$grn_inte_viz_down <- downloadHandler(
      filename =  function() {
        'DEbPeak_multiOmics_infer_grn_gene_peak_correlations_heatmap.pdf'
        paste('DEbPeak_multiOmics_infer_grn', input$grn_inte_viz_gene, input$grn_inte_viz_peak, "correlation.pdf")
      },
      content = function(file) {
        par(mar=c(1,1,1,1))
        pdf(file = file,width = input$grn_inte_viz_width/100,height = input$grn_inte_viz_height/100)
        print(rv$grn_inte_viz_res)
        dev.off()
      }
    )

    remove_modal_spinner()
  })
  ############################  * CRE-target  ############################
  observeEvent(input$grn_cret_viz_run,{
    show_modal_spinner(spin = "trinity-rings",
                       text = HTML("<span style='font-size:125%; font-family: sans-serif;'><br>Analysis in progress ...<br>This might take a while.<br>Please wait a minute.</span>"))
    # check inputs
    if (!isTruthy(rv$grn_inte_res)) {
      showNotification("Please run GRN inference (InferGRN) first", type = "error", duration = NULL)
    }
    # subset
    if(isTruthy(input$grn_cret_subset_peak)){
      viz_subset_peak = unlist(lapply(strsplit(x=input$grn_cret_subset_peak,split = ","), function(x){gsub(pattern = " +",replacement = "",x=x)}))
    }else{
      viz_subset_peak = NULL
    }
    if(isTruthy(input$grn_cret_subset_gene)){
      viz_subset_gene = unlist(lapply(strsplit(x=input$grn_cret_subset_gene,split = ","), function(x){gsub(pattern = " +",replacement = "",x=x)}))
    }else{
      viz_subset_gene = NULL
    }
    # label
    if(isTruthy(input$grn_cret_label)){
      if(input$grn_cret_label == "true"){
        viz_label = TRUE
      }else{
        viz_label = unlist(lapply(strsplit(x=input$grn_cret_label,split = ","), function(x){gsub(pattern = " +",replacement = "",x=x)}))
      }
    }else{
      viz_label = NULL
    }
    node_color = unlist(lapply(strsplit(x=input$grn_cret_nc,split = ","), function(x){gsub(pattern = " +",replacement = "",x=x)}))
    node_size = unlist(lapply(strsplit(x=input$grn_cret_ns,split = ","), function(x){gsub(pattern = " +",replacement = "",x=x)})) %>% as.numeric()
    # run
    rv$grn_cret_res = tryCatch({
      InteNet(inte.res = rv$grn_inte_res$cor, vis.key = input$grn_cret_key, gene.key = NULL, subset.gene = viz_subset_gene, subset.peak = viz_subset_peak,
              show.labels = viz_label, layout = input$grn_cret_layout, edge.width = input$grn_cret_ew, edge.color = input$grn_cret_ec, edge.alpha = input$grn_cret_ea,
              node.size.vec = node_size, node.color.vec = node_color, node.alpha = input$grn_cret_na,
              node.label.size = input$grn_cret_nls, node.label.color = input$grn_cret_nlc, node.label.len = input$grn_cret_nll)
    },
    error = function(e) {
      showNotification(paste0('There was an error in visualizing CRE-target network: ', e), type = "error", duration = NULL)
      return(NULL)
    })
    # output
    grn_cret_plot_w <- Waiter$new(id = "grn_cret_plot", html = spin_loader(), color = "white")
    output$grn_cret_plot <- renderPlot({
      grn_cret_plot_w$show()
      rv$grn_cret_res
    }, height = input$grn_cret_height, width = input$grn_cret_width)
    output$grn_cret_plot_down <- downloadHandler(
      filename =  function() {
        'DEbPeak_multiOmics_infer_grn_cretarget_network.pdf'
      },
      content = function(file) {
        par(mar=c(1,1,1,1))
        pdf(file = file,width = input$grn_cret_width/100,height = input$grn_cret_height/100)
        print(rv$grn_cret_res)
        dev.off()
      }
    )

    remove_modal_spinner()
  })
})
