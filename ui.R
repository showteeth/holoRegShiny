############################  library  ############################
library(shiny)
library(shinyBS)
library(shinydashboard)
library(waiter)
library(plotly)

options(lifecycle_verbosity = "quiet")

add_help <- function(id, color="#00c0ef", size="medium", style=""){
  out <- paste0("<i class='fa fa-question-circle'
                style = 'color:",color,";
                font-size:",size,";
                font-family:\"Font Awesome 5 Free\";",style,"'
                id='",id,"'></i>")

  HTML(out)
}

overview_html <- HTML(r"(
<p><code>holoReg</code> aims to <strong>reveal gene expression regulation via single-omics analyses (RNA-seq and ATAC-seq) and multi-omics integration (RNA-seq, ChIP-seq, and ATAC-seq)</strong>. The functions of the <strong>sidebar menu and submenus</strong> are as follows:</p>

<ul>
  <li><strong>Prepare</strong>:
    <ul>
      <li><strong>Configuration</strong>: prepare genome and annotations for <strong>well-studied and less-studied species</strong> (<code>OrgDB</code>, <code>TxDb</code>, <code>BSgenome</code>, and <code>organism.code</code> (KEGG mappings)).</li>
    </ul>
  </li>
  <li><strong>Basic data analyses</strong>:
    <ul>
      <li><strong>Count-based data</strong> (analyze the count matrix from RNA-seq or ATAC-seq, <strong>the rownames can be genes or peaks</strong>):
        <ul>
          <li><strong>Load data</strong>: load the sample metadata and peak/gene count matrix from the local disk and GEO database based on <a href="https://showteeth.github.io/GEfetch2R/" target="_blank">GEfetch2R</a>.</li>
          <li><strong>QC (Quality Control)</strong>: perform quality control on the sample and count matrix.</li>
          <li><strong>PCA (Principal Component Analysis)</strong>: <strong>Explore PC</strong> (find informative PCs), <strong>Loading analysis</strong> (analyze features with larger loadings), and <strong>3D Viz</strong> (3D visualization).</li>
          <li><strong>DA (Differential Analysis)</strong>: <strong>Result</strong> (perform differential analysis using <a href="https://bioconductor.org/packages/release/bioc/html/DESeq2.html" target="_blank">DESeq2</a>), <strong>Interactive Viz</strong> (interactive visualizations, including volcano plot, scatter plot, MA plot, and rank plot), and <strong>Viz</strong> (volcano plot, scatter plot, MA plot, rank plot, feature boxplot, Heatmap, pie plot for peak count matrix).</li>
          <li><strong>FEA (Functional Enrichment Analysis)</strong>: <strong>GO</strong> (perform GO enrichment), <strong>KEGG</strong> (perform KEGG enrichment), and <strong>GSEA</strong> (perform GSEA for RNA-seq data) using <a href="https://bioconductor.org/packages/release/bioc/html/clusterProfiler.html" target="_blank">clusterProfiler</a>.</li>
          <li><strong>MEA (Motif Enrichment Analysis)</strong>: <strong>Motif enrichment</strong> (perform motif enrichment analysis using <a href="http://homer.ucsd.edu/homer/ngs/peakMotifs.html" target="_blank">HOMER</a> and <a href="https://meme-suite.org/meme/doc/meme-chip.html" target="_blank">MEME (MEME-ChIP)</a>) and <strong>Motif comparison</strong> (compare two motif sets using <a href="https://meme-suite.org/meme/tools/tomtom" target="_blank">Tomtom</a>).</li>
          <li><strong>Utils</strong>: <strong>Enrichment plot</strong> (visualize the selected FEA results), <strong>ID conversion</strong> (perform gene ID conversion), <strong>Normalization</strong> (perform count normalization).</li>
        </ul>
      </li>
      <li><strong>Peak-based data</strong> (analyze peak set(s)):
        <ul>
          <li><strong>Load data</strong>: load the peak set(s) from the local disk and GEO database.</li>
          <li><strong>Consensus peak</strong>: generate consensus peaks using <a href="https://genometric.github.io/MSPC/" target="_blank">MSPC</a>.</li>
          <li><strong>Peak profile</strong>: visualize profile of peaks around transcription start sites and gene body regions (gene, transcript, exon, intron, 3' UTR, and 5' UTR) using <a href="https://bioconductor.org/packages/3.23/bioc/vignettes/ChIPseeker/inst/doc/ChIPseeker.html" target="_blank">ChIPseeker</a>.</li>
          <li><strong>Peak annotation</strong>: annotate peaks with nearest genes and different genomic regions (Promoter, 5' UTR, 3' UTR, Exon, Intron, Downstream, Distal Intergenic) where they are located using <a href="https://bioconductor.org/packages/3.23/bioc/vignettes/ChIPseeker/inst/doc/ChIPseeker.html" target="_blank">ChIPseeker</a>.</li>
          <li><strong>MEA (Motif Enrichment Analysis)</strong>: <strong>Motif enrichment</strong> (perform motif enrichment analysis using <a href="http://homer.ucsd.edu/homer/ngs/peakMotifs.html" target="_blank">HOMER</a> and <a href="https://meme-suite.org/meme/doc/meme-chip.html" target="_blank">MEME (MEME-ChIP)</a>) and <strong>Motif comparison</strong> (compare two motif sets using <a href="https://meme-suite.org/meme/tools/tomtom" target="_blank">Tomtom</a>).</li>
        </ul>
      </li>
    </ul>
  </li>
  <li><strong>Single-omics analyses for gene expression regulation</strong>:
    <ul>
      <li><strong>InferTFs (RNA-seq)</strong> (Infer TFs from RNA-seq data):
        <ul>
          <li><strong>TF enrichment</strong>: for human/mouse data, perform TF enrichment analysis using <a href="https://academic.oup.com/bioinformatics/article/34/16/2867/4956015?login=false" target="_blank">BART</a>, <a href="https://www.ncbi.nlm.nih.gov/pmc/articles/PMC6602523" target="_blank">ChEA3</a> and <a href="https://academic.oup.com/bioinformatics/article/35/24/5339/5538988" target="_blank">TFEA.ChIP</a>.</li>
          <li><strong>Motif enrichment</strong>: perform motif enrichment analysis based on the promoters of differentially expressed genes.</li>
        </ul>
      </li>
      <li><strong>InferTargets (RNA-seq)</strong> (Infer direct targets from RNA-seq data):
        <ul>
          <li><strong>Infer</strong>: leverage the TF binding motif to filter out differentially expressed genes that lack motif support in their promoter regions.</li>
          <li><strong>FEA (Functional Enrichment Analysis)</strong>: perform GO enrichment on target genes.</li>
        </ul>
      </li>
      <li><strong>InferGRN (RNA-seq)</strong> (Infer GRN from RNA-seq data):
        <ul>
          <li><strong>Preprocessing</strong>: preprocess the input raw/normalized count matrix.</li>
          <li><strong>GENIE3/ARACNeAP</strong>: <strong>Infer</strong> (infer GRN with tree-based ensemble method <a href="https://bioconductor.org/packages/release/bioc/html/GENIE3.html" target="_blank">GENIE3</a> and mutual information-based method <a href="https://github.com/califano-lab/ARACNe-AP" target="_blank">ARACNe-AP</a>/<a href="https://califano.c2b2.columbia.edu/aracne" target="_blank">ARACNe</a>) and <strong>TF-target network</strong> (visualize the TF-target network).</li>
          <li><strong>WGCNA</strong>: <strong>Infer</strong> (find clusters of highly correlated genes (modules)), <strong>Hub genes</strong> (select module hub genes), <strong>Trait-related modules</strong> (module-trait association analysis), <strong>FEA</strong> (perform functional enrichment analysis on genes in a given module), <strong>Viz network</strong> (visualize the network), and <strong>Export to Cytoscape</strong> (export the results to Cytoscape).</li>
          <li><strong>ModuleTF</strong>: infer potential TFs regulating module gene expression by integrating GENIE3/ARACNe/ARACNe-AP and WGCNA results.</li>
        </ul>
      </li>
      <li><strong>InferTFs (ATAC-seq)</strong> (Infer TFs from ATAC-seq data):
        <ul>
          <li><strong>Motif enrichment</strong>: infer TFs based on motif enrichment analysis.</li>
          <li><strong>Differential deviation</strong>: infer TFs based on differential deviation analysis using <a href="https://www.nature.com/articles/nmeth.4401" target="_blank">chromVAR</a>.</li>
          <li><strong>TF-CRE network</strong>: visualize the TF-CRE network.</li>
        </ul>
      </li>
    </ul>
  </li>
  <li><strong>Multi-omics integration for gene expression regulation</strong>:
    <ul>
      <li><strong>InferTargets</strong> (Integrate RNA-seq with peak-based data to infer direct targets):
        <ul>
          <li><strong>Infer</strong>: infer direct targets with <strong>fixed cutoff-based method</strong> and <strong>distance-weighted method (<a href="https://pmc.ncbi.nlm.nih.gov/articles/PMC4135175/" target="_blank">BETA</a>)</strong>.</li>
          <li><strong>FEA</strong>: perform GO enrichment on target genes.</li>
          <li><strong>Motif enrichment</strong>: perform motif enrichment analysis on the peaks associated with target genes.</li>
        </ul>
      </li>
      <li><strong>InferTFs</strong> (Integrate RNA-seq with peak count matrix to infer TFs):
        <ul>
          <li><strong>Infer</strong>: infer TFs based on the <strong>annotated region</strong> and <strong>distance</strong>.</li>
          <li><strong>FEA</strong>: perform GO enrichment.</li>
          <li><strong>Motif enrichment</strong>: perform motif enrichment.</li>
          <li><strong>Network</strong>: <strong>TF-CRE</strong> (visualize the TF-CRE network) and <strong>CRE-target</strong> (visualize the CRE-target network).</li>
        </ul>
      </li>
      <li><strong>InferGRN</strong> (Integrate RNA-seq with peak count matrix to infer GRN):
        <ul>
          <li><strong>Infer</strong>: infer GRN using <a href="https://www.nature.com/articles/nmeth.4401" target="_blank">chromVAR</a>.</li>
          <li><strong>Visualize</strong>: visualize normalized counts for a gene-peak pair.</li>
          <li><strong>CRE-target network</strong>: visualize the CRE-target network.</li>
        </ul>
      </li>
    </ul>
  </li>
</ul>
)")

ui<-fluidPage(
  useWaiter(),
  # waiter_show_on_load(tagList(spin_solar(),h4("Loading holoReg ...")), color = "#2D4059"),
  waiter_show_on_load(tagList(spin_solar(),tags$p(h4("Loading holoReg ..."), h5("Refresh if it takes a long time (> 3min) "))), color = "#2D4059"),

  # rintrojs::introjsUI(),
  tags$head(
    # all CSS
    tags$style(HTML('
    @import url(https://cdnjs.cloudflare.com/ajax/libs/font-awesome/7.3.0/css/all.min.css);

    /* font */
    * { font-family: Arial, "Helvetica Neue", Helvetica, sans-serif; }
    h1,h2,h3,h4,h5,h6 { font-family: Arial, "Helvetica Neue", Helvetica, sans-serif; }

    /* sidebar */
    .skin-black .sidebar-menu>li.active>a,
    .skin-black .sidebar-menu>li:hover>a { font-size: 18px; }
    .skin-black .sidebar a { font-size: 16px; }
    .sidebar-menu .treeview-menu>li>a { font-size: 15px; }
    .skin-black .treeview-menu>li.active>a,
    .skin-black .treeview-menu>li>a:hover { font-size: 16px; }
    .skin-black .main-header .navbar .nav>li>a { font-size: larger; }

    /* slider */
    .irs-grid-text { font-size: 12px; }

    /* help tooltip */
    .tooltip { font-family: Arial, "Helvetica Neue", Helvetica, sans-serif; font-size: 13px; }

    /* checkbox / radio */
    .shiny-input-checkboxgroup.shiny-input-container-inline label~.shiny-options-group,
    .shiny-input-radiogroup.shiny-input-container-inline label~.shiny-options-group { margin-top: 5px; }
    .checkbox-inline+.checkbox-inline,
    .radio-inline+.radio-inline { margin-left: 20px; }
  ')),

    # favicon
    tags$link(rel = "icon", type = "image/png", sizes = "32x32", href = "holoreg_circle_32x32.png")
  ),

  shinydashboard::dashboardPage(
    skin = "black",
    # header info
    shinydashboard::dashboardHeader(
      title = "holoReg - analyze single-omics data and perform multi-omics integration to reveal gene expression regulation",
      titleWidth = 1100,
      dropdownMenu(type = "messages", badgeStatus = "success", icon = shiny::icon("comments"), headerText="Supporting",
                   notificationItem(icon = icon("github"), status = "info",
                                    "Report bugs in GitHub", href="https://github.com/showteeth/holoReg/issues"
                   ),
                   notificationItem(icon = icon("envelope"), status = "info",
                                    "Report bugs with E-mail.", href="mailto:songyb0519@gmail.com"
                   )
      )
    ),
    ############################  Structure  ############################
    shinydashboard::dashboardSidebar(
      shinydashboard::sidebarMenu(
        id = "tabs",
        shinydashboard::menuItem("Introduction", tabName = "dashboard", icon = shiny::icon("home")),
        shiny::tags$li(class = "header", "Prepare", style = "font-size: inherit; font-weight: bold; color: white;"),
        shinydashboard::menuItem("Configuration", tabName = "prepare", icon = shiny::icon("scroll")),
        shiny::tags$li(class = "header", "Basic data analyses", style = "font-size: inherit; font-weight: bold; color: white;"),
        shinydashboard::menuItem("Count-based data", tabName = "countBased", icon = tags$i(class = "fa-brands fa-matrix"),
                                 shinydashboard::menuItem("Load data", tabName = "data", icon = shiny::icon("database")),
                                 shinydashboard::menuItem("QC", tabName = "quality_control", icon = shiny::icon("eye")),
                                 shinydashboard::menuItem("PCA", tabName = "pca", icon = shiny::icon("wpexplorer"),
                                                          shinydashboard::menuSubItem("Explore PC", tabName="pca_basic"),
                                                          shinydashboard::menuSubItem("Loading analysis", tabName="pca_loading"),
                                                          shinydashboard::menuSubItem("3D Viz", tabName="pca_3d")),
                                 shinydashboard::menuItem("DA", tabName = "dea", icon = shiny::icon("map-signs"),
                                                          shinydashboard::menuSubItem("Result", tabName="dea_results"),
                                                          shinydashboard::menuSubItem("Interactive Viz", tabName="dea_visualization_i"),
                                                          shinydashboard::menuSubItem("Viz", tabName="dea_visualization")),
                                 shinydashboard::menuItem("FEA", tabName = "fea", icon = shiny::icon("shopping-basket"),
                                                          shinydashboard::menuSubItem("GO", tabName="fea_go"),
                                                          shinydashboard::menuSubItem("KEGG", tabName="fea_kegg"),
                                                          shinydashboard::menuSubItem("GSEA", tabName="fea_gsea")),
                                 shinydashboard::menuItem("MEA", tabName = "motif_enrichment", icon = shiny::icon("braille"),
                                                          shinydashboard::menuSubItem("Motif enrichment", tabName="motif_enrichment_e"),
                                                          shinydashboard::menuSubItem("Motif comparison", tabName="motif_enrichment_c")),
                                 shinydashboard::menuItem("Utils", tabName = "utils", icon = shiny::icon("toolbox"),
                                                          shinydashboard::menuSubItem("Enrichment plot", tabName="utils_enrichplot"),
                                                          shinydashboard::menuSubItem("ID conversion", tabName="utils_convert"),
                                                          shinydashboard::menuSubItem("Normalization", tabName="utils_normalize"))
        ),
        shinydashboard::menuItem("Peak-based data", tabName = "peakBased", icon = tags$i(class = "fa-solid fa-sliders"),
                                 shinydashboard::menuItem("Load data", tabName = "peak_data", icon = shiny::icon("database")),
                                 shinydashboard::menuItem("Consensus peak", tabName = "consensus", icon = tags$i(class = "fa-solid fa-coins")),
                                 shinydashboard::menuItem("Peak profile", tabName="peak_profile", icon = tags$i(class = "fa-solid fa-magnifying-glass-chart")),
                                 shinydashboard::menuItem("Peak annotation", tabName="peak_annotation", icon = tags$i(class = "fa-solid fa-magnifying-glass-location")),
                                 shinydashboard::menuItem("MEA", tabName = "peak_me", icon = shiny::icon("braille"),
                                                          shinydashboard::menuSubItem("Motif enrichment", tabName="peak_motif_enrichment_e"),
                                                          shinydashboard::menuSubItem("Motif comparison", tabName="peak_motif_enrichment_c"))
        ),
        shiny::tags$li(class = "header", "Single-omics analyses", style = "font-size: inherit; font-weight: bold; color: white;"),
        shinydashboard::menuItem("InferTFs (RNA-seq)", tabName = "infertfs_rna", icon = tags$i(class = "fa-solid fa-terminal"),
                                 shinydashboard::menuSubItem("TF enrichment", tabName="infertfs_rna_tf", icon = tags$i(class = "fa-solid fa-cart-arrow-down")),
                                 shinydashboard::menuSubItem("Motif enrichment", tabName="infertfs_rna_motif", icon = shiny::icon("braille"))),
        shinydashboard::menuItem("InferTargets (RNA-seq)", tabName = "infertargets_rna", icon = shiny::icon("crosshairs"),
                                 shinydashboard::menuSubItem("Infer", tabName="infertargets_rna_infer", icon = tags$i(class = "fa-solid fa-brain")),
                                 shinydashboard::menuSubItem("FEA", tabName="infertargets_rna_fea", icon = shiny::icon("shopping-basket"))),
        shinydashboard::menuItem("InferGRN (RNA-seq)", tabName = "infergrn_rna", icon = tags$i(class = "fa-solid fa-network-wired"),
                                 shinydashboard::menuItem("Preprocessing", tabName = "infergrn_rna_pp", icon = shiny::icon("screwdriver-wrench")),
                                 shinydashboard::menuItem("GENIE3/ARACNeAP", tabName = "infergrn_rna_genie", icon = tags$i(class = "fa-solid fa-share-nodes"),
                                                          shinydashboard::menuSubItem("Infer", tabName="infergrn_rna_genie_infer"),
                                                          shinydashboard::menuSubItem("TF-target network", tabName="infergrn_rna_genie_viz")),
                                 shinydashboard::menuItem("WGCNA", tabName="infergrn_rna_wgcna", icon = tags$i(class = "fa-solid fa-hexagon-nodes"),
                                                          shinydashboard::menuSubItem("Infer", tabName="infergrn_rna_wgcna_infer"),
                                                          shinydashboard::menuSubItem("Hub genes", tabName="infergrn_rna_wgcna_hub"),
                                                          shinydashboard::menuSubItem("Trait-related modules", tabName="infergrn_rna_wgcna_tg"),
                                                          shinydashboard::menuSubItem("FEA", tabName="infergrn_rna_wgcna_fea"),
                                                          shinydashboard::menuSubItem("Viz network", tabName="infergrn_rna_wgcna_viz"),
                                                          shinydashboard::menuSubItem("Export to Cytoscape", tabName="infergrn_rna_wgcna_e2c")),
                                 shinydashboard::menuItem("ModuleTF", tabName = "infergrn_rna_inte", icon = tags$i(class = "fa-solid fa-down-left-and-up-right-to-center"))
        ),
        shinydashboard::menuItem("InferTFs (ATAC-seq)", tabName = "infertfs_atac", icon = tags$i(class = "fa-solid fa-terminal"),
                                 shinydashboard::menuSubItem("Motif enrichment", tabName="infertfs_atac_motif", icon = shiny::icon("braille")),
                                 shinydashboard::menuSubItem("Differential deviation", tabName="infertfs_atac_devia", icon = tags$i(class = "fa-solid fa-signs-post")),
                                 shinydashboard::menuSubItem("TF-CRE network", tabName="infertfs_atac_viz", icon = tags$i(class = "fa-brands fa-connectdevelop"))),
        shiny::tags$li(class = "header", "Multi-omics integration", style = "font-size: inherit; font-weight: bold; color: white;"),
        shinydashboard::menuItem("InferTargets", tabName = "infertargets_inte", icon = shiny::icon("crosshairs"),
                                 shinydashboard::menuSubItem("Infer", tabName="infertargets_inte_infer", icon = tags$i(class = "fa-solid fa-brain")),
                                 shinydashboard::menuSubItem("FEA", tabName="infertargets_inte_fea", icon = shiny::icon("shopping-basket")),
                                 shinydashboard::menuSubItem("Motif enrichment", tabName="infertargets_inte_me", icon = shiny::icon("braille"))
        ),
        shinydashboard::menuItem("InferTFs", tabName = "infertfs_inte", icon = tags$i(class = "fa-solid fa-terminal"),
                                 shinydashboard::menuItem("Infer", tabName="infertfs_inte_infer", icon = tags$i(class = "fa-solid fa-brain")),
                                 shinydashboard::menuItem("FEA", tabName="infertfs_inte_fea", icon = shiny::icon("shopping-basket")),
                                 shinydashboard::menuItem("Motif enrichment", tabName="infertfs_inte_me", icon = shiny::icon("braille")),
                                 shinydashboard::menuItem("Network", tabName="infertfs_inte_net", icon = tags$i(class = "fa-brands fa-connectdevelop"),
                                                          shinydashboard::menuSubItem("TF-CRE", tabName="infertfs_inte_tfcre"),
                                                          shinydashboard::menuSubItem("CRE-target", tabName="infertfs_inte_cret"))
        ),
        shinydashboard::menuItem("InferGRN", tabName = "infergrn_inte", icon = tags$i(class = "fa-solid fa-network-wired"),
                                 shinydashboard::menuSubItem("Infer", tabName="infergrn_inte_infer", icon = tags$i(class = "fa-solid fa-brain")),
                                 shinydashboard::menuSubItem("Visualize", tabName="infergrn_inte_viz", icon = tags$i(class = "fa-solid fa-chart-bar")),
                                 shinydashboard::menuSubItem("CRE-target network", tabName="infergrn_inte_net", icon = tags$i(class = "fa-brands fa-connectdevelop"))
        ))
    ),
    # content corresponding to dashboardSidebar
    shinydashboard::dashboardBody(
      shinydashboard::tabItems(
        ############################  Introduction  ############################
        shinydashboard::tabItem(
          tabName = "dashboard",
          shiny::fluidRow(
            shinydashboard::box(
              title = shiny::a("Welcome to holoReg!", href="https://github.com/showteeth/holoReg", style = "font-size:30px"),
              status = "primary", solidHeader = TRUE, width = 12,
              tags$div(
                style = "text-align: center; margin-bottom: 20px;",
                tags$img(
                  src = "holoreg_combination.png",
                  alt = "holoReg combinations",
                  style = "width: 100%; max-width: 1000px; height: auto; display: block; margin: 0 auto;"
                )
              ),
              tags$div(
                style = "font-size: 16px; line-height: 1.6;",
                overview_html
              )),
            shinydashboard::box(title = shiny::a("Status", style = "font-size:24px"), status = "primary", solidHeader = TRUE,width = 12, tags$p("Last updated: 2026/12/11.",style = "font-size:20px")),
            shinydashboard::box(title = shiny::a("Contact", style = "font-size:24px"), status = "primary", solidHeader = TRUE,width = 12, tags$p("Yabing Song:", shiny::a("songyb0519@gmail.com.", href="mailto:songyb0519@gmail.com"),style = "font-size:20px")),
            shinydashboard::box(title = shiny::a("Citation", style = "font-size:24px"), status = "primary", solidHeader = TRUE,width = 12,
                                tags$p("Empty.",style = "font-size:20px"))
          )),
        ############################  Prepare  ############################
        shinydashboard::tabItem(tabName = "prepare",
                                shinydashboard::box(
                                  title = "Options",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                  shiny::fluidRow(
                                    # orgdb
                                    shiny::column(
                                      width = 12,
                                      column(4,h5(textInput(inputId = "prepare_orgdb", label = HTML(paste0("<h5><b>OrgDb:</b>",add_help("prepare_orgdb_help"),"</h5>")), value = "org.Mm.eg.db"))),
                                      bsTooltip(id = "prepare_orgdb_help",
                                                title = "The name of genome wide annotation (e.g. org.Hs.eg.db). This and eggNOG-mapper output cannot both be empty!"
                                                ,placement = "top", trigger = "hover"),
                                      column(4,h5(fileInput(inputId = "prepare_orgdb_manual", label = HTML(paste0("<h5><b>eggNOG-mapper output (tsv):</b>",add_help("prepare_orgdb_manual_help"),"</h5>"))))),
                                      bsTooltip(id = "prepare_orgdb_manual_help",
                                                title = "Tab-separated file (.annotations) output by eggNOG-mapper, should contain columns: #query, GOs, KEGG_ko. This and OrgDb cannot both be empty!"
                                                ,placement = "top", trigger = "hover"),
                                      column(4,h5(fileInput(inputId = "prepare_orgdb_gm", label = HTML(paste0("<h5><b>Gene map (tsv, optional):</b>",add_help("prepare_orgdb_gm_help"),"</h5>"))))),
                                      bsTooltip(id = "prepare_orgdb_gm_help",
                                                title = "Tab-separated file contains gene IDs, should contain columns: ENTREZID, ENSEMBL, SYMBOL, GENENAME. The first column should match #query in eggNOG-mapper output. Used when eggNOG-mapper output is not empth."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    # txdb
                                    shiny::column(
                                      width = 12,
                                      column(6,h5(textInput(inputId = "prepare_txdb", label = HTML(paste0("<h5><b>TxDb:</b>",add_help("prepare_txdb_help"),"</h5>")), value = "TxDb.Mmusculus.UCSC.mm10.knownGene"))),
                                      bsTooltip(id = "prepare_txdb_help",
                                                title = "The name of transcript database (e.g. TxDb.Hsapiens.UCSC.hg38.knownGene). This and GTF cannot both be empty!"
                                                ,placement = "top", trigger = "hover"),
                                      column(6,h5(fileInput(inputId = "prepare_txdb_manual", label = HTML(paste0("<h5><b>GTF file (gtf):</b>",add_help("prepare_txdb_manual_help"),"</h5>"))))),
                                      bsTooltip(id = "prepare_txdb_manual_help",
                                                title = "GTF file used to create TxDb object. This and TxDb cannot both be empty!"
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    # options
                                    shiny::column(
                                      width = 12,
                                      column(6,h5(textInput(inputId = "prepare_genome", label = HTML(paste0("<h5><b>BSgenome:</b>",add_help("prepare_genome_help"),"</h5>")), value = "BSgenome.Mmusculus.UCSC.mm10"))),
                                      bsTooltip(id = "prepare_genome_help",
                                                title = "The name of genome sequences (e.g. BSgenome.Hsapiens.UCSC.hg38). This and FASTA cannot both be empty!"
                                                ,placement = "top", trigger = "hover"),
                                      column(6,h5(fileInput(inputId = "prepare_genome_manual", label = HTML(paste0("<h5><b>Genome file (fasta):</b>",add_help("prepare_genome_manual_help"),"</h5>"))))),
                                      bsTooltip(id = "prepare_genome_manual_help",
                                                title = "FASTA file contains genome sequences. This and BSgenome cannot both be empty!"
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(6,h5(textInput(inputId = "prepare_organism", label = HTML(paste0("<h5><b>Organism code:</b>",add_help("prepare_organism_help"),"</h5>")), value = "mmu"))),
                                      bsTooltip(id = "prepare_organism_help",
                                                title = "Organism code used for KEGG. Use ko when eggNOG-mapper output is not empty."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(12,actionButton("prepare", tags$b("Run",id = "prepare_button"), icon = shiny::icon("paper-plane")))
                                    ))
                                ),
                                shinydashboard::box(
                                  title = "Options (advanced)",status = "success",solidHeader = TRUE,collapsible = TRUE,width = NULL,collapsed = TRUE,
                                  shiny::fluidRow(
                                    # options
                                    shiny::column(
                                      width = 12,
                                      column(6,h5(textInput(inputId = "prepare_orgdb_tax", label = HTML(paste0("<h5><b>Taxonomy ID:</b>",add_help("prepare_orgdb_tax_help"),"</h5>")), placeholder = "9606"))),
                                      bsTooltip(id = "prepare_orgdb_tax_help",
                                                title = "The taxonomy ID used to generate OrgDb using eggNOG-mapper (e.g. 9606)."
                                                ,placement = "top", trigger = "hover"),
                                      column(6,h5(textInput(inputId = "prepare_orgdb_species", label = HTML(paste0("<h5><b>Scientific name:</b>",add_help("prepare_orgdb_species_help"),"</h5>")), placeholder = "Homo sapiens"))),
                                      bsTooltip(id = "prepare_orgdb_species_help",
                                                title = "The scientific name used to generate OrgDb using eggNOG-mapper (e.g. Homo sapiens)."
                                                ,placement = "top", trigger = "hover")
                                    ))
                                ),
                                shiny::fluidRow(
                                  # OrgDb
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = "OrgDB",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(verbatimTextOutput("orgdb_out")), style = 'display:block;width:100%;overflow-y: scroll;'
                                    )
                                  ),
                                  # TxDb
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = "TxDb",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(verbatimTextOutput("txdb_out")), style = 'display:block;width:100%;overflow-y: scroll;'
                                    )
                                  )),
                                shiny::fluidRow(
                                  # BSgenome
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = "BSgenome",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(verbatimTextOutput("genome_out")), style = 'display:block;width:100%;overflow-y: scroll;')
                                  ),
                                  # Organism
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = "Organism code",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(verbatimTextOutput("oc_out")), style = 'display:block;width:100%;overflow-y: scroll;')
                                  )
                                )),
        ############################  Data  ############################
        shinydashboard::tabItem(tabName = "data",
                                shinydashboard::box(
                                  title = "Data information",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                  shiny::fluidRow(
                                    # chosen data source
                                    shiny::column(
                                      width = 12,
                                      # column(6,h5(radioButtons(inputId = "data_source", label = HTML(paste0("<b>Data source:</b>",add_help("data_source_help"))), inline = TRUE,
                                      #                           choices = c("Upload", "GEO"), selected = "Upload"))),
                                      column(6,h5(selectInput(inputId = "data_source", label=HTML(paste0("<h5><b>Data source:</b>",add_help("data_source_help"),"</h5>")), choices = c("Upload", "GEO"), selected = "Upload"))),
                                      bsTooltip(id = "data_source_help",
                                                title = "The source of data, chosen from GEO (Extract raw count matrix and metadata with GEO accession) and Upload (Upload your own count matrix)."
                                                ,placement = "top", trigger = "hover"),
                                      column(6,h5(selectInput(inputId = "data_type", label=HTML(paste0("<h5><b>Data type:</b>",add_help("data_type_help"),"</h5>")), choices=c("RNA", "Peak"), selected = "RNA"))),
                                      bsTooltip(id = "data_type_help",
                                                title = "The data type, chosen from RNA (row names are genes), Peak (row names are peaks, require peak annotation)."
                                                ,placement = "top", trigger = "hover")
                                    ))
                                ),
                                conditionalPanel(condition = "input.data_source == 'Upload'",
                                                 shiny::fluidRow(
                                                   shiny::column(
                                                     width = 6,
                                                     shinydashboard::box(
                                                       title = "Prepare count matrix",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                                       shiny::fluidRow(
                                                         shiny::column(
                                                           width = 12,
                                                           column(12,h5(fileInput("count_matrix_input", HTML(paste0("<h5><b>Count matrix file (tsv):</b>",add_help("count_matrix_help"),"</h5>"))),id = "count_matrix_button")),
                                                           bsTooltip(id = "count_matrix_help",
                                                                     title = "Tab-separated count matrix file, row names are features, column names are samples. Should smaller than 100GB."
                                                                     ,placement = "top", trigger = "hover")
                                                         )),
                                                       conditionalPanel(condition = "input.data_type == 'Peak'",
                                                                        shiny::fluidRow(
                                                                          shiny::column(
                                                                            width = 12,
                                                                            column(6,h5(numericInput(inputId = "cnt_up_dist", label=HTML(paste0("<h5><b style='color:red;'>Up dist:</b>",add_help("cnt_up_dist_help"),"</h5>")),min = 0, value = 3000, step = 1))),
                                                                            bsTooltip(id = "cnt_up_dist_help",
                                                                                      title = "The upstream distance from the TSS for peak annotation."
                                                                                      ,placement = "top", trigger = "hover"),
                                                                            column(6,h5(numericInput(inputId = "cnt_down_dist", label=HTML(paste0("<h5 style='color:red;'><b>Down dist:</b>",add_help("cnt_down_dist_help"),"</h5>")),min = 0, value = 3000, step = 1))),
                                                                            bsTooltip(id = "cnt_down_dist_help",
                                                                                      title = "The downstream distance from the TSS for peak annotation."
                                                                                      ,placement = "top", trigger = "hover")
                                                                          )),
                                                                        shiny::fluidRow(
                                                                          shiny::column(
                                                                            width = 12,
                                                                            column(6,h5(selectInput(inputId = "cnt_seq_type", label=HTML(paste0("<h5><b>Peak seq style:</b>",add_help("cnt_seq_type_help"),"</h5>")), choices=c("UCSC", "NCBI", "Ensembl", "none"), selected = "none"))),
                                                                            bsTooltip(id = "cnt_seq_type_help",
                                                                                      title = "The style of peak's chr, chosen from UCSC, NCBI, Ensembl, none (automatic identification). The genome used to generate the peak files should be compatible with TxDb."
                                                                                      ,placement = "top", trigger = "hover"),
                                                                            column(6,h5(selectInput(inputId = "cnt_txdb_seqtype", label=HTML(paste0("<h5><b>TxDb seq style:</b>",add_help("cnt_txdb_seqtype_help"),"</h5>")), choices=c("UCSC", "NCBI", "Ensembl", "none"), selected = "none"))),
                                                                            bsTooltip(id = "cnt_txdb_seqtype_help",
                                                                                      title = "The style of TxDb's chr, chosen from UCSC, NCBI, Ensembl, none (automatic identification). The genome used to generate the peak files should be compatible with TxDb."
                                                                                      ,placement = "top", trigger = "hover")
                                                                          )),
                                                                        shiny::fluidRow(
                                                                          shiny::column(
                                                                            width = 12,
                                                                            column(4,h5(checkboxInput("peak_load_data", tags$b("Load Example Data"), TRUE), id = "example_peak_load_button")),
                                                                            column(4,h5(downloadButton('peak_down_data', tags$b('Download Example Data'), href = "https://showteeth.tech/data/holoReg_example.zip"),id = "example_peak_down_button"))
                                                                          ))
                                                       ),
                                                       conditionalPanel(condition = "input.data_type == 'RNA'",
                                                                        shiny::fluidRow(
                                                                          shiny::column(
                                                                            width = 12,
                                                                            column(4,h5(checkboxInput("load_data", tags$b("Load Example Data"), TRUE), id = "example_load_button")),
                                                                            column(4,h5(downloadButton('down_data', tags$b('Download Example Data'), href = "https://showteeth.tech/data/holoReg_example.zip"),id = "example_down_button"))
                                                                          ))
                                                       ),
                                                       shiny::fluidRow(
                                                         shiny::column(
                                                           width = 12,
                                                           column(12,h5(actionButton("upload_data", tags$b("Upload"), icon = shiny::icon("paper-plane")),id = "upload_button"))
                                                         ))
                                                     )),
                                                   shiny::column(
                                                     width = 6,
                                                     shinydashboard::box(
                                                       title = "Count matrix", status = "primary", solidHeader = TRUE, collapsible = TRUE, width = NULL,
                                                       div(style="overflow-x:auto",DT::dataTableOutput('data_count_matrix')))
                                                   )
                                                 )
                                ),
                                conditionalPanel(condition = "input.data_source == 'GEO'",
                                                 shiny::fluidRow(
                                                   shiny::column(
                                                     width = 12,
                                                     shinydashboard::box(
                                                       title = "Prepare count matrix",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                                       shiny::fluidRow(
                                                         # Search GEO data
                                                         shiny::column(
                                                           width = 12,
                                                           column(3,h5(textInput(inputId = "data_geo_acce", label = HTML(paste0("<h5><b>GEO accession:</b>",add_help("data_geo_acce_help"),"</h5>")), placeholder = "GSE122774"))),
                                                           bsTooltip(id = "data_geo_acce_help",
                                                                     title = "GEO accession number."
                                                                     ,placement = "top", trigger = "hover"),
                                                           column(3,h5(textInput(inputId = "data_geo_platform", label=HTML(paste0("<h5><b>Platform:</b>",add_help("data_geo_platform_help"),"</h5>")), placeholder = "GPL17021"))),
                                                           bsTooltip(id = "data_geo_platform_help",
                                                                     title = "Platform information. Empty means all platforms."
                                                                     ,placement = "top", trigger = "hover"),
                                                           conditionalPanel(condition = "input.data_type == 'RNA'",
                                                                            column(3, h5(selectInput(inputId = "data_geo_down_supp", label = HTML(paste0("<h5><b>Download Supp.:</b>",add_help("data_geo_down_supp_help"),"</h5>")), choices = c("true", "false"), selected = "true"))),
                                                                            bsTooltip(id = "data_geo_down_supp_help",
                                                                                      title = "Logical value, whether to download supplementary files to create count matrix. If true, always download supplementary files. If false, use ExpressionSet (If contains non-integer or emoty, download supplementary files automatically)."
                                                                                      ,placement = "top", trigger = "hover")
                                                           ),
                                                           column(3,h5(numericInput(inputId = "data_geo_supp_index", label=HTML(paste0("<h5><b style='color:red;'>Supp. index:</b>",add_help("data_geo_supp_index_help"),"</h5>")),min = 0, value = 1, step = 1))),
                                                           bsTooltip(id = "data_geo_supp_index_help",
                                                                     title = "The index of supplementary files to download. This should be consistent with platform. Used when ExpressionSet of GEO object contains non-integer or emoty or Download Supp. is true."
                                                                     ,placement = "top", trigger = "hover"),
                                                           column(3,h5(textInput(inputId = "data_geo_supp_fr", label=HTML(paste0("<h5><b>File regex:</b>",add_help("data_geo_supp_fr_help"),"</h5>")), placeholder = "ReadsPerGene.out.tab"))),
                                                           bsTooltip(id = "data_geo_supp_fr_help",
                                                                     title = "The regex to extract correct count matrix files (e.g. ReadsPerGene.out.tab). If not provided, when multiple file extensions are available in the downloaded tar file, use the first file extension."
                                                                     ,placement = "top", trigger = "hover"),
                                                           column(3,h5(numericInput(inputId = "data_geo_supp_cc", label=HTML(paste0("<h5><b>Count column:</b>",add_help("data_geo_supp_cc_help"),"</h5>")),min = 2, max = 4, value = 2, step = 1))),
                                                           bsTooltip(id = "data_geo_supp_cc_help",
                                                                     title = "The column index used when the count matrix is from STAR. 2: counts for unstranded RNA-seq; 3: counts for the 1st read strand aligned with RNA (htseq-count option -s yes); 4: counts for the 2nd read strand aligned with RNA (htseq-count option -s reverse)."
                                                                     ,placement = "top", trigger = "hover"),
                                                           column(3,h5(textInput(inputId = "data_geo_supp_ec", label=HTML(paste0("<h5><b>Useless column(s):</b>",add_help("data_geo_supp_ec_help"),"</h5>")), value = "chr,start,end,strand,length,width,chromosome,seqnames,seqname,chrom,chromosome_name,seqid,stop"))),
                                                           bsTooltip(id = "data_geo_supp_ec_help",
                                                                     title = "The useless columns to remove (case-insensitive, comma-separated), e.g., Chr,Start,End,Strand,Length (featureCounts)."
                                                                     ,placement = "top", trigger = "hover"),
                                                           conditionalPanel(condition = "input.data_type == 'Peak'",
                                                                            column(3,h5(numericInput(inputId = "data_geo_up_dist", label=HTML(paste0("<h5><b style='color:red;'>Up dist:</b>",add_help("data_geo_up_dist_help"),"</h5>")),min = 0, value = 3000, step = 1))),
                                                                            bsTooltip(id = "data_geo_up_dist_help",
                                                                                      title = "The upstream distance from the TSS for peak annotation."
                                                                                      ,placement = "top", trigger = "hover"),
                                                                            column(3,h5(numericInput(inputId = "data_geo_down_dist", label=HTML(paste0("<h5 style='color:red;'><b>Down dist:</b>",add_help("data_geo_down_dist_help"),"</h5>")),min = 0, value = 3000, step = 1))),
                                                                            bsTooltip(id = "data_geo_down_dist_help",
                                                                                      title = "The downstream distance from the TSS for peak annotation."
                                                                                      ,placement = "top", trigger = "hover"),
                                                                            column(3,h5(selectInput(inputId = "data_geo_seq_type", label=HTML(paste0("<h5><b>Peak seq style:</b>",add_help("data_geo_seq_type_help"),"</h5>")), choices=c("UCSC", "NCBI", "Ensembl", "none"), selected = "none"))),
                                                                            bsTooltip(id = "data_geo_seq_type_help",
                                                                                      title = "The style of peak's chr, chosen from UCSC, NCBI, Ensembl, none (automatic identification). The genome used to generate the peak files should be compatible with TxDb."
                                                                                      ,placement = "top", trigger = "hover"),
                                                                            column(3,h5(selectInput(inputId = "data_geo_txdb_seqtype", label=HTML(paste0("<h5><b>TxDb seq style:</b>",add_help("data_geo_txdb_seqtype_help"),"</h5>")), choices=c("UCSC", "NCBI", "Ensembl", "none"), selected = "none"))),
                                                                            bsTooltip(id = "data_geo_txdb_seqtype_help",
                                                                                      title = "The style of TxDb's chr, chosen from UCSC, NCBI, Ensembl, none (automatic identification). The genome used to generate the peak files should be compatible with TxDb."
                                                                                      ,placement = "top", trigger = "hover")
                                                           )
                                                         )),
                                                       shiny::fluidRow(
                                                         shiny::column(
                                                           width = 12,
                                                           column(12,h5(actionButton("data_geo_run", tags$b("Search",id = "data_geo_run_button"), icon = shiny::icon("paper-plane"))))
                                                         ))
                                                     ))),
                                                 shiny::fluidRow(
                                                   # count matrix overview
                                                   shiny::column(
                                                     width = 6,
                                                     shinydashboard::box(
                                                       title = p("Count matrix",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='data_geo_matrix_down',label = "Download table",style="padding: 1px 1px 1px 1px;font-size: 60%; ")), status = "primary", solidHeader = TRUE, collapsible = TRUE, width = NULL,
                                                       div(style="overflow-x:auto",DT::dataTableOutput('data_geo_matrix')))
                                                   ),
                                                   # raw sample metadata overview
                                                   shiny::column(
                                                     width = 6,
                                                     shinydashboard::box(
                                                       title = p("Sample metadata (GEO)",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='data_geo_sample_meta_raw_down',label = "Download table",style="padding: 1px 1px 1px 1px;font-size: 60%; ")), status = "primary", solidHeader = TRUE, collapsible = TRUE, width = NULL,
                                                       div(style="overflow-x:auto",DT::dataTableOutput('data_geo_sample_meta_raw')))
                                                   ))
                                ),
                                shiny::fluidRow(
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = "Prepare sample metadata",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      shiny::fluidRow(
                                        shiny::column(
                                          width = 12,
                                          column(12,h5(fileInput("sample_meta_input", HTML(paste0("<h5><b>Sample metadata file (tsv):</b>",add_help("sample_metadata_help"),"</h5>"))),id = "sample_meta_button")),
                                          bsTooltip(id = "sample_metadata_help",
                                                    title = "Tab-separated sample metadata file, row names are samples, column name is sample condition. Should smaller than 100GB."
                                                    ,placement = "top", trigger = "hover"),
                                          column(12,h5(selectInput(inputId = "sample_group_key", label = HTML(paste0("<h5><b style='color:red;'>Column in metadata indicates condition:</b>",add_help("sample_condition_help"),"</h5>")), choices= NULL), id = "sample_condition_button")),
                                          bsTooltip(id = "sample_condition_help",
                                                    title = "Column in input sample metadata file indicates sample condition."
                                                    ,placement = "top", trigger = "hover")
                                        )),
                                      shiny::fluidRow(
                                        shiny::column(
                                          width = 12,
                                          column(6,h5(checkboxInput("load_meta", tags$b("Load Example Data"), TRUE), id = "load_meta_button")),
                                          column(6,h5(downloadButton('down_meta', tags$b('Download Example Data'), href = "https://showteeth.tech/data/holoReg_example.zip"),id = "down_meta_button"))
                                        )),
                                      shiny::fluidRow(
                                        shiny::column(
                                          width = 12,
                                          column(6,h5(actionButton("data_upload_meta", tags$b("Upload",id = "data_upload_meta_button"), icon = shiny::icon("paper-plane"))))
                                        ))
                                    )),
                                  # processed sample metadata overview
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = "Sample metadata", status = "primary", solidHeader = TRUE, collapsible = TRUE, width = NULL,
                                      div(style="overflow-x:auto",DT::dataTableOutput('data_sample_meta')))
                                  ))),

        ############################  Quality Control  ############################
        shinydashboard::tabItem(tabName = "quality_control",
                                shinydashboard::box(
                                  title = "Options",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                  shiny::fluidRow(
                                    # options
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(selectInput(inputId = "qc_group_by", label = HTML(paste0("<h5><b style='color:red;'>Group key:</b>",add_help("qc_group_by_help"),"</h5>")), choices= NULL))),
                                      bsTooltip(id = "qc_group_by_help",
                                                title = "Group information to color samples."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "qc_batch", label = HTML(paste0("<h5><b>Batch key:</b>",add_help("qc_batch_help"),"</h5>")), choices= NULL))),
                                      bsTooltip(id = "qc_batch_help",
                                                title = "Column name to conduct batch correction. If this value is same as Group key, does not perform batch correction."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "qc_min_counts", label=HTML(paste0("<h5><b>Min counts:</b>",add_help("qc_min_counts_help"),"</h5>")),min = 0, value = 10, step = 1))),
                                      bsTooltip(id = "qc_min_counts_help",
                                                title = "A feature is considered to be detected if the corresponding number of read is bigger than this value."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(12,actionButton("qc_plot", tags$b("Run",id = "qc_plot_button"), icon = shiny::icon("paper-plane")))
                                    ))
                                ),
                                shinydashboard::box(
                                  title = "Options (advanced)",status = "success",solidHeader = TRUE,collapsible = TRUE,width = NULL,collapsed = TRUE,
                                  shiny::fluidRow(
                                    # options
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(selectInput(inputId = "qc_transform_method", label=HTML(paste0("<h5><b style='color:red;'>Transformation method:</b>",add_help("qc_transform_method_help"),"</h5>")), choices=c("rlog", "vst", "ntd"), selected = "rlog"))),
                                      bsTooltip(id = "qc_transform_method_help",
                                                title = "Data transformation methods, chosen from rlog, vst and ntd (for PCA and sample clustering)."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "qc_var_genes", label=HTML(paste0("<h5><b style='color:red;'>Top variance features:</b>",add_help("qc_var_genes_help"),"</h5>")),min=0, value = 500, step = 1))),
                                      bsTooltip(id = "qc_var_genes_help",
                                                title = "Select top n features with larger variance for PCA analysis."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "qc_ndepth", label=HTML(paste0("<h5><b>Simulated number (Saturation):</b>",add_help("qc_ndepth_help"),"</h5>")),min = 0, value = 10, step = 1))),
                                      bsTooltip(id = "qc_ndepth_help",
                                                title = "Number of different sequencing depths to be simulated and plotted apart from the real depth (used in Count QC-Saturation)."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "qc_first_pc", label=HTML(paste0("<h5><b>X axis PC (PCA):</b>",add_help("qc_first_pc_help"),"</h5>")),min = 0, value = 1, step = 1))),
                                      bsTooltip(id = "qc_first_pc_help",
                                                title = "The principal component to display on the x axis (used in Sample PCA)."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(numericInput(inputId = "qc_second_pc", label=HTML(paste0("<h5><b>Y axis PC (PCA):</b>",add_help("qc_second_pc_help"),"</h5>")),min = 0, value = 2, step = 1))),
                                      bsTooltip(id = "qc_second_pc_help",
                                                title = "The principal component to display on the y axis (used in Sample PCA)."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "qc_rpca_method", label=HTML(paste0("<h5><b>rPCA method (Outlier):</b>",add_help("qc_rpca_method_help"),"</h5>")), choices=c('PcaGrid', 'PcaHubert'), selected = "PcaGrid"))),
                                      bsTooltip(id = "qc_rpca_method_help",
                                                title = "Robust PCA method, chosen from PcaGrid, PcaHubert."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "qc_compute_pc", label=HTML(paste0("<h5><b>PC number (Outlier):</b>",add_help("qc_compute_pc_help"),"</h5>")),min = 0, value = 2, step = 1))),
                                      bsTooltip(id = "qc_compute_pc_help",
                                                title = "Number of principal components to compute when detect outliers (used in Outlier detection)."
                                                ,placement = "top", trigger = "hover")
                                    ))
                                ),
                                shinydashboard::box(
                                  title = "Options (adjust plot)",status = "warning",solidHeader = TRUE,collapsible = TRUE,width = NULL,collapsed = TRUE,
                                  shiny::fluidRow(
                                    # Options
                                    shiny::column(
                                      width = 12,

                                      column(6,h5(sliderInput(inputId="sample_plot_height",label="Plot height (SampleQC):", min = 100, max = 1000, value = 500,step=50))),
                                      column(6,h5(sliderInput(inputId="sample_plot_width",label="Plot width (SampleQC):", min = 500, max = 2000, value = 1100,step=50))),
                                      column(6,h5(sliderInput(inputId="pca_plot_height",label="Plot height (PCA):", min = 100, max = 1000, value = 450,step=50))),
                                      column(6,h5(sliderInput(inputId="pca_plot_width",label="Plot width (PCA):", min = 100, max = 1000, value = 500,step=50))),
                                      column(6,h5(sliderInput(inputId="outlier_plot_height",label="Plot height (Outlier):", min = 100, max = 1000, value = 450,step=50))),
                                      column(6,h5(sliderInput(inputId="outlier_plot_width",label="Plot width (Outlier):", min = 100, max = 1000, value = 500,step=50)))
                                    )
                                  )),
                                shiny::fluidRow(
                                  # count QC plot
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = "Count QC-CPM",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(plotly::plotlyOutput("qc_count_cpm_plot", height=500), align = "center"), style = 'display:block;width:100%;overflow-y: scroll;'
                                    )
                                  ),
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = "Count QC-Saturation",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(plotly::plotlyOutput("qc_count_saturation_plot", height=500), align = "center"), style = 'display:block;width:100%;overflow-y: scroll;'
                                    )
                                  ),
                                  # sample relationship plot
                                  shiny::column(
                                    width = 12,
                                    shinydashboard::box(
                                      title = p("Sample relationship",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='qc_sample_plot_down',label = "Download PDF",style="padding: 1px 1px 1px 1px;font-size: 60%; ")),status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(shiny::plotOutput("qc_sample_plot", height=500), align = "center"), style = 'display:block;width:100%;overflow-y: scroll;'
                                    )
                                  ),
                                  # sample PCA plot
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = p("Sample PCA",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='qc_pca_plot_down',label = "Download PDF",style="padding: 1px 1px 1px 1px;font-size: 60%; ")), status = "primary", solidHeader = TRUE, collapsible = TRUE, width = NULL,
                                      div(shiny::plotOutput("qc_pca_plot", height=500), align = "center"), style = 'display:block;width:100%;overflow-y: scroll;'
                                    )
                                  ),
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = p("Outlier detection",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='qc_outlier_plot_down',label = "Download PDF",style="padding: 1px 1px 1px 1px;font-size: 60%; ")), status = "primary", solidHeader = TRUE, collapsible = TRUE, width = NULL,
                                      div(shiny::plotOutput("qc_outlier_plot", height=500), align = "center"), style = 'display:block;width:100%;overflow-y: scroll;'
                                    )
                                  )
                                )),
        ############################  PCA  ############################
        ############################  * PCA basic  ############################
        # basic PCA: screen plot, biplot, pairs plot
        shinydashboard::tabItem(tabName = "pca_basic",
                                shinydashboard::box(
                                  title = "Options",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                  shiny::fluidRow(
                                    # options
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(selectInput(inputId = "pca_group_by", label = HTML(paste0("<h5><b style='color:red;'>Group key:</b>",add_help("pca_group_by_help"),"</h5>")), choices= NULL))),
                                      bsTooltip(id = "pca_group_by_help",
                                                title = "Group information to color samples."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "pca_remove_sample", label = HTML(paste0("<h5><b>Sample(s) to remove:</b>",add_help("pca_remove_sample_help"),"</h5>")), choices= NULL,multiple=TRUE))),
                                      bsTooltip(id = "pca_remove_sample_help",
                                                title = "Sample(s) to remove. If NULL, do not remove. Multiple selections allowed!"
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "pca_min_counts", label=HTML(paste0("<h5><b>Min counts:</b>",add_help("pca_min_counts_help"),"</h5>")),min = 0, value = 10, step = 1))),
                                      bsTooltip(id = "pca_min_counts_help",
                                                title = "A feature is considered to be detected if the corresponding number of read is bigger than this value."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(12,h5(actionButton("pca_basic_plot", tags$b("Run",id = "pca_basic_plot_button"), icon = shiny::icon("paper-plane"))))
                                    ))
                                ),
                                shinydashboard::box(
                                  title = "Options (advanced)",status = "success",solidHeader = TRUE,collapsible = TRUE,width = NULL, collapsed = TRUE,
                                  shiny::fluidRow(
                                    # options
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(numericInput(inputId = "pca_var_genes", label=HTML(paste0("<h5><b style='color:red;'>Top variance features:</b>",add_help("pca_var_genes_help"),"</h5>")),min=0, value = 500, step = 1))),
                                      bsTooltip(id = "pca_var_genes_help",
                                                title = "Select top n features with larger variance for PCA analysis."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "pca_transform_method", label=HTML(paste0("<h5><b style='color:red;'>Transformation method:</b>",add_help("pca_transform_method_help"),"</h5>")), choices=c("rlog", "vst", "ntd"), selected = "rlog"))),
                                      bsTooltip(id = "pca_transform_method_help",
                                                title = "Data transformation methods, chosen from rlog, vst and ntd."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "pca_screen_threshold", label=HTML(paste0("<h5><b>Variance threshold (scree):</b>",add_help("pca_screen_threshold_help"),"</h5>")),min = 0, max = 100, value = 80, step = 5))),
                                      bsTooltip(id = "pca_screen_threshold_help",
                                                title = "Cumulative explained variance threshold (used in Scree plot)."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "pca_first_pc", label=HTML(paste0("<h5><b>X axis PC (biplot):</b>",add_help("pca_first_pc_help"),"</h5>")),min = 0, value = 1, step = 1))),
                                      bsTooltip(id = "pca_first_pc_help",
                                                title = "The principal component to display on the x axis (used in Biplot)."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(numericInput(inputId = "pca_second_pc", label=HTML(paste0("<h5><b>Y axis PC (biplot):</b>",add_help("pca_second_pc_help"),"</h5>")),min = 0, value = 2, step = 1))),
                                      bsTooltip(id = "pca_second_pc_help",
                                                title = "The principal component to display on the y axis (used in Biplot)."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "pca_loading_num", label=HTML(paste0("<h5><b>Top loadings (biplot):</b>",add_help("pca_loading_num_help"),"</h5>")),min = 0, value = 5, step = 1))),
                                      bsTooltip(id = "pca_loading_num_help",
                                                title = "Features with top n loaddings (used in Biplot)."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "pca_loading_size", label=HTML(paste0("<h5><b>Label size (biplot):</b>",add_help("pca_loading_size_help"),"</h5>")),min = 0, value = 3, step = 1))),
                                      bsTooltip(id = "pca_loading_size_help",
                                                title = "The label size of features with top n loaddings (used in Biplot)."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "pca_pc_num", label=HTML(paste0("<h5><b>Pair PCs (pairs):</b>",add_help("pca_pc_num_help"),"</h5>")),min = 2, value = 5, step = 1))),
                                      bsTooltip(id = "pca_pc_num_help",
                                                title = "PC number to create pair PC plot (used in PC pairs plot)."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(numericInput(inputId = "pca_triangle_size", label=HTML(paste0("<h5><b>PC label size (pairs):</b>",add_help("pca_triangle_size_help"),"</h5>")),min = 0, value = 14, step = 1))),
                                      bsTooltip(id = "pca_triangle_size_help",
                                                title = "The triangle PC label size (used in PC pairs plot)."
                                                ,placement = "top", trigger = "hover")
                                    ))
                                ),
                                shinydashboard::box(
                                  title = "Options (adjust plot)",status = "warning",solidHeader = TRUE,collapsible = TRUE,width = NULL,collapsed = TRUE,
                                  shiny::fluidRow(
                                    # Options
                                    shiny::column(
                                      width = 12,
                                      column(6,h5(sliderInput(inputId="pca_biplot_height",label="Plot height (Biplot):", min = 100, max = 1000, value = 500,step=50))),
                                      column(6,h5(sliderInput(inputId="pca_biplot_width",label="Plot width (Biplot):", min = 100, max = 1000, value = 500,step=50))),
                                      column(6,h5(sliderInput(inputId="pca_pairs_plot_height",label="Plot height (PairsPlot):", min = 100, max = 2000, value = 1000,step=50))),
                                      column(6,h5(sliderInput(inputId="pca_pairs_plot_width",label="Plot width (PairsPlot):", min = 100, max = 2000, value = 1000,step=50)))
                                    )
                                  )),
                                shiny::fluidRow(
                                  # pca screen plot
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = "Scree plot",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(plotly::plotlyOutput("pca_screen_plot", height=500), align = "center"), style = 'display:block;width:100%;overflow-y: scroll;'
                                    )
                                  ),
                                  # pca biplot
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = p("Biplot",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='pca_biplot_down',label = "Download PDF",style="padding: 1px 1px 1px 1px;font-size: 60%; ")),status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(shiny::plotOutput("pca_biplot", height=500), align = "center"), style = 'display:block;width:100%;overflow-y: scroll;'
                                    )
                                  ),
                                  # pca pairs plot
                                  shiny::column(
                                    width = 12,
                                    shinydashboard::box(
                                      title = p("PC pairs plot",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='pca_pairs_plot_down',label = "Download PDF",style="padding: 1px 1px 1px 1px;font-size: 60%; ")),status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(shiny::plotOutput("pca_pairs_plot", height=1000), align = "center"), style = 'display:block;width:100%;overflow-y: scroll;'
                                    )
                                  )
                                )),
        ############################  * PCA loading  ############################
        # PCA loading: loading bar plot, loading heatmap, loading functional enrichment.
        shinydashboard::tabItem(tabName = "pca_loading",
                                shinydashboard::box(
                                  title = "Options",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(4,h5(selectInput(inputId = "pca_loading_data_type", label=HTML(paste0("<h5><b style='color:red;'>Data type:</b>",add_help("pca_loading_data_type_help"),"</h5>")), choices=c("RNA", "ChIP", "ATAC"), selected = "RNA"))),
                                      bsTooltip(id = "pca_loading_data_type_help",
                                                title = "The data type of input count matrix, chosen from RNA, ChIP, ATAC."
                                                ,placement = "top", trigger = "hover"),
                                      column(4,h5(selectInput(inputId = "pca_loading_peak_anno_key", label=HTML(paste0("<h5><b style='color:red;'>Peak anno region:</b>",add_help("pca_loading_peak_anno_key_help"),"</h5>")), choices=c("Promoter", "5' UTR", "3' UTR", "Exon", "Intron", "Downstream", "Distal Intergenic", "All"), selected = "All"))),
                                      bsTooltip(id = "pca_loading_peak_anno_key_help",
                                                title = "Peak location (used only when Data type is not RNA), chosen from Promoter, 5 UTR, 3 UTR, Exon, Intron, Downstream, Distal Intergenic, All."
                                                ,placement = "top", trigger = "hover"),
                                      column(4,h5(numericInput(inputId = "pca_loading_go_pc", label=HTML(paste0("<h5><b>PC for GO:</b>",add_help("pca_loading_go_pc_help"),"</h5>")),min = 0, value = 1, step = 1))),
                                      bsTooltip(id = "pca_loading_go_pc_help",
                                                title = "The features with top loaddings of which PC to perform GO analysis."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(4,h5(selectInput(inputId = "pca_loading_gene_type", label=HTML(paste0("<h5><b style='color:red;'>Gene type:</b>",add_help("pca_loading_gene_type_help"),"</h5>")), choices=NULL))),
                                      bsTooltip(id = "pca_loading_gene_type_help",
                                                title = "Gene name type. For peak-related data, corresponding to the gene name type of second field (peak|(gene)|annoType)."
                                                ,placement = "top", trigger = "hover"),
                                      column(4,h5(selectInput(inputId = "pca_loading_go_type", label=HTML(paste0("<h5><b>GO type:</b>",add_help("pca_loading_go_type_help"),"</h5>")), choices=c("BP","MF","CC","ALL"), selected = "BP"))),
                                      bsTooltip(id = "pca_loading_go_type_help",
                                                title = "The GO type to perform, chosen from BP (Biological Processes), MF (Molecular Functions), CC (Cellular Components), ALL (all above types)."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(12,h5(actionButton("pca_loading_plot", tags$b("Run",id = "pca_loading_plot_button"), icon = shiny::icon("paper-plane"))))
                                    ))
                                ),
                                shinydashboard::box(
                                  title = "Options (advanced)",status = "success",solidHeader = TRUE,collapsible = TRUE,width = NULL,collapsed = TRUE,
                                  shiny::fluidRow(
                                    # options
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(numericInput(inputId = "pca_loading_pc_num", label=HTML(paste0("<h5><b>PC number (plot):</b>",add_help("pca_loading_pc_num_help"),"</h5>")),min = 0, value = 5, step = 1))),
                                      bsTooltip(id = "pca_loading_pc_num_help",
                                                title = "The number of PCs to visualize features with top loaddings (for bar plot or heatmap)."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "pca_loading_gene_num", label=HTML(paste0("<h5><b>Feature number (plot):</b>",add_help("pca_loading_gene_num_help"),"</h5>")),min = 0, value = 15, step = 1))),
                                      bsTooltip(id = "pca_loading_gene_num_help",
                                                title = "Visualize this number of features with top loaddings (for bar plot or heatmap)."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "pca_loading_pc_ncol", label=HTML(paste0("<h5><b>Plot column:</b>",add_help("pca_loading_pc_ncol_help"),"</h5>")),min = 0, value = 2, step = 1))),
                                      bsTooltip(id = "pca_loading_pc_ncol_help",
                                                title = "Column number of bar plot of heatmap."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "pca_loading_go_pc_gene_num", label=HTML(paste0("<h5><b>Gene number for GO:</b>",add_help("pca_loading_go_pc_gene_num_help"),"</h5>")),min = 0, value = 200, step = 1))),
                                      bsTooltip(id = "pca_loading_go_pc_gene_num_help",
                                                title = "The number of genes with top n loaddings to perform GO analysis."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(numericInput(inputId = "pca_loading_go_enrich_pvalue", label=HTML(paste0("<h5><b>Pvalue threshold (GO):</b>",add_help("pca_loading_go_enrich_pvalue_help"),"</h5>")),min = 0, value = 0.05, step = 0.01))),
                                      bsTooltip(id = "pca_loading_go_enrich_pvalue_help",
                                                title = "P-value threshold of GO analysis."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "pca_loading_go_padj_method", label=HTML(paste0("<h5><b>Padj method:</b>",add_help("pca_loading_go_padj_method_help"),"</h5>")), choices=c("BH", "holm", "hochberg", "hommel", "bonferroni", "BY", "fdr", "none"), selected = "BH"))),
                                      bsTooltip(id = "pca_loading_go_padj_method_help",
                                                title = "Method used to adjust p-value, chosen from BH, holm, hochberg, hommel, bonferroni, BY, fdr, none."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "pca_loading_go_enrich_qvalue", label=HTML(paste0("<h5><b>Qvalue threshold:</b>",add_help("pca_loading_go_enrich_qvalue_help"),"</h5>")),min = 0, value = 0.05, step = 0.01))),
                                      bsTooltip(id = "pca_loading_go_enrich_qvalue_help",
                                                title = "Qvalue threshold of GO analysis."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "pca_loading_go_show_term", label=HTML(paste0("<h5><b>Show term:</b>",add_help("pca_loading_go_show_term_help"),"</h5>")),min = 0, value = 15, step = 1))),
                                      bsTooltip(id = "pca_loading_go_show_term_help",
                                                title = "The number of GO terms to show."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(numericInput(inputId = "pca_loading_go_term_width", label=HTML(paste0("<h5><b>Term width:</b>",add_help("pca_loading_go_term_width_help"),"</h5>")),min = 0, value = 50, step = 1))),
                                      bsTooltip(id = "pca_loading_go_term_width_help",
                                                title = "The width of shown GO terms."
                                                ,placement = "top", trigger = "hover")
                                    ))
                                ),
                                shinydashboard::box(
                                  title = "Options (adjust plot)",status = "warning",solidHeader = TRUE,collapsible = TRUE,width = NULL,collapsed = TRUE,
                                  shiny::fluidRow(
                                    # Options
                                    shiny::column(
                                      width = 12,
                                      column(6,h5(sliderInput(inputId="pca_loading_bar_plot_height",label="Plot height (Loading BarPlot):", min = 100, max = 2000, value = 1000,step=50))),
                                      column(6,h5(sliderInput(inputId="pca_loading_bar_plot_width",label="Plot width (Loading BarPlot):", min = 100, max = 2000, value = 1000,step=50))),
                                      column(6,h5(sliderInput(inputId="pca_loading_heat_height",label="Plot height (Loading Heatmap):", min = 100, max = 2000, value = 1000,step=50))),
                                      column(6,h5(sliderInput(inputId="pca_loading_heat_width",label="Plot width (Loading Heatmap):", min = 100, max = 2000, value = 1000,step=50))),
                                      column(6,h5(sliderInput(inputId="pca_loading_go_pos_plot_height",label="Plot height (Positive GO):", min = 100, max = 2000, value = 500,step=50))),
                                      column(6,h5(sliderInput(inputId="pca_loading_go_pos_plot_width",label="Plot width (Positive GO):", min = 100, max = 2000, value = 700,step=50))),
                                      column(6,h5(sliderInput(inputId="pca_loading_go_neg_plot_height",label="Plot height (Negative GO):", min = 100, max = 2000, value = 500,step=50))),
                                      column(6,h5(sliderInput(inputId="pca_loading_go_neg_plot_width",label="Plot width (Negative GO):", min = 100, max = 2000, value = 700,step=50)))
                                    )
                                  )),
                                shiny::fluidRow(
                                  # pca loading bar plot
                                  shiny::column(
                                    width = 12,
                                    shinydashboard::box(
                                      title = p("Loading bar plot",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='pca_loading_bar_plot_down',label = "Download PDF",style="padding: 1px 1px 1px 1px;font-size: 60%; ")),status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(shiny::plotOutput("pca_loading_bar_plot", height=1000), align = "center"), style = 'display:block;width:100%;overflow-y: scroll;'
                                    )
                                  ),
                                  # pca loading heat plot
                                  shiny::column(
                                    width = 12,
                                    shinydashboard::box(
                                      title = p("Loading heatmap",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='pca_loading_heat_plot_down',label = "Download PDF",style="padding: 1px 1px 1px 1px;font-size: 60%; ")),status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(shiny::plotOutput("pca_loading_heat_plot", height=1000), align = "center"), style = 'display:block;width:100%;overflow-y: scroll;'
                                    )
                                  )
                                ),
                                shiny::fluidRow(
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = p("Positive loading features (GO table)",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='pca_loading_go_positive_table_down',label = "Download table",style="padding: 1px 1px 1px 1px;font-size: 60%; ")),status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(style="overflow-x:auto",DT::dataTableOutput('pca_loading_go_positive_table'))
                                    )),
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = p("Negative loading features (GO table)",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='pca_loading_go_negative_table_down',label = "Download table",style="padding: 1px 1px 1px 1px;font-size: 60%; ")),status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(style="overflow-x:auto",DT::dataTableOutput('pca_loading_go_negative_table'))
                                    ))
                                ),
                                shiny::fluidRow(
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = p("Positive loading features (GO plot)", HTML('&nbsp;'), HTML('&nbsp;'),downloadButton(outputId='pca_loading_go_positive_plot_down',label = "Download PDF",style="padding: 1px 1px 1px 1px;font-size: 60%; ")),status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(shiny::plotOutput("pca_loading_go_positive_plot", height=500), align = "center"), style = 'display:block;width:100%;overflow-y: scroll;'
                                    )),
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = p("Negative loading features (GO plot)", HTML('&nbsp;'), HTML('&nbsp;'),downloadButton(outputId='pca_loading_go_negative_plot_down',label = "Download PDF",style="padding: 1px 1px 1px 1px;font-size: 60%; ")),status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(shiny::plotOutput("pca_loading_go_negative_plot", height=500), align = "center"), style = 'display:block;width:100%;overflow-y: scroll;'
                                    )
                                  ))),
        ############################  * 3D PCA  ############################
        # 3D PCA
        shinydashboard::tabItem(tabName = "pca_3d",
                                shinydashboard::box(
                                  title = "Options",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                  shiny::fluidRow(
                                    # options
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(numericInput(inputId = "pca_3d_first_pc", label=HTML(paste0("<h5><b>X axis PC:</b>",add_help("pca_3d_first_pc_help"),"</h5>")),min = 0, value = 1, step = 1))),
                                      bsTooltip(id = "pca_3d_first_pc_help",
                                                title = "The principal component to display on the x axis."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "pca_3d_second_pc", label=HTML(paste0("<h5><b>Y axis PC:</b>",add_help("pca_3d_second_pc_help"),"</h5>")),min = 0, value = 2, step = 1))),
                                      bsTooltip(id = "pca_3d_second_pc_help",
                                                title = "The principal component to display on the y axis."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "pca_3d_third_pc", label=HTML(paste0("<h5><b>Z axis PC:</b>",add_help("pca_3d_third_pc_help"),"</h5>")),min = 0, value = 3, step = 1))),
                                      bsTooltip(id = "pca_3d_third_pc_help",
                                                title = "The principal component to display on the z axis."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "pca_3d_group_by", label = HTML(paste0("<h5><b style='color:red;'>Group key:</b>",add_help("pca_3d_group_by_help"),"</h5>")), choices= NULL))),
                                      bsTooltip(id = "pca_3d_group_by_help",
                                                title = "Group information to color samples."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(12,h5(actionButton("pca_3d_plot_run", tags$b("Run",id = "pca_3d_plot_button"), icon = shiny::icon("paper-plane"))))
                                    ))
                                ),
                                shiny::fluidRow(
                                  # pca 3d plot
                                  shiny::column(
                                    width = 12,
                                    shinydashboard::box(
                                      title = "3D PCA",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(plotly::plotlyOutput("pca_3d_plot", height=500), align = "center"), style = 'display:block;width:100%;overflow-y: scroll;'
                                    )
                                  )
                                )
        ),
        ############################  Differential Expression Analysis  ############################
        ############################  * conduct DEA  ############################
        # get dea results
        shinydashboard::tabItem(tabName = "dea_results",
                                shinydashboard::box(
                                  title = "Options",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                  shiny::fluidRow(
                                    # options
                                    shiny::column(
                                      width = 12,
                                      column(3,uiOutput("dea_ref_group_ui")),
                                      bsTooltip(id = "dea_ref_group_ui",
                                                title = "The control condition of samples."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "dea_data_type", label=HTML(paste0("<h5 style='color:red;'><b>Data type:</b>",add_help("dea_data_type_help"),"</h5>")), choices=c("RNA", "ChIP", "ATAC"), selected = "RNA"))),
                                      bsTooltip(id = "dea_data_type_help",
                                                title = "The data type of input count matrix, chosen from RNA, ChIP, ATAC."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "dea_peak_anno_key", label=HTML(paste0("<h5><b style='color:red;'>Peak anno region:</b>",add_help("dea_peak_anno_key_help"),"</h5>")), choices=c("Promoter", "5' UTR", "3' UTR", "Exon", "Intron", "Downstream", "Distal Intergenic", "All"), selected = "All"))),
                                      bsTooltip(id = "dea_peak_anno_key_help",
                                                title = "Peak location (used only when Data type is not RNA), chosen from Promoter, 5 UTR, 3 UTR, Exon, Intron, Downstream, Distal Intergenic, All."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "dea_gene_type", label=HTML(paste0("<h5><b style='color:red;'>Gene type:</b>",add_help("dea_gene_type_help"),"</h5>")), choices=NULL))),
                                      bsTooltip(id = "dea_gene_type_help",
                                                title = "The gene name type of input matrix (for gene ID conversion). For peak-related data, corresponding to the gene name type of second field (peak|(gene)|annoType)."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(selectInput(inputId = "dea_target_gene_type", label=HTML(paste0("<h5><b style='color:red;'>Target gene type:</b>",add_help("dea_target_gene_type_help"),"</h5>")), choices=NULL,multiple=TRUE))),
                                      bsTooltip(id = "dea_target_gene_type_help",
                                                title = "Target gene types (for gene ID conversion). Multiple selections allowed."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "dea_signif", label=HTML(paste0("<h5><b>Signif criterion:</b>",add_help("dea_signif_help"),"</h5>")), choices=c("padj","pvalue"), selected = "padj"))),
                                      bsTooltip(id = "dea_signif_help",
                                                title = "The criterion to select differentially expressed genes or accessible/binding peaks, chosen from padj (adjusted pvalue) and pvalue."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "dea_signif_threshold", label=HTML(paste0("<h5><b>Signif threshold:</b>",add_help("dea_signif_threshold_help"),"</h5>")),min = 0, value = 0.05, step = 0.01))),
                                      bsTooltip(id = "dea_signif_threshold_help",
                                                title = "Significance threshold to get differentially expressed genes or accessible/binding peaks."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "dea_lgc_threshold", label=HTML(paste0("<h5><b>Log2FC threshold:</b>",add_help("dea_lgc_threshold_help"),"</h5>")),min = 0, value = 1, step = 0.1))),
                                      bsTooltip(id = "dea_lgc_threshold_help",
                                                title = "Log2 fold change threshold to get differentially expressed genes or accessible/binding peaks."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(12,h5(actionButton("conduct_dea", tags$b("Run",id = "conduct_dea_button"), icon = shiny::icon("paper-plane"))))
                                    ))
                                ),
                                conditionalPanel(condition = "input.dea_data_type != 'RNA'",
                                                 shinydashboard::box(
                                                   title = "Options (adjust plot)",status = "warning",solidHeader = TRUE,collapsible = TRUE,width = NULL,collapsed = TRUE,
                                                   shiny::fluidRow(
                                                     # Options
                                                     shiny::column(
                                                       width = 12,
                                                       column(6,h5(sliderInput(inputId="dea_upregulated_plot_height",label="Plot height (Up):", min = 100, max = 1000, value = 600,step=50))),
                                                       column(6,h5(sliderInput(inputId="dea_upregulated_plot_width",label="Plot width (Up):", min = 100, max = 1000, value = 600,step=50))),
                                                       column(6,h5(sliderInput(inputId="dea_downregulated_plot_height",label="Plot height (Down):", min = 100, max = 1000, value = 600,step=50))),
                                                       column(6,h5(sliderInput(inputId="dea_downregulated_plot_width",label="Plot width (Down):", min = 100, max = 1000, value = 600,step=50)))
                                                     )
                                                   ))
                                ),
                                shiny::fluidRow(
                                  # all results overview
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = p("All results",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='dea_all_results_table_down',label = "Download table",style="padding: 1px 1px 1px 1px;font-size: 60%; ")), status = "primary", solidHeader = TRUE, collapsible = TRUE, width = NULL,
                                      div(style="overflow-x:auto",DT::dataTableOutput('dea_all_results_table')))
                                  ),
                                  # normalized counts overview
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = p("Normalized counts",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='dea_normalized_counts_table_down',label = "Download table",style="padding: 1px 1px 1px 1px;font-size: 60%; ")), status = "primary", solidHeader = TRUE, collapsible = TRUE, width = NULL,
                                      div(style="overflow-x:auto",DT::dataTableOutput('dea_normalized_counts_table')))
                                  )
                                ),
                                shiny::fluidRow(
                                  # upregulated overview
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = p("Up-regulated",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='dea_upregulated_table_down',label = "Download table",style="padding: 1px 1px 1px 1px;font-size: 60%; ")), status = "primary", solidHeader = TRUE, collapsible = TRUE, width = NULL,
                                      div(style="overflow-x:auto",DT::dataTableOutput('dea_upregulated_table')))
                                  ),
                                  # down regulated overview
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = p("Down-regulated",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='dea_downregulated_table_down',label = "Download table",style="padding: 1px 1px 1px 1px;font-size: 60%; ")), status = "primary", solidHeader = TRUE, collapsible = TRUE, width = NULL,
                                      div(style="overflow-x:auto",DT::dataTableOutput('dea_downregulated_table')))
                                  )
                                ),
                                conditionalPanel(condition = "input.dea_data_type != 'RNA'",
                                                 fluidRow(
                                                   # diff peak up stat
                                                   shiny::column(
                                                     width = 6,
                                                     shinydashboard::box(
                                                       title = p("Up-regulated (stat)",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='dea_upregulated_plot_down',label = "Download PDF",style="padding: 1px 1px 1px 1px;font-size: 60%; ")),status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                                       div(shiny::plotOutput("dea_upregulated_plot", height=500), align = "center"), style = 'display:block;width:100%;overflow-y: scroll;'
                                                     )
                                                   ),
                                                   # diff peak down stat
                                                   shiny::column(
                                                     width = 6,
                                                     shinydashboard::box(
                                                       title = p("Down-regulated (stat)",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='dea_downregulated_plot_down',label = "Download PDF",style="padding: 1px 1px 1px 1px;font-size: 60%; ")),status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                                       div(shiny::plotOutput("dea_downregulated_plot", height=500), align = "center"), style = 'display:block;width:100%;overflow-y: scroll;'
                                                     )
                                                   )
                                                 )
                                )
        ),
        ############################  * visualization interactive  ############################
        # visualze dea results
        shinydashboard::tabItem(tabName = "dea_visualization_i",
                                shinydashboard::box(
                                  title = "Options",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(selectInput(inputId = "visualize_i_type", label=HTML(paste0("<h5><b>Viz type:</b>",add_help("visualize_i_type_help"),"</h5>")), choices=NULL))),
                                      bsTooltip(id = "visualize_i_type_help",
                                                title = "The type of interactive visualization, chosen from VolcanoPlot, MAPlot, ScatterPlot, RankPlot for RNA-seq and RankPlot for peak count-based data (too many points)."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(12,h5(actionButton("visualize_i_dea", tags$b("Run",id = "conduct_visualize_i_button"), icon = shiny::icon("paper-plane"))))
                                    ))
                                ),
                                shinydashboard::box(
                                  title = "Options (advanced)",status = "success",solidHeader = TRUE,collapsible = TRUE,width = NULL,collapsed = TRUE,
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(numericInput(inputId = "dea_vis_i_alpha", label=HTML(paste0("<h5><b>Point opacity:</b>",add_help("dea_vis_i_alpha_help"),"</h5>")),min = 0, max = 1, value = 0.6, step = 0.1))),
                                      bsTooltip(id = "dea_vis_i_alpha_help",
                                                title = "The opacity of the point for visualization."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "dea_vis_i_point_size", label=HTML(paste0("<h5><b>Point size:</b>",add_help("dea_vis_i_point_size_help"),"</h5>")),min = 0, value = 2, step = 1))),
                                      bsTooltip(id = "dea_vis_i_point_size_help",
                                                title = "The size of point."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(textInput(inputId = "dea_vis_i_point_color", label = HTML(paste0("<h5><b>Fill color:</b>",add_help("dea_vis_i_point_color_help"),"</h5>")), value = "blue,grey,red"))),
                                      bsTooltip(id = "dea_vis_i_point_color_help",
                                                title = "Point color for Down, Not, Up regulated features, separated by comma."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "dea_vis_i_log_base", label=HTML(paste0("<h5><b>Log base:</b>",add_help("dea_vis_i_log_base_help"),"</h5>")),min = 1, value = 10, step = 1))),
                                      bsTooltip(id = "dea_vis_i_log_base_help",
                                                title = "The base with respect to which logarithms are computed (used in scatter plot)."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(selectInput(inputId = "dea_vis_i_label_key", label=HTML(paste0("<h5><b>Label key:</b>",add_help("dea_vis_i_label_key_help"),"</h5>")), choices=NULL))),
                                      bsTooltip(id = "dea_vis_i_label_key_help",
                                                title = "The column name of differential analysis result table to use as label. none means row names (SYMBOL in the example data), you can choose ENSEMBL and ENTREZID in the example data."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "dea_vis_i_tick_trans", label=HTML(paste0("<h5><b>Scale transformation:</b>",add_help("dea_vis_i_tick_trans_help"),"</h5>")), choices=c("log","log10","log1p","log2","sqrt","none"), selected = "none"))),
                                      bsTooltip(id = "dea_vis_i_tick_trans_help",
                                                title = "The Y axis scale transformation method. Useful when Y axis scale ticks have a large span (used in volcano plot). Chosen from log, log10, log1p, log2, sqrt, none."
                                                ,placement = "top", trigger = "hover")
                                    ))
                                ),
                                shiny::fluidRow(
                                  shiny::column(
                                    width = 12,
                                    shinydashboard::box(
                                      title = "Visualization",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(plotly::plotlyOutput("dea_vis_i_plot", height=700), align = "center"), style = 'display:block;width:100%;overflow-y: scroll;'
                                    )
                                  )
                                )
        ),
        ############################  * visualization  ############################
        # visualze dea results
        shinydashboard::tabItem(tabName = "dea_visualization",
                                shinydashboard::box(
                                  title = "Visualize",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(12,h5(actionButton("visualize_dea", tags$b("Run",id = "conduct_visualize_button"), icon = shiny::icon("paper-plane"))))
                                    ))
                                ),
                                shinydashboard::box(
                                  title = "Options (advanced)",status = "success",solidHeader = TRUE,collapsible = TRUE,width = NULL, collapsed = TRUE,
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(numericInput(inputId = "dea_vis_alpha", label=HTML(paste0("<h5><b>Point opacity:</b>",add_help("dea_vis_alpha_help"),"</h5>")),min = 0, max = 1, value = 0.6, step = 0.1))),
                                      bsTooltip(id = "dea_vis_alpha_help",
                                                title = "The opacity of the point for visualization."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "dea_vis_point_size", label=HTML(paste0("<h5><b>Point size:</b>",add_help("dea_vis_point_size_help"),"</h5>")),min = 0, value = 2, step = 1))),
                                      bsTooltip(id = "dea_vis_point_size_help",
                                                title = "The size of point."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(textInput(inputId = "dea_vis_point_color", label = HTML(paste0("<h5><b>Fill color:</b>",add_help("dea_vis_point_color_help"),"</h5>")), value = "blue,grey,red"))),
                                      bsTooltip(id = "dea_vis_point_color_help",
                                                title = "Point color for Down, Not, Up regulated features, separated by comma."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(textInput(inputId = "dea_vis_label_gene", label = HTML(paste0("<h5><b>Highlight features:</b>",add_help("dea_vis_label_gene_help"),"</h5>")), value = NULL))),
                                      bsTooltip(id = "dea_vis_label_gene_help",
                                                title = "Gene/Peak name to label or visualize (feature boxplot), separated by comma (this should be row names of DA table). If not provided, the feature boxplot is the top 2 features according to log2 fold change."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(numericInput(inputId = "dea_vis_log_base", label=HTML(paste0("<h5><b>Log base:</b>",add_help("dea_vis_log_base_help"),"</h5>")),min = 1, value = 10, step = 1))),
                                      bsTooltip(id = "dea_vis_log_base_help",
                                                title = "The base with respect to which logarithms are computed (used in scatter plot and feature boxplot)."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "dea_vis_label_key", label=HTML(paste0("<h5><b>Label key:</b>",add_help("dea_vis_label_key_help"),"</h5>")), choices=NULL))),
                                      bsTooltip(id = "dea_vis_label_key_help",
                                                title = "The column name of differential analysis result table to use as label. none means row names (SYMBOL in the example data), you can choose ENSEMBL and ENTREZID in the example data."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "dea_vis_label_size", label=HTML(paste0("<h5><b>Label point size:</b>",add_help("dea_vis_label_size_help"),"</h5>")),min = 0, value = 4, step = 1))),
                                      bsTooltip(id = "dea_vis_label_size_help",
                                                title = "The size of point to label."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(textInput(inputId = "dea_vis_label_color", label = HTML(paste0("<h5><b>Label color:</b>",add_help("dea_vis_label_color_help"),"</h5>")), value = "purple,green"))),
                                      bsTooltip(id = "dea_vis_label_color_help",
                                                title = "Label point color for Up and Down regulated genes, separated by comma."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(numericInput(inputId = "dea_vis_exp_max", label=HTML(paste0("<h5><b>Max range (heatmap):</b>",add_help("dea_vis_exp_max_help"),"</h5>")),min = 0, value = 2, step = 1))),
                                      bsTooltip(id = "dea_vis_exp_max_help",
                                                title = "The max z-score for heatmap."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "dea_vis_exp_min", label=HTML(paste0("<h5><b>Min range (heatmap):</b>",add_help("dea_vis_exp_min_help"),"</h5>")), value = -2, step = 1))),
                                      bsTooltip(id = "dea_vis_exp_min_help",
                                                title = "The min z-score for heatmap."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(textInput(inputId = "dea_vis_exp_color", label = HTML(paste0("<h5><b>Colormap (heatmap):</b>",add_help("dea_vis_exp_color_help"),"</h5>")), value = "green,black,red"))),
                                      bsTooltip(id = "dea_vis_exp_color_help",
                                                title = "Colormap from lowest to highest, separated by comma (for heatmap)."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "dea_vis_legend_position", label=HTML(paste0("<h5><b>Legend position:</b>",add_help("dea_vis_legend_position_help"),"</h5>")), choices=c("top", "bottom", "left", "right", "none"), selected = "top"))),
                                      bsTooltip(id = "dea_vis_legend_position_help",
                                                title = "Legend position, chosen from top, bottom, left, right, and none."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(numericInput(inputId = "dea_vis_legend_height", label=HTML(paste0("<h5><b>Legend height (heatmap):</b>",add_help("dea_vis_legend_height_help"),"</h5>")),min = 0, value = 5, step = 1))),
                                      bsTooltip(id = "dea_vis_legend_height_help",
                                                title = "The legend height of heatmap."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "dea_vis_link_height", label=HTML(paste0("<h5><b>Link length (heatmap):</b>",add_help("dea_vis_link_height_help"),"</h5>")),min = 0, value = 4, step = 1))),
                                      bsTooltip(id = "dea_vis_link_height_help",
                                                title = "The link length of heatmap when adding label features."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "dea_vis_tick_trans", label=HTML(paste0("<h5><b>Tick transformation (volcano):</b>",add_help("dea_vis_tick_trans_help"),"</h5>")), choices=c("log","log10","log1p","log2","sqrt","none"), selected = "none"))),
                                      bsTooltip(id = "dea_vis_tick_trans_help",
                                                title = "The Y axis scale transformation method. Useful when Y axis scale ticks have a large span (used in volcano plot). Chosen from log, log10, log1p, log2, sqrt, none."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "dea_vis_plot_col", label=HTML(paste0("<h5><b>Plot column (feature box):</b>",add_help("dea_vis_plot_col_help"),"</h5>")),min = 0, value = 2, step = 1))),
                                      bsTooltip(id = "dea_vis_plot_col_help",
                                                title = "The plot column in FeaturePlot."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(numericInput(inputId = "dea_vis_heat_height", label=HTML(paste0("<h5><b>Heatmap height (heatmap):</b>",add_help("dea_vis_heat_height_help"),"</h5>")),min = 0, value = 20, step = 1))),
                                      bsTooltip(id = "dea_vis_heat_height_help",
                                                title = "The height of heatmap."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "dea_vis_heat_width", label=HTML(paste0("<h5><b>Heatmap width (heatmap):</b>",add_help("dea_vis_heat_width_help"),"</h5>")),min = 0, value = 20, step = 1))),
                                      bsTooltip(id = "dea_vis_heat_width_help",
                                                title = "The width of heatmap."
                                                ,placement = "top", trigger = "hover")
                                    ))
                                ),
                                shinydashboard::box(
                                  title = "Options (adjust plot)",status = "warning",solidHeader = TRUE,collapsible = TRUE,width = NULL,collapsed = TRUE,
                                  shiny::fluidRow(
                                    # Options
                                    shiny::column(
                                      width = 12,
                                      column(6,h5(sliderInput(inputId="dea_vis_volcano_plot_height",label="Plot height (VolcanoPlot):", min = 100, max = 1000, value = 500,step=50))),
                                      column(6,h5(sliderInput(inputId="dea_vis_volcano_plot_width",label="Plot width (VolcanoPlot):", min = 100, max = 1000, value = 500,step=50))),
                                      column(6,h5(sliderInput(inputId="dea_vis_scatter_plot_height",label="Plot height (ScatterPlot):", min = 100, max = 1000, value = 500,step=50))),
                                      column(6,h5(sliderInput(inputId="dea_vis_scatter_plot_width",label="Plot width (ScatterPlot):", min = 100, max = 1000, value = 500,step=50))),
                                      column(6,h5(sliderInput(inputId="dea_vis_ma_plot_height",label="Plot height (MAPlot):", min = 100, max = 1000, value = 500,step=50))),
                                      column(6,h5(sliderInput(inputId="dea_vis_ma_plot_width",label="Plot width (MAPlot):", min = 100, max = 1000, value = 500,step=50))),
                                      column(6,h5(sliderInput(inputId="dea_vis_rank_plot_height",label="Plot height (RankPlot):", min = 100, max = 1000, value = 500,step=50))),
                                      column(6,h5(sliderInput(inputId="dea_vis_rank_plot_width",label="Plot width (RankPlot):", min = 100, max = 1000, value = 500,step=50))),
                                      column(6,h5(sliderInput(inputId="dea_vis_gene_plot_height",label="Plot height (FeaturePlot):", min = 100, max = 1000, value = 500,step=50))),
                                      column(6,h5(sliderInput(inputId="dea_vis_gene_plot_width",label="Plot width (FeaturePlot):", min = 100, max = 1000, value = 500,step=50))),
                                      column(6,h5(sliderInput(inputId="dea_vis_heat_plot_height",label="Plot height (Heatmap):", min = 100, max = 2000, value = 900,step=50))),
                                      column(6,h5(sliderInput(inputId="dea_vis_heat_plot_width",label="Plot width (Heatmap):", min = 100, max = 2000, value = 900,step=50)))
                                    )
                                  )),
                                shiny::fluidRow(
                                  # Volcano plot
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = p("Volcano plot",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='dea_vis_volcano_plot_down',label = "Download PDF",style="padding: 1px 1px 1px 1px;font-size: 60%; ")),status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(shiny::plotOutput("dea_vis_volcano_plot", height=500), align = "center"), style = 'display:block;width:100%;overflow-y: scroll;'
                                    )
                                  ),
                                  # Scatter plot
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = p("Scatter plot",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='dea_vis_scatter_plot_down',label = "Download PDF",style="padding: 1px 1px 1px 1px;font-size: 60%; ")),status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(shiny::plotOutput("dea_vis_scatter_plot", height=500), align = "center"), style = 'display:block;width:100%;overflow-y: scroll;'
                                    )
                                  ),
                                  # MA plot
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = p("MA plot",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='dea_vis_ma_plot_down',label = "Download PDF",style="padding: 1px 1px 1px 1px;font-size: 60%; ")),status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(shiny::plotOutput("dea_vis_ma_plot", height=500), align = "center"), style = 'display:block;width:100%;overflow-y: scroll;'
                                    )
                                  ),
                                  # Rank plot
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = p("Rank plot",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='dea_vis_rank_plot_down',label = "Download PDF",style="padding: 1px 1px 1px 1px;font-size: 60%; ")),status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(shiny::plotOutput("dea_vis_rank_plot", height=500), align = "center"), style = 'display:block;width:100%;overflow-y: scroll;'
                                    )
                                  ),
                                  # Gene plot
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = p("Feature boxplot",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='dea_vis_gene_plot_down',label = "Download PDF",style="padding: 1px 1px 1px 1px;font-size: 60%; ")),status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(shiny::plotOutput("dea_vis_gene_plot", height=500), align = "center"), style = 'display:block;width:100%;overflow-y: scroll;'
                                    )
                                  ),
                                  # Heatmap
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = p("Heatmap",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='dea_vis_heat_plot_down',label = "Download PDF",style="padding: 1px 1px 1px 1px;font-size: 60%; ")),status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(shiny::plotOutput("dea_vis_heat_plot", height=500), align = "center"), style = 'display:block;width:100%;overflow-y: scroll;'
                                    )
                                  )
                                )
        ),
        ############################  Functional Enrichment Analysis  ############################
        ############################  * GO  ############################
        # GO enrichment
        shinydashboard::tabItem(tabName = "fea_go",
                                shinydashboard::box(
                                  title = "Options",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(selectInput(inputId = "fea_go_type", label=HTML(paste0("<h5><b>GO type:</b>",add_help("fea_go_type_help"),"</h5>")), choices=c("BP","MF","CC","ALL"), selected = "BP"))),
                                      bsTooltip(id = "fea_go_type_help",
                                                title = "The GO type to perform, chosen from BP (Biological Processes), MF (Molecular Functions), CC (Cellular Components), ALL (all above types)."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(12,h5(actionButton("conduct_fea_go", tags$b("Run",id = "conduct_fea_go_button"), icon = shiny::icon("paper-plane"))))
                                    ))
                                ),
                                shinydashboard::box(
                                  title = "Options (advanced)",status = "success",solidHeader = TRUE,collapsible = TRUE,width = NULL,collapsed = TRUE,
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(numericInput(inputId = "fea_go_enrich_pvalue", label=HTML(paste0("<h5><b>Pvalue threshold:</b>",add_help("fea_go_enrich_pvalue_help"),"</h5>")),min = 0, value = 0.05, step = 0.01))),
                                      bsTooltip(id = "fea_go_enrich_pvalue_help",
                                                title = "P-value threshold of GO analysis."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "fea_go_padj_method", label=HTML(paste0("<h5><b>Padj method:</b>",add_help("fea_go_padj_method_help"),"</h5>")), choices=c("BH", "holm", "hochberg", "hommel", "bonferroni", "BY", "fdr", "none"), selected = "BH"))),
                                      bsTooltip(id = "fea_go_padj_method_help",
                                                title = "P-value adjustment method for GO analysis, chosen from BH, holm, hochberg, hommel, bonferroni, BY, fdr, none."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "fea_go_enrich_qvalue", label=HTML(paste0("<h5><b>Qvalue threshold:</b>",add_help("fea_go_enrich_qvalue_help"),"</h5>")),min = 0, value = 0.05, step = 0.01))),
                                      bsTooltip(id = "fea_go_enrich_qvalue_help",
                                                title = "Qvalue threshold of GO analysis."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "fea_go_show_term", label=HTML(paste0("<h5><b>Show term:</b>",add_help("fea_go_show_term_help"),"</h5>")),min = 0, value = 15, step = 1))),
                                      bsTooltip(id = "fea_go_show_term_help",
                                                title = "The number of GO terms to show."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(numericInput(inputId = "fea_go_term_width", label=HTML(paste0("<h5><b>Term width:</b>",add_help("fea_go_term_width_help"),"</h5>")),min = 0, value = 50, step = 1))),
                                      bsTooltip(id = "fea_go_term_width_help",
                                                title = "The width of shown GO terms."
                                                ,placement = "top", trigger = "hover")
                                    ))
                                ),
                                shinydashboard::box(
                                  title = "Options (adjust plot)",status = "warning",solidHeader = TRUE,collapsible = TRUE,width = NULL,collapsed = TRUE,
                                  shiny::fluidRow(
                                    # Options
                                    shiny::column(
                                      width = 12,
                                      column(6,h5(sliderInput(inputId="fea_go_up_plot_height",label="Plot height (Up):", min = 100, max = 2000, value = 500,step=50))),
                                      column(6,h5(sliderInput(inputId="fea_go_up_plot_width",label="Plot width (Up):", min = 100, max = 2000, value = 700,step=50))),
                                      column(6,h5(sliderInput(inputId="fea_go_down_plot_height",label="Plot height (Down):", min = 100, max = 2000, value = 500,step=50))),
                                      column(6,h5(sliderInput(inputId="fea_go_down_plot_width",label="Plot width (Down):", min = 100, max = 2000, value = 700,step=50)))
                                    )
                                  )),
                                shiny::fluidRow(
                                  # GO up overview
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = p("Up-regulated (table)",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='fea_go_up_table_down',label = "Download table",style="padding: 1px 1px 1px 1px;font-size: 60%; ")), status = "primary", solidHeader = TRUE, collapsible = TRUE, width = NULL,
                                      div(style="overflow-x:auto",DT::dataTableOutput('fea_go_up_table')))
                                  ),
                                  # GO down overview
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = p("Down-regulated (table)",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='fea_go_down_table_down',label = "Download table",style="padding: 1px 1px 1px 1px;font-size: 60%; ")), status = "primary", solidHeader = TRUE, collapsible = TRUE, width = NULL,
                                      div(style="overflow-x:auto",DT::dataTableOutput('fea_go_down_table')))
                                  )),
                                shiny::fluidRow(
                                  # GO Up plot
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = p("Up-regulated (plot)",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='fea_go_up_plot_down',label = "Download PDF",style="padding: 1px 1px 1px 1px;font-size: 60%; ")),status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(shiny::plotOutput("fea_go_up_plot", height=500), align = "center"), style = 'display:block;width:100%;overflow-y: scroll;'
                                    )
                                  ),
                                  # GO Down plot
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = p("Down-regulated (plot)",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='fea_go_down_plot_down',label = "Download PDF",style="padding: 1px 1px 1px 1px;font-size: 60%; ")),status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(shiny::plotOutput("fea_go_down_plot", height=500), align = "center"), style = 'display:block;width:100%;overflow-y: scroll;'
                                    )
                                  ))
        ),
        ############################  * KEGG  ############################
        # KEGG enrichment
        shinydashboard::tabItem(tabName = "fea_kegg",
                                shinydashboard::box(
                                  title = "Options",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(selectInput(inputId = "fea_kegg_gene_key", label=HTML(paste0("<h5><b>Gene key:</b>",add_help("fea_kegg_gene_key_help"),"</h5>")), choices=NULL))),
                                      bsTooltip(id = "fea_kegg_gene_key_help",
                                                title = "Gene key used to perform KEGG enrichment. This should match the gene ID type stored in KEGG (e.g. for human and mouse, the gene key should be entrez ID). none means row names."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "fea_kegg_gene_type", label=HTML(paste0("<h5><b>Gene type:</b>",add_help("fea_kegg_gene_type_help"),"</h5>")), choices=NULL))),
                                      bsTooltip(id = "fea_kegg_gene_type_help",
                                                title = "The gene ID type of Gene key. This should match the gene ID type stored in KEGG (e.g. for human and mouse, the gene key should be entrez ID)."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(12,h5(actionButton("conduct_fea_kegg", tags$b("Run",id = "conduct_fea_kegg_button"), icon = shiny::icon("paper-plane"))))
                                    ))
                                ),
                                shinydashboard::box(
                                  title = "Options (advanced)",status = "success",solidHeader = TRUE,collapsible = TRUE,width = NULL,collapsed = TRUE,
                                  shiny::fluidRow(
                                    # options
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(numericInput(inputId = "fea_kegg_enrich_pvalue", label=HTML(paste0("<h5><b>Pvalue threshold:</b>",add_help("fea_kegg_enrich_pvalue_help"),"</h5>")),min = 0, value = 0.05, step = 0.01))),
                                      bsTooltip(id = "fea_kegg_enrich_pvalue_help",
                                                title = "P-value threshold of KEGG analysis."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "fea_kegg_padj_method", label=HTML(paste0("<h5><b>Padj method:</b>",add_help("fea_kegg_padj_method_help"),"</h5>")), choices=c("BH", "holm", "hochberg", "hommel", "bonferroni", "BY", "fdr", "none"), selected = "BH"))),
                                      bsTooltip(id = "fea_kegg_padj_method_help",
                                                title = "P-value adjustment method for KEGG analysis, chosen from BH, holm, hochberg, hommel, bonferroni, BY, fdr, none."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "fea_kegg_enrich_qvalue", label=HTML(paste0("<h5><b>Qvalue threshold:</b>",add_help("fea_kegg_enrich_qvalue_help"),"</h5>")),min = 0, value = 0.05, step = 0.01))),
                                      bsTooltip(id = "fea_kegg_enrich_qvalue_help",
                                                title = "Qvalue threshold of KEGG analysis."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "fea_kegg_show_term", label=HTML(paste0("<h5><b>Show term:</b>",add_help("fea_kegg_show_term_help"),"</h5>")),min = 0, value = 15, step = 1))),
                                      bsTooltip(id = "fea_kegg_show_term_help",
                                                title = "The number of KEGG terms to show."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(numericInput(inputId = "fea_kegg_term_width", label=HTML(paste0("<h5><b>Term width:</b>",add_help("fea_kegg_term_width_help"),"</h5>")),min = 0, value = 50, step = 1))),
                                      bsTooltip(id = "fea_kegg_term_width_help",
                                                title = "The width of shown KEGG terms."
                                                ,placement = "top", trigger = "hover")
                                    ))
                                ),
                                shinydashboard::box(
                                  title = "Options (adjust plot)",status = "warning",solidHeader = TRUE,collapsible = TRUE,width = NULL,collapsed = TRUE,
                                  shiny::fluidRow(
                                    # Options
                                    shiny::column(
                                      width = 12,
                                      column(6,h5(sliderInput(inputId="fea_kegg_up_plot_height",label="Plot height (Up):", min = 100, max = 2000, value = 500,step=50))),
                                      column(6,h5(sliderInput(inputId="fea_kegg_up_plot_width",label="Plot width (Up):", min = 100, max = 2000, value = 700,step=50))),
                                      column(6,h5(sliderInput(inputId="fea_kegg_down_plot_height",label="Plot height (Down):", min = 100, max = 2000, value = 500,step=50))),
                                      column(6,h5(sliderInput(inputId="fea_kegg_down_plot_width",label="Plot width (Down):", min = 100, max = 2000, value = 700,step=50)))
                                    )
                                  )),
                                shiny::fluidRow(
                                  # KEGG up overview
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = p("Up-regulated (table)",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='fea_kegg_up_table_down',label = "Download table",style="padding: 1px 1px 1px 1px;font-size: 60%; ")), status = "primary", solidHeader = TRUE, collapsible = TRUE, width = NULL,
                                      div(style="overflow-x:auto",DT::dataTableOutput('fea_kegg_up_table')))
                                  ),
                                  # KEGG down overview
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = p("Down-regulated (table)",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='fea_kegg_down_table_down',label = "Download table",style="padding: 1px 1px 1px 1px;font-size: 60%; ")), status = "primary", solidHeader = TRUE, collapsible = TRUE, width = NULL,
                                      div(style="overflow-x:auto",DT::dataTableOutput('fea_kegg_down_table')))
                                  )),
                                shiny::fluidRow(
                                  # KEGG Up plot
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = p("Up-regulated (plot)",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='fea_kegg_up_plot_down',label = "Download PDF",style="padding: 1px 1px 1px 1px;font-size: 60%; ")),status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(shiny::plotOutput("fea_kegg_up_plot", height=500), align = "center"), style = 'display:block;width:100%;overflow-y: scroll;'
                                    )
                                  ),
                                  # KEGG Down plot
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = p("Down-regulated (plot)",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='fea_kegg_down_plot_down',label = "Download PDF",style="padding: 1px 1px 1px 1px;font-size: 60%; ")),status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(shiny::plotOutput("fea_kegg_down_plot", height=500), align = "center"), style = 'display:block;width:100%;overflow-y: scroll;'
                                    )
                                  ))
        ),
        ############################  * GSEA  ############################
        # GSEA enrichment
        shinydashboard::tabItem(tabName = "fea_gsea",
                                shinydashboard::box(
                                  title = "Options",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                  shiny::fluidRow(
                                    # options
                                    shiny::column(
                                      width = 12,
                                      column(6,h5(selectInput(inputId = "gsea_gene_key", label=HTML(paste0("<h5><b>Gene key:</b>",add_help("gsea_gene_key_help"),"</h5>")), choices=NULL))),
                                      bsTooltip(id = "gsea_gene_key_help",
                                                title = "Gene key used to perform GSEA. This should match the gene ID type stored in GMT file (e.g. for the example GMT file, the gene key should be entrez ID). none means row names."
                                                ,placement = "top", trigger = "hover"),
                                      column(6,h5(fileInput("gsea_gmt_file_input", label = HTML(paste0("<h5><b>GMT file (gmt):</b>",add_help("gsea_gmt_file_input_help"),"</h5>"))),id = "gsea_gmt_file_input_button")),
                                      bsTooltip(id = "gsea_gmt_file_input_help",
                                                title = "The GMT file (tab delimited file format that describes gene sets) used."
                                                ,placement = "top", trigger = "hover"),

                                      column(4,h5(checkboxInput("gsea_load_data", tags$b("Load Example GMT"), TRUE), id = "gsea_load_button")),
                                      column(4,h5(downloadButton('gsea_down_data', tags$b('Download Example GMT'), href = "https://showteeth.tech/data/holoReg_GSEA_GMT_example.zip"),id = "gsea_down_button"))
                                    )),
                                  shiny::fluidRow(
                                    # options
                                    shiny::column(
                                      width = 12,
                                      column(12,h5(actionButton("conduct_fea_gsea", tags$b("Run",id = "conduct_fea_gsea_button"), icon = shiny::icon("paper-plane"))))
                                    ))
                                ),
                                shinydashboard::box(
                                  title = "Options (advanced)",status = "success",solidHeader = TRUE,collapsible = TRUE,width = NULL,collapsed = TRUE,
                                  shiny::fluidRow(
                                    # options
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(numericInput(inputId = "fea_gsea_minGSSize", label=HTML(paste0("<h5><b>minGSSize:</b>",add_help("fea_gsea_minGSSize_help"),"</h5>")),min = 0, value = 10, step = 1))),
                                      bsTooltip(id = "fea_gsea_minGSSize_help",
                                                title = "Min number of genes in set (gene sets with lower than this many genes in your dataset will be ignored)."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "fea_gsea_maxGSSize", label=HTML(paste0("<h5><b>maxGSSize:</b>",add_help("fea_gsea_maxGSSize_help"),"</h5>")),min = 0, value = 500, step = 1))),
                                      bsTooltip(id = "fea_gsea_maxGSSize_help",
                                                title = "Max number of genes in set (gene sets with bigger than this many genes in your dataset will be ignored)."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "fea_gsea_pvalue", label=HTML(paste0("<h5><b>Pvalue threshold:</b>",add_help("fea_gsea_pvalue_help"),"</h5>")),min = 0, value = 0.05, step = 0.01))),
                                      bsTooltip(id = "fea_gsea_pvalue_help",
                                                title = "P-value threshold of GSEA analysis."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "fea_gsea_padj_method", label=HTML(paste0("<h5><b>Padj method:</b>",add_help("fea_gsea_padj_method_help"),"</h5>")), choices=c("BH", "holm", "hochberg", "hommel", "bonferroni", "BY", "fdr", "none"), selected = "BH"))),
                                      bsTooltip(id = "fea_gsea_padj_method_help",
                                                title = "P-value adjustment method for GSEA analysis, chosen from BH, holm, hochberg, hommel, bonferroni, BY, fdr, none."
                                                ,placement = "top", trigger = "hover")
                                    ))
                                ),
                                shiny::fluidRow(
                                  # GSEA overview
                                  shiny::column(
                                    width = 12,
                                    shinydashboard::box(
                                      title = p("GSEA table",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='fea_gsea_table_down',label = "Download table",style="padding: 1px 1px 1px 1px;font-size: 60%; ")), status = "primary", solidHeader = TRUE, collapsible = TRUE, width = NULL,
                                      div(style="overflow-x:auto",DT::dataTableOutput('fea_gsea_table')))
                                  )),
                                shinydashboard::box(
                                  title = "Options",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                  shiny::fluidRow(
                                    # options
                                    shiny::column(
                                      width = 12,
                                      column(12,h5(textInput(inputId = "fea_gsea_vis_gsid", label=HTML(paste0("<h5><b>Gene set ID:</b>",add_help("fea_gsea_vis_gsid_help"),"</h5>")), value = "GOBP_ADAPTIVE_IMMUNE_RESPONSE"))),
                                      bsTooltip(id = "fea_gsea_vis_gsid_help",
                                                title = "The gene set ID used to visualize."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    # options
                                    shiny::column(
                                      width = 12,
                                      column(12,h5(actionButton("conduct_fea_gsea_vis", tags$b("Run",id = "conduct_fea_gsea_vis_button"), icon = shiny::icon("paper-plane"))))
                                    ))
                                ),
                                shinydashboard::box(
                                  title = "Options (adjust plot)",status = "warning",solidHeader = TRUE,collapsible = TRUE,width = NULL,collapsed = TRUE,
                                  shiny::fluidRow(
                                    # Options
                                    shiny::column(
                                      width = 12,
                                      column(6,h5(sliderInput(inputId="fea_gsea_plot_height",label="Plot height:", min = 100, max = 1000, value = 500,step=50))),
                                      column(6,h5(sliderInput(inputId="fea_gsea_plot_width",label="Plot width:", min = 100, max = 1000, value = 500,step=50)))
                                    )
                                  )),
                                shiny::fluidRow(
                                  # GSEA plot
                                  shiny::column(
                                    width = 12,
                                    shinydashboard::box(
                                      title = p("GSEA plot",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='fea_gsea_plot_plot_down',label = "Download PDF",style="padding: 1px 1px 1px 1px;font-size: 60%; ")),status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(shiny::plotOutput("fea_gsea_plot", height=500), align = "center"), style = 'display:block;width:100%;overflow-y: scroll;'
                                    )
                                  ))
        ),
        ############################  Motif analysis  ############################
        ############################  * Motif enrichment  ############################
        shinydashboard::tabItem(tabName = "motif_enrichment_e",
                                shinydashboard::box(
                                  title = "Options",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                  shiny::fluidRow(
                                    # options
                                    shiny::column(
                                      width = 12,
                                      column(4,h5(selectInput(inputId = "me_method", label = HTML(paste0("<h5><b>Method:</b>",add_help("me_method_help"),"</h5>")), choices= c("HOMER", "MEMEChIP"), selected = "HOMER"))),
                                      bsTooltip(id = "me_method_help",
                                                title = "Method used to perform motif enrichment, chosen from HOMER and MEMEChIP."
                                                ,placement = "top", trigger = "hover"),
                                      column(4,h5(selectInput(inputId = "me_reg_type", label = HTML(paste0("<h5><b style='color:red;'>Regulation:</b>",add_help("me_reg_type_help"),"</h5>")), choices= c("Up_regulated", "Down_regulated", "Not_regulated"), selected = "Up_regulated"))),
                                      bsTooltip(id = "me_reg_type_help",
                                                title = "Perform motif enrichment on which regulation type, chosen from Up_regulated, Down_regulated, Not_regulated."
                                                ,placement = "top", trigger = "hover"),
                                      column(4,h5(textInput(inputId = "me_other_paras", label = HTML(paste0("<h5><b>Parameters:</b>",add_help("me_other_paras_help"),"</h5>")), value = "-len 8,10,12 -size -100,50 -S 25"))),
                                      bsTooltip(id = "me_other_paras_help",
                                                title = "Other parameters to pass to findMotifsGenome.pl, eg: -len 8,10,12 -size -100,50 -S 25."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      conditionalPanel(
                                        condition = "input.me_method == 'HOMER'",
                                        column(4,h5(selectInput(inputId = "me_genome", label=HTML(paste0("<h5><b>Genome:</b>",add_help("me_genome_help"),"</h5>")), choices=c("hg38", "mm10", "custom"), selected = "mm10"))),
                                        bsTooltip(id = "me_genome_help",
                                                  title = "The genome used to find motifs, chosen from hg38, mm10."
                                                  ,placement = "top", trigger = "hover"),
                                        conditionalPanel(
                                          condition = "input.me_genome == 'custom'",
                                          column(8,h5(fileInput("me_genome_file", label = HTML(paste0("<h5><b>Genome file (fasta):</b>",add_help("me_genome_file_help"),"</h5>"))),id = "me_genome_file_button")),
                                          bsTooltip(id = "me_genome_file_help",
                                                    title = "The genome file used to perform motif enrichment."
                                                    ,placement = "top", trigger = "hover")

                                        )
                                      ),
                                      conditionalPanel(
                                        condition = "input.me_method == 'MEMEChIP'",
                                        column(6,h5(fileInput("me_genome_file2", label = HTML(paste0("<h5><b>Genome file (fasta):</b>",add_help("me_genome_file_help2"),"</h5>"))),id = "me_genome_file_button2")),
                                        bsTooltip(id = "me_genome_file_help2",
                                                  title = "The genome file used to perform motif enrichment."
                                                  ,placement = "top", trigger = "hover"),
                                        column(6,h5(fileInput("me_motif_db", label = HTML(paste0("<h5><b>Motif DB (meme):</b>",add_help("me_motif_db_help"),"</h5>"))),id = "me_motif_db_button")),
                                        bsTooltip(id = "me_motif_db_help",
                                                  title = "File contains known motifs in meme format."
                                                  ,placement = "top", trigger = "hover")
                                      )
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(12,h5(actionButton("me_run", tags$b("Run",id = "me_run_button"), icon = shiny::icon("paper-plane"))))
                                    ))
                                ),
                                shiny::fluidRow(
                                  shiny::column(
                                    width = 12,
                                    shinydashboard::box(
                                      title = p("Enriched motifs", HTML('&nbsp;'), HTML('&nbsp;'),downloadButton(outputId='me_enriched_down',label = "Download TAR",style="padding: 1px 1px 1px 1px;font-size: 60%; ")), status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(style="overflow-x:auto",DT::dataTableOutput('me_enriched_table')))
                                  )
                                )
        ),
        ############################  * Motif comparison  ############################
        shinydashboard::tabItem(tabName = "motif_enrichment_c",
                                shinydashboard::box(
                                  title = "Options",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                  shiny::fluidRow(
                                    # options
                                    shiny::column(
                                      width = 12,
                                      column(4,h5(fileInput("mc_source", label = HTML(paste0("<h5><b>Source motif (meme):</b>",add_help("mc_source_help"),"</h5>"))),id = "mc_source_button")),
                                      bsTooltip(id = "mc_source_help",
                                                title = "File contains motifs in meme format."
                                                ,placement = "top", trigger = "hover"),
                                      column(4,h5(fileInput("mc_target", label = HTML(paste0("<h5><b>Target motif (meme):</b>",add_help("mc_target_help"),"</h5>"))),id = "mc_target_button")),
                                      bsTooltip(id = "mc_target_help",
                                                title = "File contains motifs in meme format."
                                                ,placement = "top", trigger = "hover"),
                                      column(4,h5(textInput(inputId = "mc_other_paras", label = HTML(paste0("<h5><b>Parameters:</b>",add_help("mc_other_paras_help"),"</h5>")), value = "-no-ssc -min-overlap 5 -dist pearson -evalue -thresh 10.0"))),
                                      bsTooltip(id = "mc_other_paras_help",
                                                title = "Other parameters to pass to tomtom, eg: -no-ssc -min-overlap 5 -dist pearson -evalue -thresh 10.0."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(12,h5(actionButton("mc_run", tags$b("Run",id = "mc_run_button"), icon = shiny::icon("paper-plane"))))
                                    ))
                                ),
                                shiny::fluidRow(
                                  shiny::column(
                                    width = 12,
                                    shinydashboard::box(
                                      title = p("Comparison results", HTML('&nbsp;'), HTML('&nbsp;'),downloadButton(outputId='mc_down',label = "Download TAR",style="padding: 1px 1px 1px 1px;font-size: 60%; ")), status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(style="overflow-x:auto",DT::dataTableOutput('mc_table')))
                                  )
                                )
        ),
        ############################  Utils  ############################
        ############################  * Gene ID conversion  ############################
        shinydashboard::tabItem(tabName = "utils_convert",
                                shinydashboard::box(
                                  title = "Upload",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                  shiny::fluidRow(
                                    # options
                                    shiny::column(
                                      width = 12,
                                      column(12,h5(fileInput("utils_convert_input", HTML(paste0("<h5><b>File (tsv):</b>",add_help("utils_convert_input_help"),"</h5>"))),id = "utils_convert_iniput_button")),
                                      bsTooltip(id = "utils_convert_input_help",
                                                title = "The file (with header and tab-separated) which needs to perform gene ID conversion."
                                                ,placement = "top", trigger = "hover"),

                                      column(4,h5(checkboxInput("utils_convert_load_data", tags$b("Load Example Data"), TRUE), id = "utils_convert_load_button")),
                                      column(4,h5(downloadButton('utils_convert_down_data', tags$b('Download Example Data'), href = "https://showteeth.tech/data/holoReg_convert_example.zip"),id = "utils_convert_down_button"))
                                    ))
                                ),
                                shinydashboard::box(
                                  title = "Options",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                  shiny::fluidRow(
                                    # options
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(textInput(inputId = "utils_convert_gene_key", label=HTML(paste0("<h5><b>Gene key:</b>",add_help("utils_convert_gene_key_help"),"</h5>"))),id = "utils_convert_gene_key_button")),
                                      bsTooltip(id = "utils_convert_gene_key_help",
                                                title = "The column contains genes to convert. If empty, use row names."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "utils_convert_gene_type", label=HTML(paste0("<h5><b>Gene type:</b>",add_help("utils_convert_gene_type_help"),"</h5>")), choices=NULL),id = "utils_convert_gene_type_button")),
                                      bsTooltip(id = "utils_convert_gene_type_help",
                                                title = "The gene ID type of input file."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "utils_target_gene_type", label=HTML(paste0("<h5><b>Target gene type:</b>",add_help("utils_target_gene_type_help"),"</h5>")), choices=NULL,multiple=TRUE))),
                                      bsTooltip(id = "utils_target_gene_type_help",
                                                title = "Target gene types (for gene ID conversion). Multiple selections allowed."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "utils_data_type", label=HTML(paste0("<h5><b>Data type:</b>",add_help("utils_data_type_help"),"</h5>")), choices=c("RNA", "ChIP", "ATAC"), selected = "RNA"))),
                                      bsTooltip(id = "utils_data_type_help",
                                                title = "The data type of input file, chosen from RNA, ChIP, ATAC."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    # options
                                    shiny::column(
                                      width = 12,
                                      column(12,actionButton("utils_convert_run", tags$b("Run",id = "utils_convert_run_button"), icon = shiny::icon("paper-plane")))
                                    ))
                                ),
                                shiny::fluidRow(
                                  # conversion results overview
                                  shiny::column(
                                    width = 12,
                                    # shinydashboard::box(
                                    #   title = "Conversion results", status = "primary", solidHeader = TRUE, collapsible = TRUE, width = NULL,
                                    #   div(style="overflow-x:auto",DT::dataTableOutput('utils_convert_table')))
                                    shinydashboard::box(
                                      title = p("Conversion results",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='utils_convert_table_down',label = "Download table",style="padding: 1px 1px 1px 1px;font-size: 60%; ")), status = "primary", solidHeader = TRUE, collapsible = TRUE, width = NULL,
                                      div(style="overflow-x:auto",DT::dataTableOutput('utils_convert_table')))
                                  ))
        ),
        ############################  * Count normalization  ############################
        shinydashboard::tabItem(tabName = "utils_normalize",
                                shinydashboard::box(
                                  title = "Upload",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                  shiny::fluidRow(
                                    # options
                                    shiny::column(
                                      width = 12,
                                      column(6,h5(fileInput("utils_count_matrix_input", HTML(paste0("<h5><b>Count matrix file (tsv):</b>",add_help("utils_count_matrix_input_help"),"</h5>"))),id = "utils_count_matrix_button")),
                                      bsTooltip(id = "utils_count_matrix_input_help",
                                                title = "File contains count matrix (tab-separated)."
                                                ,placement = "top", trigger = "hover"),
                                      column(6,h5(fileInput("utils_sample_meta_input", HTML(paste0("<h5><b>Sample metadata file (tsv):</b>",add_help("utils_sample_meta_input_help"),"</h5>"))),id = "utils_sample_meta_button")),
                                      bsTooltip(id = "utils_sample_meta_input_help",
                                                title = "File contains sample conditions (tab-separated)."
                                                ,placement = "top", trigger = "hover"),

                                      column(4,h5(checkboxInput("utils_normalize_load_data", tags$b("Load Example Data"), TRUE), id = "utils_normalize_load_button")),
                                      column(4,h5(downloadButton('utils_normalize_down_data', tags$b('Download Example Data'), href = "https://showteeth.tech/data/holoReg_normalize_example.zip"),id = "utils_normalize_down_button"))
                                    ))
                                ),
                                shinydashboard::box(
                                  title = "Options",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                  shiny::fluidRow(
                                    # options
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(textInput(inputId = "utils_sample_group_key", label=HTML(paste0("<h5><b>Group key:</b>",add_help("utils_sample_group_key_help"),"</h5>"))),id = "utils_sample_condition_button")),
                                      bsTooltip(id = "utils_sample_group_key_help",
                                                title = "Column in input sample metadata file which indicates sample condition."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "utils_normalize_method", label=HTML(paste0("<h5><b>Normalization method:</b>",add_help("utils_normalize_method_help"),"</h5>")), choices=c("DESeq2","TMM","CPM","RPKM","TPM"), selected = "DESeq2"),id = "utils_normalize_method_button")),
                                      bsTooltip(id = "utils_normalize_method_help",
                                                title = "Normalization method, chosen from DESeq2, TMM, CPM, RPKM, TPM."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    # options
                                    shiny::column(
                                      width = 12,
                                      column(12,actionButton("utils_normalize_run", tags$b("Run",id = "utils_normalize_run_button"), icon = shiny::icon("paper-plane")))
                                    ))
                                ),
                                shiny::fluidRow(
                                  # upload own data
                                  shiny::column(
                                    width = 12,
                                    shinydashboard::box(
                                      title = p("Normalized counts",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='utils_normalize_table_down',label = "Download table",style="padding: 1px 1px 1px 1px;font-size: 60%; ")), status = "primary", solidHeader = TRUE, collapsible = TRUE, width = NULL,
                                      div(style="overflow-x:auto",DT::dataTableOutput('utils_normalize_table')))
                                  ))
        ),
        ############################  * Enrichment plot  ############################
        # create plot for enrichment plot
        shinydashboard::tabItem(tabName = "utils_enrichplot",
                                shinydashboard::box(
                                  title = "Upload",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                  shiny::fluidRow(
                                    # options
                                    shiny::column(
                                      width = 12,
                                      column(12,h5(fileInput("utils_enrichplot_fea_res", HTML(paste0("<h5><b>Enrichment file (xlsx):</b>",add_help("utils_enrichplot_fea_res_help"),"</h5>")), accept = c(".xlsx")),id = "utils_enrichplot_fea_res_button")),
                                      bsTooltip(id = "utils_enrichplot_fea_res_help",
                                                title = "Specify the xlsx file contains selected functional enrichment analysis results. Please provide excel talbe (to avoid that some term may contail comma)."
                                                ,placement = "top", trigger = "hover"),

                                      column(4,h5(checkboxInput("utils_enrichplot_load_data", tags$b("Load Example Data"), TRUE), id = "utils_enrichplot_load_button")),
                                      column(4,h5(downloadButton('utils_enrichplot_down_data', tags$b('Download Example Data'), href = "https://showteeth.tech/data/holoReg_fea_viz.zip"),id = "utils_convert_down_button"))
                                    ))
                                ),
                                shinydashboard::box(
                                  title = "Options",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                  shiny::fluidRow(
                                    # options
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(selectInput(inputId = "utils_enrichplot_signif", label=HTML(paste0("<h5><b>Signif criterion:</b>",add_help("utils_enrichplot_signif_help"),"</h5>")), choices=c("p.adjust","pvalue","qvalue", "none"), selected = "p.adjust" ))),
                                      bsTooltip(id = "utils_enrichplot_signif_help",
                                                title = "Significance criterion to show on the plot, chosen from p.adjust, pvalue, qvalue, none (NULL)."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "utils_enrichplot_show_num", label=HTML(paste0("<h5><b>Show term:</b>",add_help("utils_enrichplot_show_num_help"),"</h5>")),min = 0, value = 10, step = 1))),
                                      bsTooltip(id = "utils_enrichplot_show_num_help",
                                                title = "The number of enriched terms to show, select in descending order of the FoldEnrichment."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "utils_enrichplot_term_width", label=HTML(paste0("<h5><b>Term width:</b>",add_help("utils_enrichplot_term_width_help"),"</h5>")),min = 0, value = 50, step = 1))),
                                      bsTooltip(id = "utils_enrichplot_term_width_help",
                                                title = "The width of shown enriched terms."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(textInput(inputId = "utils_enrichplot_fill_color", label = HTML(paste0("<h5><b>Fill color:</b>",add_help("utils_enrichplot_fill_color_help"),"</h5>")), value = "red"))),
                                      bsTooltip(id = "utils_enrichplot_fill_color_help",
                                                title = "Color used to color the bar or dot, used when Signif criterion is none."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    # options
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(textInput(inputId = "utils_enrichplot_grad_color", label = HTML(paste0("<h5><b>Gradient color:</b>",add_help("utils_enrichplot_grad_color_help"),"</h5>")), value = "grey,red"))),
                                      bsTooltip(id = "utils_enrichplot_grad_color_help",
                                                title = "Vector contains gradient colors (low,high), used when Signif criterion is not none (comma-separated)."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    # options
                                    shiny::column(
                                      width = 12,
                                      column(12,h5(actionButton("utils_enrichplot_run", tags$b("Run",id = "utils_enrichplot_run_button"), icon = shiny::icon("paper-plane"))))
                                    ))
                                ),
                                shinydashboard::box(
                                  title = "Options (adjust plot)",status = "warning",solidHeader = TRUE,collapsible = TRUE,width = NULL,collapsed = TRUE,
                                  shiny::fluidRow(
                                    # Options
                                    shiny::column(
                                      width = 12,
                                      column(6,h5(sliderInput(inputId="utils_enrichplot_bar_plot_height",label="Plot height (bar):", min = 100, max = 2000, value = 500,step=50))),
                                      column(6,h5(sliderInput(inputId="utils_enrichplot_bar_plot_width",label="Plot width (bar):", min = 100, max = 2000, value = 700,step=50))),
                                      column(6,h5(sliderInput(inputId="utils_enrichplot_dot_plot_height",label="Plot height (dot):", min = 100, max = 2000, value = 500,step=50))),
                                      column(6,h5(sliderInput(inputId="utils_enrichplot_dot_plot_width",label="Plot width (dot):", min = 100, max = 2000, value = 700,step=50)))
                                    )
                                  )),
                                shiny::fluidRow(
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = p("Enrichment plot (bar)", HTML('&nbsp;'), HTML('&nbsp;'),downloadButton(outputId='utils_enrichplot_bar_plot_down',label = "Download PDF",style="padding: 1px 1px 1px 1px;font-size: 60%; ")),status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(shiny::plotOutput("utils_enrichplot_bar_plot", height=500), align = "center"), style = 'display:block;width:100%;overflow-y: scroll;'
                                    )),
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = p("Enrichment plot (dot)", HTML('&nbsp;'), HTML('&nbsp;'),downloadButton(outputId='utils_enrichplot_dot_plot_down',label = "Download PDF",style="padding: 1px 1px 1px 1px;font-size: 60%; ")),status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(shiny::plotOutput("utils_enrichplot_dot_plot", height=500), align = "center"), style = 'display:block;width:100%;overflow-y: scroll;'
                                    ))
                                )
        ),
        ############################  Peak-based data  ############################
        ############################  * Load data  ############################
        shinydashboard::tabItem(tabName = "peak_data",
                                shinydashboard::box(
                                  title = "Data source",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                  shiny::fluidRow(
                                    # chosen data source
                                    shiny::column(
                                      width = 12,
                                      column(12,h5(radioButtons(inputId = "peak_data_source", label = HTML(paste0("<b>Data Source:</b>",add_help("peak_data_source_help"))), inline = TRUE,
                                                                choices = c("Upload", "GEO"), selected = "Upload"))),
                                      bsTooltip(id = "peak_data_source_help",
                                                title = "The source of data, chosen from GEO (Extract peak files and metadata with GEO accession) and Upload (Upload your own peak files)."
                                                ,placement = "top", trigger = "hover")
                                    ))
                                ),
                                conditionalPanel(condition = "input.peak_data_source == 'Upload'",
                                                 shiny::fluidRow(
                                                   shiny::column(
                                                     width = 6,
                                                     shinydashboard::box(
                                                       title = "Prepare peaks",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                                       shiny::fluidRow(
                                                         shiny::column(
                                                           width = 12,
                                                           column(12,h5(fileInput("peak_input", HTML(paste0("<h5><b>Peak files (tsv):</b>",add_help("peak_input_help"),"</h5>")),multiple = TRUE),id = "peak_input_button")),
                                                           bsTooltip(id = "peak_input_help",
                                                                     title = "Tab-separated peak files. To generate consensus peaks from multiple files, the file should contain five columns (chrom, start, end, name, -log10(p-value)). Should smaller than 100GB."
                                                                     ,placement = "top", trigger = "hover")
                                                         )),
                                                       shiny::fluidRow(
                                                         shiny::column(
                                                           width = 12,
                                                           column(4,h5(checkboxInput("peak_load_data", tags$b("Load Example Data"), TRUE), id = "example_peak_load_button")),
                                                           column(4,h5(downloadButton('peak_down_data', tags$b('Download Example Data'), href = "https://showteeth.tech/data/holoReg_example.zip"),id = "example_peak_down_button")),
                                                           column(12,h5(actionButton("peak_upload_data", tags$b("Upload"), icon = shiny::icon("paper-plane")),id = "upload_peak_button"))
                                                         ))
                                                     )),
                                                   shiny::column(
                                                     width = 6,
                                                     shinydashboard::box(
                                                       title = "Peak set/overview", status = "primary", solidHeader = TRUE, collapsible = TRUE, width = NULL,
                                                       div(style="overflow-x:auto",DT::dataTableOutput('data_peak_set')))
                                                   )
                                                 )
                                ),
                                conditionalPanel(condition = "input.peak_data_source == 'GEO'",
                                                 shiny::fluidRow(
                                                   shiny::column(
                                                     width = 12,
                                                     shinydashboard::box(
                                                       title = "Prepare peaks",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                                       shiny::fluidRow(
                                                         # Search GEO data
                                                         shiny::column(
                                                           width = 12,
                                                           column(3,h5(textInput(inputId = "peak_geo_acce", label = HTML(paste0("<h5><b>GEO accession:</b>",add_help("peak_geo_acce_help"),"</h5>")), placeholder = "GSE122775"))),
                                                           bsTooltip(id = "peak_geo_acce_help",
                                                                     title = "GEO accession number."
                                                                     ,placement = "top", trigger = "hover"),
                                                           column(3,h5(numericInput(inputId = "peak_geo_supp_index", label=HTML(paste0("<h5><b style='color:red;'>Supp. index:</b>",add_help("peak_geo_supp_index_help"),"</h5>")),min = 0, value = 1, step = 1))),
                                                           bsTooltip(id = "peak_geo_supp_index_help",
                                                                     title = "The index of supplementary files to download."
                                                                     ,placement = "top", trigger = "hover"),
                                                           column(3,h5(textInput(inputId = "peak_geo_supp_fr", label=HTML(paste0("<h5><b>File regex:</b>",add_help("peak_geo_supp_fr_help"),"</h5>")), placeholder = "bed"))),
                                                           bsTooltip(id = "peak_geo_supp_fr_help",
                                                                     title = "The regex to extract correct peak files (e.g. bed). If not provided, when multiple file extensions are available in the downloaded tar file, use the first file extension."
                                                                     ,placement = "top", trigger = "hover"),
                                                           column(3,h5(textInput(inputId = "peak_geo_supp_ec", label=HTML(paste0("<h5><b>Useless column(s):</b>",add_help("peak_geo_supp_ec_help"),"</h5>")), value = "length,width"))),
                                                           bsTooltip(id = "peak_geo_supp_ec_help",
                                                                     title = "The useless columns to remove (case-insensitive, comma-separated), e.g., length,width."
                                                                     ,placement = "top", trigger = "hover"),
                                                         )),
                                                       shiny::fluidRow(
                                                         shiny::column(
                                                           width = 12,
                                                           column(12,h5(actionButton("peak_geo_run", tags$b("Search",id = "peak_geo_run_button"), icon = shiny::icon("paper-plane"))))
                                                         ))
                                                     ))),
                                                 shiny::fluidRow(
                                                   # count matrix overview
                                                   shiny::column(
                                                     width = 6,
                                                     shinydashboard::box(
                                                       title = p("Peak set/overview",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='peak_geo_matrix_down',label = "Download table",style="padding: 1px 1px 1px 1px;font-size: 60%; ")), status = "primary", solidHeader = TRUE, collapsible = TRUE, width = NULL,
                                                       div(style="overflow-x:auto",DT::dataTableOutput('peak_geo_set')))
                                                   ),
                                                   # raw sample metadata overview
                                                   shiny::column(
                                                     width = 6,
                                                     shinydashboard::box(
                                                       title = p("Sample metadata",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='peak_geo_sample_meta_raw_down',label = "Download table",style="padding: 1px 1px 1px 1px;font-size: 60%; ")), status = "primary", solidHeader = TRUE, collapsible = TRUE, width = NULL,
                                                       div(style="overflow-x:auto",DT::dataTableOutput('peak_geo_sample_meta_raw')))
                                                   ))
                                )),

        ############################  * Consensus peak  ############################
        # consensus peak
        shinydashboard::tabItem(tabName = "consensus",
                                shinydashboard::box(
                                  title = "Options",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                  shiny::fluidRow(
                                    # options
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(selectInput(inputId = "peak_cp_rep_type", label=HTML(paste0("<h5><b>Replicate type:</b>",add_help("peak_cp_rep_type_help"),"</h5>")), choices=c("bio","tec"), selected = "bio"),id = "peak_cp_rep_type_button")),
                                      bsTooltip(id = "peak_cp_rep_type_help",
                                                title = "Replicate type, chosen from bio (biological) and tec (technical)."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "peak_cp_overlap", label=HTML(paste0("<h5><b style='color:red;'>Min overlap Num:</b>",add_help("peak_cp_overlap_help"),"</h5>")),min = 0, value = 1, step = 1))),
                                      bsTooltip(id = "peak_cp_overlap_help",
                                                title = "Set the minimum number of occurrence. The occurrence of peaks in all provided peak files bigger than this threshold are considered."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    # options
                                    shiny::column(
                                      width = 12,
                                      column(12,actionButton("peak_cp_run", tags$b("Run",id = "peak_cp_run_button"), icon = shiny::icon("paper-plane")))
                                    ))
                                ),
                                shinydashboard::box(
                                  title = "Options (advanced)",status = "success",solidHeader = TRUE,collapsible = TRUE,width = NULL,collapsed = TRUE,
                                  shiny::fluidRow(
                                    # options
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(numericInput(inputId = "peak_cp_st", label=HTML(paste0("<h5><b>Stringency threshold:</b>",add_help("peak_cp_st_help"),"</h5>")),min = 0, value = 1e-8, step = 1e-8))),
                                      bsTooltip(id = "peak_cp_st_help",
                                                title = "Set a threshold on p-values, where peaks with p-value lower than this threshold, are considered stringent peaks."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "peak_cp_wt", label=HTML(paste0("<h5><b>Weak threshold:</b>",add_help("peak_cp_wt_help"),"</h5>")),min = 0, value = 1e-4, step = 1e-4))),
                                      bsTooltip(id = "peak_cp_wt_help",
                                                title = "Set a threshold on p-values, such that peaks with p-value between this and stringency threshold, are considered weak peaks."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "peak_cp_gamma", label=HTML(paste0("<h5><b>Gamma:</b>",add_help("peak_cp_gamma_help"),"</h5>")),min = 0, value = 1e-8, step = 1e-8))),
                                      bsTooltip(id = "peak_cp_gamma_help",
                                                title = "Set the combined stringency threshold. Peaks with combined p-value below this threshold are confirmed peaks."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "peak_cp_alpha", label=HTML(paste0("<h5><b>Alpha:</b>",add_help("peak_cp_alpha_help"),"</h5>")),min = 0, value = 0.05, step = 0.01))),
                                      bsTooltip(id = "peak_cp_alpha_help",
                                                title = "Set the threshold for Benjamini-Hochberg multiple testing correction."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    # options
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(selectInput(inputId = "peak_cp_mi", label=HTML(paste0("<h5><b>Multiple intersections:</b>",add_help("peak_cp_mi_help"),"</h5>")), choices=c("Lowest","Highest"), selected = "Lowest"))),
                                      bsTooltip(id = "peak_cp_mi_help",
                                                title = "When multiple peaks from a sample overlap with a given peak, this argument defines which of the peaks to be considered: the one with lowest p-value, or the one with highest p-value? Chosen from Lowest and Highest."
                                                ,placement = "top", trigger = "hover")
                                    ))
                                ),
                                shiny::fluidRow(
                                  # conversion results overview
                                  shiny::column(
                                    width = 12,
                                    shinydashboard::box(
                                      title = p("Consensus peaks",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='peak_cp_table_down',label = "Download table",style="padding: 1px 1px 1px 1px;font-size: 60%; ")), status = "primary", solidHeader = TRUE, collapsible = TRUE, width = NULL,
                                      div(style="overflow-x:auto",DT::dataTableOutput('peak_cp_table')))
                                  ))
        ),
        ############################  * Peak profile  ############################
        # peak profile
        shinydashboard::tabItem(tabName = "peak_profile",
                                shinydashboard::box(
                                  title = "Analyze",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                  shiny::fluidRow(
                                    # options
                                    shiny::column(
                                      width = 12,
                                      column(12,actionButton("peak_pp_run", tags$b("Run",id = "peak_pp_run_button"), icon = shiny::icon("paper-plane")))
                                    ))
                                ),
                                shinydashboard::box(
                                  title = "Options (advanced)",status = "success",solidHeader = TRUE,collapsible = TRUE,width = NULL,collapsed = TRUE,
                                  shiny::fluidRow(
                                    # options
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(textInput(inputId = "peak_pp_weight", label = HTML(paste0("<h5><b>Weight col:</b>",add_help("peak_pp_weight_help"),"</h5>")), value = NULL))),
                                      bsTooltip(id = "peak_pp_weight_help",
                                                title = "The column name of weight when creating heatmap of peak binding to TSS regions."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "peak_pp_up_dist", label=HTML(paste0("<h5><b style='color:red;'>Up dist:</b>",add_help("peak_pp_up_dist_help"),"</h5>")),min = 0, value = 3000, step = 1))),
                                      bsTooltip(id = "debatac_pp_up_dist_help",
                                                title = "The upstream distance from the TSS."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "peak_pp_down_dist", label=HTML(paste0("<h5><b style='color:red;'>Down dist:</b>",add_help("peak_pp_down_dist_help"),"</h5>")),min = 0, value = 3000, step = 1))),
                                      bsTooltip(id = "peak_pp_down_dist_help",
                                                title = "The downstream distance from the TSS."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(textInput(inputId = "peak_pp_color", label = HTML(paste0("<h5><b>Color:</b>",add_help("peak_pp_color_help"),"</h5>")), value = "red"))),
                                      bsTooltip(id = "peak_pp_color_help",
                                                title = "The color (e.g. red)/palette (e.g. RdYlGn) used for heatmap of peak binding to TSS regions."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    # options
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(numericInput(inputId = "peak_pp_conf", label=HTML(paste0("<h5><b>Conf:</b>",add_help("peak_pp_conf_help"),"</h5>")),min = 0, value = 0.95, step = 0.05))),
                                      bsTooltip(id = "peak_pp_conf_help",
                                                title = "The confidence interval when creating average profile of peaks binding to TSS region."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "peak_pp_up_rel", label=HTML(paste0("<h5><b>Up relative dist:</b>",add_help("peak_pp_up_rel_help"),"</h5>")),min = 0, value = 0.2, step = 0.1))),
                                      bsTooltip(id = "peak_pp_up_rel_help",
                                                title = "The percentage of total length of body regions used as upstream distance from the TSS."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "peak_pp_down_rel", label=HTML(paste0("<h5><b>Down relative dist:</b>",add_help("peak_pp_down_rel_help"),"</h5>")),min = 0, value = 0.2, step = 0.1))),
                                      bsTooltip(id = "peak_pp_down_rel_help",
                                                title = "The percentage of total length of body regions used as downstream distance from the TSS."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "peak_pp_nbin", label=HTML(paste0("<h5><b>Bin Num:</b>",add_help("peak_pp_nbin_help"),"</h5>")),min = 0, value = 800, step = 1))),
                                      bsTooltip(id = "peak_pp_nbin_help",
                                                title = "The bin number when creating average profile of peaks binding to TSS region."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    # options
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(selectInput(inputId = "peak_pp_region_type", label=HTML(paste0("<h5><b>Region type:</b>",add_help("peak_pp_region_type_help"),"</h5>")), choices=c("start_site", "end_site", "body"), selected = "body"))),
                                      bsTooltip(id = "peak_pp_region_type_help",
                                                title = "The region type. One of start_site, end_site, body."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "peak_pp_by", label=HTML(paste0("<h5><b>Gene structure:</b>",add_help("peak_pp_by_help"),"</h5>")), choices=c("gene", "transcript", "exon", "intron", "3UTR", "5UTR"), selected = "gene"))),
                                      bsTooltip(id = "peak_pp_by_help",
                                                title = "The region type of gene structure. One of gene, transcript, exon, intron, 3UTR, 5UTR."
                                                ,placement = "top", trigger = "hover")
                                    ))
                                ),
                                shinydashboard::box(
                                  title = "Options (adjust plot)",status = "warning",solidHeader = TRUE,collapsible = TRUE,width = NULL,collapsed = TRUE,
                                  shiny::fluidRow(
                                    # Options
                                    shiny::column(
                                      width = 12,
                                      column(6,h5(sliderInput(inputId="peak_pp_heatmap_plot_height",label="Plot height (Heatmap):", min = 100, max = 1000, value = 500,step=50))),
                                      column(6,h5(sliderInput(inputId="peak_pp_heatmap_plot_width",label="Plot width (Heatmap):", min = 100, max = 1000, value = 500,step=50))),
                                      column(6,h5(sliderInput(inputId="peak_pp_average_plot_height",label="Plot height (BindingProfile):", min = 100, max = 1000, value = 500,step=50))),
                                      column(6,h5(sliderInput(inputId="peak_pp_average_plot_width",label="Plot width (BindingProfile):", min = 100, max = 1000, value = 500,step=50))),
                                      column(6,h5(sliderInput(inputId="peak_pp_region_plot_height",label="Plot height (RegionProfile):", min = 100, max = 1000, value = 500,step=50))),
                                      column(6,h5(sliderInput(inputId="peak_pp_region_plot_width",label="Plot width (RegionProfile):", min = 100, max = 1000, value = 500,step=50)))
                                    )
                                  )),
                                shiny::fluidRow(
                                  # Heatmap of ChIP binding to TSS regions
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = p("Binding heatmap",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='peak_pp_heatmap_plot_down',label = "Download PDF",style="padding: 1px 1px 1px 1px;font-size: 60%; ")),status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(shiny::plotOutput("peak_pp_heatmap_plot", height=500), align = "center"), style = 'display:block;width:100%;overflow-y: scroll;'
                                    )
                                  ),
                                  # Average Profile of ChIP peaks binding to TSS region
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = p("Average binding profile",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='peak_pp_average_plot_down',label = "Download PDF",style="padding: 1px 1px 1px 1px;font-size: 60%; ")),status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(shiny::plotOutput("peak_pp_average_plot", height=500), align = "center"), style = 'display:block;width:100%;overflow-y: scroll;'
                                    )
                                  )),
                                shiny::fluidRow(
                                  # Profile of ChIP peaks binding to different regions
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = p("Region profile",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='peak_pp_region_plot_down',label = "Download PDF",style="padding: 1px 1px 1px 1px;font-size: 60%; ")),status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(shiny::plotOutput("peak_pp_region_plot", height=500), align = "center"), style = 'display:block;width:100%;overflow-y: scroll;'
                                    )
                                  ))
        ),
        ############################  * Peak annotation  ############################
        # peak annotation
        shinydashboard::tabItem(tabName = "peak_annotation",
                                shinydashboard::box(
                                  title = "Options",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                  shiny::fluidRow(
                                    # options
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(numericInput(inputId = "peak_pa_up_dist", label=HTML(paste0("<h5><b style='color:red;'>Up dist:</b>",add_help("peak_pa_up_dist_help"),"</h5>")),min = 0, value = 20000, step = 1))),
                                      bsTooltip(id = "peak_pa_up_dist_help",
                                                title = "The upstream distance from the TSS for peak annotation."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "peak_pa_down_dist", label=HTML(paste0("<h5 style='color:red;'><b>Down dist:</b>",add_help("peak_pa_down_dist_help"),"</h5>")),min = 0, value = 20000, step = 1))),
                                      bsTooltip(id = "peak_pa_down_dist_help",
                                                title = "The downstream distance from the TSS for peak annotation."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "peak_pa_seq_type", label=HTML(paste0("<h5><b>Peak seq style:</b>",add_help("peak_pa_seq_type_help"),"</h5>")), choices=c("UCSC", "NCBI", "Ensembl", "none"), selected = "none"))),
                                      bsTooltip(id = "peak_pa_seq_type_help",
                                                title = "The style of peak's chr, chosen from UCSC, NCBI, Ensembl, none (automatic identification). The genome used to generate the peak files should be compatible with TxDb."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "peak_pa_txdb_seqtype", label=HTML(paste0("<h5><b>TxDb seq style:</b>",add_help("peak_pa_txdb_seqtype_help"),"</h5>")), choices=c("UCSC", "NCBI", "Ensembl", "none"), selected = "none"))),
                                      bsTooltip(id = "peak_pa_txdb_seqtype_help",
                                                title = "The style of TxDb's chr, chosen from UCSC, NCBI, Ensembl, none (automatic identification). The genome used to generate the peak files should be compatible with TxDb."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    # options
                                    shiny::column(
                                      width = 12,
                                      column(12,actionButton("peak_pa_run", tags$b("Run",id = "peak_pa_run_button"), icon = shiny::icon("paper-plane")))
                                    ))
                                ),
                                shinydashboard::box(
                                  title = "Options (adjust plot)",status = "warning",solidHeader = TRUE,collapsible = TRUE,width = NULL,collapsed = TRUE,
                                  shiny::fluidRow(
                                    # Options
                                    shiny::column(
                                      width = 12,
                                      column(6,h5(sliderInput(inputId="peak_pa_pie_plot_height",label="Plot height (Pie):", min = 100, max = 1500, value = 700,step=50))),
                                      column(6,h5(sliderInput(inputId="peak_pa_pie_plot_width",label="Plot width (Pie):", min = 100, max = 1500, value = 700,step=50))),
                                      column(6,h5(sliderInput(inputId="peak_pa_distribution_plot_height",label="Plot height (Distribution):", min = 100, max = 1000, value = 200,step=50))),
                                      column(6,h5(sliderInput(inputId="peak_pa_distribution_plot_width",label="Plot width (Distribution):", min = 100, max = 1000, value = 500,step=50))),
                                      column(6,h5(sliderInput(inputId="peak_pa_upset_plot_height",label="Plot height (Upset):", min = 100, max = 1000, value = 500,step=50))),
                                      column(6,h5(sliderInput(inputId="peak_pa_upset_plot_width",label="Plot width (Upset):", min = 100, max = 2000, value = 1000,step=50)))
                                    )
                                  )),
                                shiny::fluidRow(
                                  # annotation results
                                  shiny::column(
                                    width = 12,
                                    shinydashboard::box(
                                      title = p("Peak annotation results",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='peak_pa_anno_table_down',label = "Download table",style="padding: 1px 1px 1px 1px;font-size: 60%; ")), status = "primary", solidHeader = TRUE, collapsible = TRUE, width = NULL,
                                      div(style="overflow-x:auto",DT::dataTableOutput('peak_pa_anno_table')))
                                  )),
                                shiny::fluidRow(
                                  # genomic annotation distribution
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = p("Pie plot",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='peak_pa_pie_plot_down',label = "Download PDF",style="padding: 1px 1px 1px 1px;font-size: 60%; ")),status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(shiny::plotOutput("peak_pa_pie_plot", height=500), align = "center"), style = 'display:block;width:100%;overflow-y: scroll;'
                                    )
                                  ),
                                  # distribution of TF-binding loci relative to TSS
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = p("Distribution plot",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='peak_pa_distribution_plot_down',label = "Download PDF",style="padding: 1px 1px 1px 1px;font-size: 60%; ")),status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(shiny::plotOutput("peak_pa_distribution_plot", height=500), align = "center"), style = 'display:block;width:100%;overflow-y: scroll;'
                                    )
                                  )),
                                shiny::fluidRow(
                                  # annotation overlap
                                  shiny::column(
                                    width = 12,
                                    shinydashboard::box(
                                      title = p("Upset plot",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='peak_pa_upset_plot_down',label = "Download PDF",style="padding: 1px 1px 1px 1px;font-size: 60%; ")),status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(shiny::plotOutput("peak_pa_upset_plot", height=500), align = "center"), style = 'display:block;width:100%;overflow-y: scroll;'
                                    )
                                  ))
        ),
        ############################  * Motif analysis  ############################
        ############################  ** motif enrichment  ############################
        shinydashboard::tabItem(tabName = "peak_motif_enrichment_e",
                                shinydashboard::box(
                                  title = "Options",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                  shiny::fluidRow(
                                    # options
                                    shiny::column(
                                      width = 12,
                                      column(4,h5(selectInput(inputId = "peak_me_anno_key", label=HTML(paste0("<h5><b style='color:red;'>Anno region:</b>",add_help("peak_me_anno_key_help"),"</h5>")), choices=c("Promoter", "5' UTR", "3' UTR", "Exon", "Intron", "Downstream", "Distal Intergenic", "All"), selected = "Promoter"))),
                                      bsTooltip(id = "peak_me_anno_key_help",
                                                title = "The genomic annotation used in annotation column of the peak annotation."
                                                ,placement = "top", trigger = "hover"),
                                      column(4,h5(selectInput(inputId = "peak_me_method", label = HTML(paste0("<h5><b>Method:</b>",add_help("peak_me_method_help"),"</h5>")), choices= c("HOMER", "MEMEChIP"), selected = "HOMER"))),
                                      bsTooltip(id = "peak_me_method_help",
                                                title = "Method used to perform motif enrichment, chosen from HOMER and MEMEChIP."
                                                ,placement = "top", trigger = "hover"),
                                      column(4,h5(textInput(inputId = "peak_me_other_paras", label = HTML(paste0("<h5><b>Parameters:</b>",add_help("peak_me_other_paras_help"),"</h5>")), value = "-len 8,10,12 -size -100,50 -S 25"))),
                                      bsTooltip(id = "peak_me_other_paras_help",
                                                title = "Other parameters to pass to findMotifsGenome.pl, eg: -len 8,10,12 -size -100,50 -S 25."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      conditionalPanel(
                                        condition = "input.peak_me_method == 'HOMER'",
                                        column(4,h5(selectInput(inputId = "peak_me_genome", label=HTML(paste0("<h5><b>Genome:</b>",add_help("peak_me_genome_help"),"</h5>")), choices=c("hg38", "mm10", "custom"), selected = "mm10"))),
                                        bsTooltip(id = "peak_me_genome_help",
                                                  title = "The genome used to find motifs, chosen from hg38, mm10."
                                                  ,placement = "top", trigger = "hover"),
                                        conditionalPanel(
                                          condition = "input.peak_me_genome == 'custom'",
                                          column(4,h5(fileInput("peak_me_genome_file", label = HTML(paste0("<h5><b>Genome file (fasta):</b>",add_help("peak_me_genome_file_help"),"</h5>"))),id = "peak_me_genome_file_button")),
                                          bsTooltip(id = "peak_me_genome_file_help",
                                                    title = "The genome file used to perform motif enrichment."
                                                    ,placement = "top", trigger = "hover")

                                        )
                                      ),
                                      conditionalPanel(
                                        condition = "input.peak_me_method == 'MEMEChIP'",
                                        column(4,h5(fileInput("peak_me_genome_file2", label = HTML(paste0("<h5><b>Genome file (fasta):</b>",add_help("peak_me_genome_file_help2"),"</h5>"))),id = "peak_me_genome_file_button2")),
                                        bsTooltip(id = "peak_me_genome_file_help2",
                                                  title = "The genome file used to perform motif enrichment."
                                                  ,placement = "top", trigger = "hover"),
                                        column(4,h5(fileInput("peak_me_motif_db", label = HTML(paste0("<h5><b>Motif DB (meme):</b>",add_help("peak_me_motif_db_help"),"</h5>"))),id = "peak_me_motif_db_button")),
                                        bsTooltip(id = "peak_me_motif_db_help",
                                                  title = "File contains known motifs in meme format."
                                                  ,placement = "top", trigger = "hover")
                                      )
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(12,h5(actionButton("peak_me_run", tags$b("Run",id = "peak_me_run_button"), icon = shiny::icon("paper-plane"))))
                                    ))
                                ),
                                shiny::fluidRow(
                                  shiny::column(
                                    width = 12,
                                    shinydashboard::box(
                                      title = p("Enriched motifs", HTML('&nbsp;'), HTML('&nbsp;'),downloadButton(outputId='peak_me_enriched_down',label = "Download TAR",style="padding: 1px 1px 1px 1px;font-size: 60%; ")), status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(style="overflow-x:auto",DT::dataTableOutput('peak_me_enriched_table')))
                                  )
                                )
        ),
        ############################  ** motif comparison  ############################
        shinydashboard::tabItem(tabName = "peak_motif_enrichment_c",
                                shinydashboard::box(
                                  title = "Options",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                  shiny::fluidRow(
                                    # options
                                    shiny::column(
                                      width = 12,
                                      column(4,h5(fileInput("peak_mc_source", label = HTML(paste0("<h5><b>Source motif (meme):</b>",add_help("peak_mc_source_help"),"</h5>"))),id = "peak_mc_source_button")),
                                      bsTooltip(id = "peak_mc_source_help",
                                                title = "File contains motifs in meme format."
                                                ,placement = "top", trigger = "hover"),
                                      column(4,h5(fileInput("peak_mc_target", label = HTML(paste0("<h5><b>Target motif (meme):</b>",add_help("peak_mc_target_help"),"</h5>"))),id = "peak_mc_target_button")),
                                      bsTooltip(id = "peak_mc_target_help",
                                                title = "File contains motifs in meme format."
                                                ,placement = "top", trigger = "hover"),
                                      column(4,h5(textInput(inputId = "peak_mc_other_paras", label = HTML(paste0("<h5><b>Parameters:</b>",add_help("peak_mc_other_paras_help"),"</h5>")), value = "-no-ssc -min-overlap 5 -dist pearson -evalue -thresh 10.0"))),
                                      bsTooltip(id = "peak_mc_other_paras_help",
                                                title = "Other parameters to pass to tomtom, eg: -no-ssc -min-overlap 5 -dist pearson -evalue -thresh 10.0."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(12,h5(actionButton("peak_mc_run", tags$b("Run",id = "peak_mc_run_button"), icon = shiny::icon("paper-plane"))))
                                    ))
                                ),
                                shiny::fluidRow(
                                  shiny::column(
                                    width = 12,
                                    shinydashboard::box(
                                      title = p("Comparison results", HTML('&nbsp;'), HTML('&nbsp;'),downloadButton(outputId='peak_mc_down',label = "Download TAR",style="padding: 1px 1px 1px 1px;font-size: 60%; ")), status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(style="overflow-x:auto",DT::dataTableOutput('peak_mc_table')))
                                  )
                                )
        ),

        ############################  Infer TFs (RNA-seq)  ############################
        ############################  * TF enrichment analysis  ############################
        shinydashboard::tabItem(tabName = "infertfs_rna_tf",
                                shinydashboard::box(
                                  title = "Options",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                  shiny::fluidRow(
                                    # options
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(fileInput("rna_tf_gene", HTML(paste0("<h5><b>Gene file (tsv):</b>",add_help("rna_tf_gene_help"),"</h5>"))),id = "rna_tf_gene_button")),
                                      bsTooltip(id = "rna_tf_gene_help",
                                                title = "Specify the file (tab-separated) contains genes (the first column) for TF enrichment analysis, can be differentially expressed genes."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "rna_tf_method", label=HTML(paste0("<h5><b>Method:</b>",add_help("rna_tf_method_help"),"</h5>")), choices=c("ChEA3", "BART2", "TFEA.ChIP"), selected = "ChEA3"))),
                                      bsTooltip(id = "rna_tf_method_help",
                                                title = "Method to perform TF enrichment analysis, chosen from ChEA3 (human/mouse), BART2 (human/mouse), TFEA.ChIP (human)."
                                                ,placement = "top", trigger = "hover"),
                                      conditionalPanel(
                                        condition = "input.rna_tf_method == 'TFEA.ChIP'",
                                        column(3,h5(fileInput("rna_tf_control_gene", label = HTML(paste0("<h5><b>Control gene file (tsv):</b>",add_help("rna_tf_control_gene_help"),"</h5>"))),id = "rna_tf_control_gene_button")),
                                        bsTooltip(id = "rna_tf_control_gene_help",
                                                  title = "Specify the file (tab-separated) contains contorl genes for TF enrichment analysis, can be non-differentially expressed genes."
                                                  ,placement = "top", trigger = "hover")
                                      ),
                                      column(3,h5(textInput(inputId = "rna_tf_vis_label", label = HTML(paste0("<h5><b>Highlight TF (plot):</b>",add_help("rna_tf_vis_label_help"),"</h5>")), value = NULL))),
                                      bsTooltip(id = "rna_tf_vis_label_help",
                                                title = "TFs to label, separated by comma."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    # options
                                    shiny::column(
                                      width = 12,
                                      column(4,h5(checkboxInput("rna_tf_load_data", tags$b("Load Example Data"), TRUE), id = "example_rna_tf_load_button")),
                                      column(4,h5(downloadButton('rna_tf_down_data', tags$b('Download Example Data'), href = "https://showteeth.tech/data/holoReg_example.zip"),id = "example_rna_tf_down_button")),
                                      column(12,actionButton("rna_tf_run", tags$b("Run",id = "rna_tf_run_button"), icon = shiny::icon("paper-plane")))
                                    ))
                                ),
                                shinydashboard::box(
                                  title = "Options (advanced)",status = "success",solidHeader = TRUE,collapsible = TRUE,width = NULL,collapsed = TRUE,
                                  shiny::fluidRow(
                                    # options
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(selectInput(inputId = "rna_tf_library", label=HTML(paste0("<h5><b>Library (ChEA3):</b>",add_help("rna_tf_library_help"),"</h5>")), choices=c("meanRank", "topRank", "GTEx", "ReMap", "Enrichr", "ENCODE", "ARCHS4", "Literature"), selected = "meanRank"))),
                                      bsTooltip(id = "rna_tf_library_help",
                                                title = "The output library type, chosen from meanRank, topRank, GTEx, ReMap, Enrichr, ENCODE, ARCHS4, Literature. Used when Method is ChEA3."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "rna_tf_filter", label=HTML(paste0("<h5><b>Filter threshold:</b>",add_help("rna_tf_filter_help"),"</h5>")),min = 0, value = 0, step = 0.1))),
                                      bsTooltip(id = "rna_tf_filter_help",
                                                title = "The threshold used to filter the results. When Method is ChEA3, filter on Score column. When Method is BART2, filter on pvalue column. When Method is TFEA.ChIP, filter on pVal column."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "rna_tf_vis_alpha", label=HTML(paste0("<h5><b>Point opacity (plot):</b>",add_help("rna_tf_vis_alpha_help"),"</h5>")),min = 0, max = 1, value = 0.6, step = 0.1))),
                                      bsTooltip(id = "rna_tf_vis_alpha_help",
                                                title = "The opacity of the point for visualization."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(textInput(inputId = "rna_tf_vis_color", label = HTML(paste0("<h5><b>Highlight color (plot):</b>",add_help("rna_tf_vis_color_help"),"</h5>")), value = "red"))),
                                      bsTooltip(id = "rna_tf_vis_color_help",
                                                title = "Point color for labeled TFs."
                                                ,placement = "top", trigger = "hover")
                                    ))
                                ),
                                shinydashboard::box(
                                  title = "Options (adjust plot)",status = "warning",solidHeader = TRUE,collapsible = TRUE,width = NULL,collapsed = TRUE,
                                  shiny::fluidRow(
                                    # Options
                                    shiny::column(
                                      width = 12,
                                      column(6,h5(sliderInput(inputId="rna_tf_vis_height",label="Plot height:", min = 100, max = 1000, value = 500,step=50))),
                                      column(6,h5(sliderInput(inputId="rna_tf_vis_width",label="Plot width:", min = 100, max = 1000, value = 500,step=50)))
                                    )
                                  )),
                                shiny::fluidRow(
                                  # TF enrichment results
                                  shiny::column(
                                    width = 12,
                                    shinydashboard::box(
                                      title = p("TF enrichment results",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='rna_tf_table_down',label = "Download table",style="padding: 1px 1px 1px 1px;font-size: 60%; ")), status = "primary", solidHeader = TRUE, collapsible = TRUE, width = NULL,
                                      div(style="overflow-x:auto",DT::dataTableOutput('rna_tf_table')))
                                  )),
                                shiny::fluidRow(
                                  # TF enrichment results
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = "TF enrichment plot (interactive)",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(plotly::plotlyOutput("rna_tf_plot_i", height=500), align = "center"), style = 'display:block;width:100%;overflow-y: scroll;'
                                    )
                                  ),
                                  # TF enrichment plot
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = p("TF enrichment plot",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='rna_tf_plot_down',label = "Download PDF",style="padding: 1px 1px 1px 1px;font-size: 60%; ")),status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(shiny::plotOutput("rna_tf_plot", height=500), align = "center"), style = 'display:block;width:100%;overflow-y: scroll;'
                                    )
                                  ))
        ),
        ############################  * Motif enrichment  ############################
        shinydashboard::tabItem(tabName = "infertfs_rna_motif",
                                shinydashboard::box(
                                  title = "Options",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                  shiny::fluidRow(
                                    # options
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(fileInput("rna_tf_me_gene", HTML(paste0("<h5><b>Gene file (tsv):</b>",add_help("rna_tf_me_gene_help"),"</h5>"))),id = "rna_tf_me_gene_button")),
                                      bsTooltip(id = "rna_tf_me_gene_help",
                                                title = "Specify the file (tab-separated) contains genes (the first column) for motif enrichment analysis, can be differentially expressed genes. The gene ID type should match that of TxDb (e.g. entrez ID for mouse)."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "rna_tf_me_up_dist", label=HTML(paste0("<h5><b style='color:red;'>Up dist:</b>",add_help("rna_tf_me_up_dist_help"),"</h5>")),min = 0, value = 3000, step = 1))),
                                      bsTooltip(id = "rna_tf_me_up_dist_help",
                                                title = "The upstream distance from the TSS, used to extract promoter."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "rna_tf_me_down_dist", label=HTML(paste0("<h5><b style='color:red;'>Down dist:</b>",add_help("rna_tf_me_down_dist_help"),"</h5>")),min = 0, value = 3000, step = 1))),
                                      bsTooltip(id = "rna_tf_me_down_dist_help",
                                                title = "The downstream distance from the TSS, used to extract promoter."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "rna_tf_me_method", label = HTML(paste0("<h5><b>Method:</b>",add_help("rna_tf_me_method_help"),"</h5>")), choices= c("HOMER", "MEMEChIP"), selected = "HOMER"))),
                                      bsTooltip(id = "rna_tf_me_method_help",
                                                title = "Method used to perform motif enrichment, chosen from HOMER and MEMEChIP."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(textInput(inputId = "rna_tf_me_other_paras", label = HTML(paste0("<h5><b>Parameters:</b>",add_help("rna_tf_me_other_paras_help"),"</h5>")), value = "-len 8,10,12 -size -100,50 -S 25"))),
                                      bsTooltip(id = "rna_tf_me_other_paras_help",
                                                title = "Other parameters to pass to findMotifsGenome.pl, eg: -len 8,10,12 -size -100,50 -S 25."
                                                ,placement = "top", trigger = "hover"),
                                      conditionalPanel(
                                        condition = "input.rna_tf_me_method == 'HOMER'",
                                        column(3,h5(selectInput(inputId = "rna_tf_me_genome", label=HTML(paste0("<h5><b>Genome:</b>",add_help("rna_tf_me_genome_help"),"</h5>")), choices=c("hg38", "mm10", "custom"), selected = "mm10"))),
                                        bsTooltip(id = "rna_tf_me_genome_help",
                                                  title = "The genome used to find motifs, chosen from hg38, mm10."
                                                  ,placement = "top", trigger = "hover"),
                                        conditionalPanel(
                                          condition = "input.rna_tf_me_genome == 'custom'",
                                          column(3,h5(fileInput("rna_tf_me_genome_file", label = HTML(paste0("<h5><b>Genome file (fasta):</b>",add_help("rna_tf_me_genome_file_help"),"</h5>"))),id = "rna_tf_me_genome_file_button")),
                                          bsTooltip(id = "rna_tf_me_genome_file_help",
                                                    title = "The genome file used to perform motif enrichment."
                                                    ,placement = "top", trigger = "hover")

                                        )
                                      ),
                                      conditionalPanel(
                                        condition = "input.rna_tf_me_method == 'MEMEChIP'",
                                        column(3,h5(fileInput("rna_tf_me_genome_file2", label = HTML(paste0("<h5><b>Genome file (fasta):</b>",add_help("rna_tf_me_genome_file_help2"),"</h5>"))),id = "rna_tf_me_genome_file_button2")),
                                        bsTooltip(id = "rna_tf_me_genome_file_help2",
                                                  title = "The genome file used to perform motif enrichment."
                                                  ,placement = "top", trigger = "hover"),
                                        column(3,h5(fileInput("rna_tf_me_motif_db", label = HTML(paste0("<h5><b>Motif DB (meme):</b>",add_help("rna_tf_me_motif_db_help"),"</h5>"))),id = "rna_tf_me_motif_db_button")),
                                        bsTooltip(id = "rna_tf_me_motif_db_help",
                                                  title = "File contains known motifs in meme format."
                                                  ,placement = "top", trigger = "hover")
                                      )
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(4,h5(checkboxInput("rna_tf_me_load_data", tags$b("Load Example Data"), TRUE), id = "example_rna_tf_me_load_button")),
                                      column(4,h5(downloadButton('rna_tf_me_down_data', tags$b('Download Example Data'), href = "https://showteeth.tech/data/holoReg_example.zip"),id = "example_rna_tf_me_down_button")),
                                      column(12,h5(actionButton("rna_tf_me_run", tags$b("Run",id = "rna_tf_me_run_button"), icon = shiny::icon("paper-plane"))))
                                    ))
                                ),
                                shiny::fluidRow(
                                  shiny::column(
                                    width = 12,
                                    shinydashboard::box(
                                      title = p("Enriched motifs", HTML('&nbsp;'), HTML('&nbsp;'),downloadButton(outputId='rna_tf_me_enriched_down',label = "Download TAR",style="padding: 1px 1px 1px 1px;font-size: 60%; ")), status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(style="overflow-x:auto",DT::dataTableOutput('rna_tf_me_enriched_table')))
                                  )
                                )
        ),

        ############################  Infer targets (RNA-seq)  ############################
        ############################  * infer  ############################
        shinydashboard::tabItem(tabName = "infertargets_rna_infer",
                                shinydashboard::box(
                                  title = "Options",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                  shiny::fluidRow(
                                    # options
                                    shiny::column(
                                      width = 12,
                                      column(4,h5(fileInput("rna_tg_gene", HTML(paste0("<h5><b>Gene file (tsv):</b>",add_help("rna_tg_gene_help"),"</h5>"))),id = "rna_tg_gene_button")),
                                      bsTooltip(id = "rna_tg_gene_help",
                                                title = "Specify the file (tab-separated) contains genes (the first column) for target inference. The gene ID type should match that of TxDb (e.g. entrez ID for mouse TxDb.Mmusculus.UCSC.mm10.knownGene)."
                                                ,placement = "top", trigger = "hover"),
                                      column(4,h5(selectInput(inputId = "rna_tg_motif_source", label = HTML(paste0("<h5><b>Motif source:</b>",add_help("rna_tg_motif_source_help"),"</h5>")), choices= c("JASPAR", "human_pwms_v1", "mouse_pwms_v1", "human_pwms_v2", "mouse_pwms_v2", "homer_pwms", "encode_pwms"), selected = "homer_pwms"))),
                                      bsTooltip(id = "rna_tg_motif_source_help",
                                                title = "The source of motifs, chosen from chromVARmotifs (human_pwms_v1, mouse_pwms_v1, human_pwms_v2, mouse_pwms_v2, homer_pwms, encode_pwms) and JASPAR."
                                                ,placement = "top", trigger = "hover"),
                                      conditionalPanel(
                                        condition = "input.rna_tg_motif_source == 'JASPAR'",
                                        column(4,h5(textInput(inputId = "rna_tg_motif_id", label = HTML(paste0("<h5><b style='color:red;'>Motif ID:</b>",add_help("rna_tg_motif_id_help"),"</h5>")), placeholder = "MA0002.1"))),
                                        bsTooltip(id = "rna_tg_motif_id_help",
                                                  title = "The motif ID in JASPAR."
                                                  ,placement = "top", trigger = "hover")
                                      ),
                                      conditionalPanel(
                                        condition = "input.rna_tg_motif_source != 'JASPAR'",
                                        column(4,h5(textInput(inputId = "rna_tg_motif_regex", label = HTML(paste0("<h5><b style='color:red;'>Motif regex:</b>",add_help("rna_tg_motif_regex_help"),"</h5>")), placeholder = "runx"))),
                                        bsTooltip(id = "rna_tg_motif_regex_help",
                                                  title = "The regex to extract motifs (case-insensitive)."
                                                  ,placement = "top", trigger = "hover"),
                                      )
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(4,h5(numericInput(inputId = "rna_tg_up_dist", label=HTML(paste0("<h5><b style='color:red;'>Up dist:</b>",add_help("rna_tg_up_dist_help"),"</h5>")),min = 0, value = 3000, step = 1))),
                                      bsTooltip(id = "rna_tg_up_dist_help",
                                                title = "The upstream distance from the TSS, used to extract promoter."
                                                ,placement = "top", trigger = "hover"),
                                      column(4,h5(numericInput(inputId = "rna_tg_down_dist", label=HTML(paste0("<h5><b style='color:red;'>Down dist:</b>",add_help("rna_tg_down_dist_help"),"</h5>")),min = 0, value = 3000, step = 1))),
                                      bsTooltip(id = "rna_tg_down_dist_help",
                                                title = "The downstream distance from the TSS, used to extract promoter."
                                                ,placement = "top", trigger = "hover"),
                                      column(4,h5(numericInput(inputId = "rna_tg_pvalue", label=HTML(paste0("<h5><b>Pvalue threshold:</b>",add_help("rna_tg_pvalue_help"),"</h5>")),min = 0, value = 5e-05, step = 1e-05))),
                                      bsTooltip(id = "rna_tg_pvalue_help",
                                                title = "The p-value threshold."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(4,h5(checkboxInput("rna_tg_load_data", tags$b("Load Example Data"), TRUE), id = "example_rna_tg_load_button")),
                                      column(4,h5(downloadButton('rna_tg_down_data', tags$b('Download Example Data'), href = "https://showteeth.tech/data/holoReg_example.zip"),id = "example_rna_tg_down_button")),
                                      column(12,h5(actionButton("rna_tg_run", tags$b("Run",id = "rna_tg_run_button"), icon = shiny::icon("paper-plane"))))
                                    ))
                                ),
                                shiny::fluidRow(
                                  shiny::column(
                                    width = 12,
                                    shinydashboard::box(
                                      title = p("Possible targets", HTML('&nbsp;'), HTML('&nbsp;'),downloadButton(outputId='rna_tg_table_down',label = "Download table",style="padding: 1px 1px 1px 1px;font-size: 60%; ")), status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(style="overflow-x:auto",DT::dataTableOutput('rna_tg_table')))
                                  )
                                )
        ),
        ############################  * FEA  ############################
        shinydashboard::tabItem(tabName = "infertargets_rna_fea",
                                shinydashboard::box(
                                  title = "Options",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      conditionalPanel(
                                        condition = "input.rna_tg_motif_source != 'JASPAR'",
                                        column(4,h5(selectInput(inputId = "rna_tg_go_motif", label=HTML(paste0("<h5><b style='color:red;'>Motif for GO:</b>",add_help("rna_tg_go_motif_help"),"</h5>")), choices=NULL))),
                                        bsTooltip(id = "rna_tg_go_motif_help",
                                                  title = "Perform GO enrichment analysis on targets of a given motif."
                                                  ,placement = "top", trigger = "hover"),
                                      ),
                                      column(4,h5(selectInput(inputId = "rna_tg_go_gene_type", label=HTML(paste0("<h5><b style='color:red;'>Gene type:</b>",add_help("rna_tg_go_gene_type_help"),"</h5>")), choices=NULL))),
                                      bsTooltip(id = "rna_tg_go_gene_type_help",
                                                title = "Gene name type of gene_id column in 'Possible targets' table."
                                                ,placement = "top", trigger = "hover"),
                                      column(4,h5(selectInput(inputId = "rna_tg_go_type", label=HTML(paste0("<h5><b>GO type:</b>",add_help("rna_tg_go_type_help"),"</h5>")), choices=c("BP","MF","CC","ALL"), selected = "BP"))),
                                      bsTooltip(id = "rna_tg_go_type_help",
                                                title = "The GO type to perform, chosen from BP (Biological Processes), MF (Molecular Functions), CC (Cellular Components), ALL (all above types)."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(12,h5(actionButton("rna_tg_fea_run", tags$b("Run",id = "rna_tg_fea_run_button"), icon = shiny::icon("paper-plane"))))
                                    ))
                                ),
                                shinydashboard::box(
                                  title = "Options (advanced)",status = "success",solidHeader = TRUE,collapsible = TRUE,width = NULL,collapsed = TRUE,
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(numericInput(inputId = "rna_tg_go_enrich_pvalue", label=HTML(paste0("<h5><b>Pvalue threshold:</b>",add_help("rna_tg_go_enrich_pvalue_help"),"</h5>")),min = 0, value = 0.05, step = 0.01))),
                                      bsTooltip(id = "rna_tg_go_enrich_pvalue_help",
                                                title = "P-value threshold of GO analysis."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "rna_tg_go_padj_method", label=HTML(paste0("<h5><b>Padj method:</b>",add_help("rna_tg_go_padj_method_help"),"</h5>")), choices=c("BH", "holm", "hochberg", "hommel", "bonferroni", "BY", "fdr", "none"), selected = "BH"))),
                                      bsTooltip(id = "rna_tg_go_padj_method_help",
                                                title = "Method used to adjust p-value, chosen from BH, holm, hochberg, hommel, bonferroni, BY, fdr, none."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "rna_tg_go_enrich_qvalue", label=HTML(paste0("<h5><b>Qvalue threshold:</b>",add_help("rna_tg_go_enrich_qvalue_help"),"</h5>")),min = 0, value = 0.05, step = 0.01))),
                                      bsTooltip(id = "rna_tg_go_enrich_qvalue_help",
                                                title = "Qvalue threshold of GO analysis."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "rna_tg_go_show_term", label=HTML(paste0("<h5><b>Show term:</b>",add_help("rna_tg_go_show_term_help"),"</h5>")),min = 0, value = 15, step = 1))),
                                      bsTooltip(id = "rna_tg_go_show_term_help",
                                                title = "The number of GO terms to show."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(numericInput(inputId = "rna_tg_go_term_width", label=HTML(paste0("<h5><b>Term width:</b>",add_help("rna_tg_go_term_width_help"),"</h5>")),min = 0, value = 50, step = 1))),
                                      bsTooltip(id = "rna_tg_go_term_width_help",
                                                title = "The width of shown GO terms."
                                                ,placement = "top", trigger = "hover")
                                    ))
                                ),
                                shinydashboard::box(
                                  title = "Options (adjust plot)",status = "warning",solidHeader = TRUE,collapsible = TRUE,width = NULL,collapsed = TRUE,
                                  shiny::fluidRow(
                                    # Options
                                    shiny::column(
                                      width = 12,
                                      column(6,h5(sliderInput(inputId="rna_tg_go_plot_height",label="Plot height:", min = 100, max = 2000, value = 500,step=50))),
                                      column(6,h5(sliderInput(inputId="rna_tg_go_plot_width",label="Plot width:", min = 100, max = 2000, value = 700,step=50)))
                                    )
                                  )),
                                shiny::fluidRow(
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = p("GO enrichment results",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='rna_tg_go_table_down',label = "Download table",style="padding: 1px 1px 1px 1px;font-size: 60%; ")),status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(style="overflow-x:auto",DT::dataTableOutput('rna_tg_go_table'))
                                    )),
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = p("GO enrichment plot", HTML('&nbsp;'), HTML('&nbsp;'),downloadButton(outputId='rna_tg_go_plot_down',label = "Download PDF",style="padding: 1px 1px 1px 1px;font-size: 60%; ")),status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(shiny::plotOutput("rna_tg_go_plot", height=500), align = "center"), style = 'display:block;width:100%;overflow-y: scroll;'
                                    ))
                                )
        ),

        ############################  Infer GRN (RNA-seq)  ############################
        ############################  * Preprocessing  ############################
        shinydashboard::tabItem(tabName = "infergrn_rna_pp",
                                shinydashboard::box(
                                  title = "Options",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                  shiny::fluidRow(
                                    # options
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(fileInput("rna_grn_cnt", HTML(paste0("<h5><b>Count matrix file (tsv):</b>",add_help("rna_grn_cnt_help"),"</h5>"))),id = "rna_grn_cnt_button")),
                                      bsTooltip(id = "rna_grn_cnt_help",
                                                title = "Tab-separated count matrix file, row names are genes, column names are samples. Should smaller than 100GB."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(fileInput("rna_grn_meta", HTML(paste0("<h5><b>Sample metadata file (tsv):</b>",add_help("rna_grn_meta_help"),"</h5>"))),id = "rna_grn_meta_button")),
                                      bsTooltip(id = "rna_grn_meta_help",
                                                title = "Tab-separated sample metadata file, row names are samples, column name is sample condition. Should smaller than 100GB."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "rna_grn_group_key", label = HTML(paste0("<h5><b>Group key:</b>",add_help("rna_grn_group_key_help"),"</h5>")), choices= NULL), id = "rna_grn_group_key_button")),
                                      bsTooltip(id = "rna_grn_group_key_help",
                                                title = "Column in input sample metadata file indicates sample condition."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "rna_grn_cnt_type", label = HTML(paste0("<h5><b>Count type:</b>",add_help("rna_grn_cnt_type_help"),"</h5>")), choices= c("raw", "normalized"), selected = "raw"), id = "rna_grn_cnt_type_button")),
                                      bsTooltip(id = "rna_grn_cnt_type_help",
                                                title = "The type of count matrix, chosen from raw, normalized. When using normalized count matrix, skip quality control steps, only perform filtering."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  conditionalPanel(condition = "input.rna_grn_cnt_type == 'raw'",
                                                   shiny::fluidRow(
                                                     shiny::column(
                                                       width = 12,
                                                       column(3,h5(selectInput(inputId = "rna_grn_rpca_method", label=HTML(paste0("<h5><b>rPCA method (Outlier):</b>",add_help("rna_grn_rpca_method_help"),"</h5>")), choices=c('PcaGrid', 'PcaHubert', 'none'), selected = "PcaGrid"))),
                                                       bsTooltip(id = "rna_grn_rpca_method_help",
                                                                 title = "Robust PCA method for outlier detection, chosen from PcaGrid, PcaHubert, and none (skip outlier detection)."
                                                                 ,placement = "top", trigger = "hover"),
                                                       column(3,h5(numericInput(inputId = "rna_grn_compute_pc", label=HTML(paste0("<h5><b>PC number (Outlier):</b>",add_help("rna_grn_compute_pc_help"),"</h5>")),min = 0, value = 2, step = 1))),
                                                       bsTooltip(id = "rna_grn_compute_pc_help",
                                                                 title = "Number of principal components to compute when detect outliers (used in Outlier detection)."
                                                                 ,placement = "top", trigger = "hover"),
                                                       column(3,h5(selectInput(inputId = "rna_grn_batch", label = HTML(paste0("<h5><b>Batch key:</b>",add_help("rna_grn_batch_help"),"</h5>")), choices= NULL))),
                                                       bsTooltip(id = "rna_grn_batch_help",
                                                                 title = "Column name to conduct batch correction. If this value is same as Group key, does not perform batch correction."
                                                                 ,placement = "top", trigger = "hover"),
                                                       column(3,h5(selectInput(inputId = "rna_grn_transform_method", label=HTML(paste0("<h5><b>Transformation method:</b>",add_help("rna_grn_transform_method_help"),"</h5>")), choices=c("rlog", "vst", "ntd"), selected = "vst"))),
                                                       bsTooltip(id = "rna_grn_transform_method_help",
                                                                 title = "Data transformation methods, chosen from rlog, vst and ntd."
                                                                 ,placement = "top", trigger = "hover")
                                                     ))
                                  ),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(numericInput(inputId = "rna_grn_gene_count", label=HTML(paste0("<h5><b style='color:red;'>Gene count filter:</b>",add_help("rna_grn_gene_count_help"),"</h5>")),min = 0, value = 10, step = 1))),
                                      bsTooltip(id = "rna_grn_gene_count_help",
                                                title = "Filter genes with total number of counts smaller than this value."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "rna_grn_gene_frac", label=HTML(paste0("<h5><b style='color:red;'>Gene fraction filter:</b>",add_help("rna_grn_gene_frac_help"),"</h5>")),min = 0, max = 1, value = 0.8, step = 0.1))),
                                      bsTooltip(id = "rna_grn_gene_frac_help",
                                                title = "Filter genes expressed in less than this percent of samples."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "rna_grn_gene_var", label=HTML(paste0("<h5><b style='color:red;'>Gene variance filter:</b>",add_help("rna_grn_gene_var_help"),"</h5>")),min = 0, max = 1, value = 0.5, step = 0.1))),
                                      bsTooltip(id = "rna_grn_gene_var_help",
                                                title = "Filter genes with low variance (bottom: Gene variance filter * 100%) across samples."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "rna_grn_sam_frac", label=HTML(paste0("<h5><b style='color:red;'>Sample fraction filter:</b>",add_help("rna_grn_sam_frac_help"),"</h5>")),min = 0, max = 1, value = 0.5, step = 0.1))),
                                      bsTooltip(id = "rna_grn_sam_frac_help",
                                                title = "Filter samples with less than this percent of expressed genes."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(4,h5(checkboxInput("rna_grn_pp_load_data", tags$b("Load Example Data"), TRUE), id = "example_rna_grn_pp_load_button")),
                                      column(4,h5(downloadButton('rna_grn_pp_down_data', tags$b('Download Example Data'), href = "https://showteeth.tech/data/holoReg_example.zip"),id = "example_rna_grn_pp_down_button")),
                                      column(12,actionButton("rna_grn_pp_run", tags$b("Run",id = "rna_grn_pp_run_button"), icon = shiny::icon("paper-plane")))
                                    ))
                                ),
                                conditionalPanel(condition = "input.rna_grn_cnt_type == 'raw'",
                                                 shinydashboard::box(
                                                   title = "Options (adjust plot)",status = "warning",solidHeader = TRUE,collapsible = TRUE,width = NULL,collapsed = TRUE,
                                                   shiny::fluidRow(
                                                     # Options
                                                     shiny::column(
                                                       width = 12,

                                                       column(6,h5(sliderInput(inputId="rna_grn_cpm_plot_height",label="Plot height (CPM):", min = 100, max = 1000, value = 450,step=50))),
                                                       column(6,h5(sliderInput(inputId="rna_grn_cpm_plot_width",label="Plot width (CPM):", min = 100, max = 1000, value = 500,step=50))),
                                                       column(6,h5(sliderInput(inputId="rna_grn_saturation_plot_height",label="Plot height (Saturation):", min = 100, max = 1000, value = 450,step=50))),
                                                       column(6,h5(sliderInput(inputId="rna_grn_saturation_plot_width",label="Plot width (Saturation):", min = 100, max = 1000, value = 500,step=50))),
                                                       column(6,h5(sliderInput(inputId="rna_grn_pca_plot_height",label="Plot height (PCA):", min = 100, max = 1000, value = 500,step=50))),
                                                       column(6,h5(sliderInput(inputId="rna_grn_pca_plot_width",label="Plot width (PCA):", min = 500, max = 2000, value = 1100,step=50))),
                                                       column(6,h5(sliderInput(inputId="rna_grn_clustering_plot_height",label="Plot height (Relationship):", min = 100, max = 1000, value = 500,step=50))),
                                                       column(6,h5(sliderInput(inputId="rna_grn_clustering_plot_width",label="Plot width (Relationship):", min = 500, max = 2000, value = 1100,step=50)))
                                                     )
                                                   )),
                                                 shiny::fluidRow(
                                                   # count QC plot
                                                   shiny::column(
                                                     width = 6,
                                                     shinydashboard::box(
                                                       title = p("Count QC-CPM",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='rna_grn_cpm_down',label = "Download PDF",style="padding: 1px 1px 1px 1px;font-size: 60%; ")),status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                                       div(shiny::plotOutput("rna_grn_cpm", height=500), align = "center"), style = 'display:block;width:100%;overflow-y: scroll;'
                                                     )
                                                   ),
                                                   shiny::column(
                                                     width = 6,
                                                     shinydashboard::box(
                                                       title = p("Count QC-Saturation",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='rna_grn_saturation_down',label = "Download PDF",style="padding: 1px 1px 1px 1px;font-size: 60%; ")),status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                                       div(shiny::plotOutput("rna_grn_saturation", height=500), align = "center"), style = 'display:block;width:100%;overflow-y: scroll;'
                                                     )
                                                   ),
                                                   # sample relationship plot
                                                   shiny::column(
                                                     width = 12,
                                                     shinydashboard::box(
                                                       title = p("Sample relationship",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='rna_grn_clustering_down',label = "Download PDF",style="padding: 1px 1px 1px 1px;font-size: 60%; ")),status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                                       div(shiny::plotOutput("rna_grn_clustering", height=500), align = "center"), style = 'display:block;width:100%;overflow-y: scroll;'
                                                     )
                                                   ),
                                                   # sample PCA plot
                                                   shiny::column(
                                                     width = 12,
                                                     shinydashboard::box(
                                                       title = p("Sample PCA",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='rna_grn_pca_down',label = "Download PDF",style="padding: 1px 1px 1px 1px;font-size: 60%; ")), status = "primary", solidHeader = TRUE, collapsible = TRUE, width = NULL,
                                                       div(shiny::plotOutput("rna_grn_pca", height=500), align = "center"), style = 'display:block;width:100%;overflow-y: scroll;'
                                                     )
                                                   )
                                                 ),
                                                 shiny::fluidRow(
                                                   shiny::column(
                                                     width = 12,
                                                     shinydashboard::box(
                                                       title = p("Transformed count matrix (filtered)",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='rna_grn_trans_table_down',label = "Download table",style="padding: 1px 1px 1px 1px;font-size: 60%; ")),status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                                       div(style="overflow-x:auto",DT::dataTableOutput('rna_grn_trans_table'))
                                                     ))
                                                 )

                                ),
                                conditionalPanel(condition = "input.rna_grn_cnt_type == 'normalized'",
                                                 shiny::fluidRow(
                                                   shiny::column(
                                                     width = 12,
                                                     shinydashboard::box(
                                                       title = p("Normalized count matrix (filtered)",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='rna_grn_norm_table_down',label = "Download table",style="padding: 1px 1px 1px 1px;font-size: 60%; ")),status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                                       div(style="overflow-x:auto",DT::dataTableOutput('rna_grn_norm_table'))
                                                     ))
                                                 )
                                )
        ),

        ############################  * GENIE3/ARACNe-AP/ARACNe  ############################
        ############################  ** infer  ############################
        shinydashboard::tabItem(tabName = "infergrn_rna_genie_infer",
                                shinydashboard::box(
                                  title = "Options",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                  shiny::fluidRow(
                                    # options
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(fileInput("rna_grn_infer_tf", HTML(paste0("<h5><b>TF file (tsv):</b>",add_help("rna_grn_infer_tf_help"),"</h5>"))),id = "rna_grn_infer_tf_button")),
                                      bsTooltip(id = "rna_grn_infer_tf_help",
                                                title = "Specify the file (tab-separated) contains TFs (the first column) for GRN inference. The gene ID type should match that of provided count matrix in Proprecessing."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "rna_grn_infer_method", label = HTML(paste0("<h5><b>Method:</b>",add_help("rna_grn_infer_method_help"),"</h5>")), choices= c("GENIE3", "ARACNe-AP", "ARACNe"), selected = "GENIE3"))),
                                      bsTooltip(id = "rna_grn_infer_method_help",
                                                title = "The source of motifs, chosen from GENIE3, ARACNe-AP, and ARACNe."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "rna_grn_infer_thread", label=HTML(paste0("<h5><b>Threads:</b>",add_help("rna_grn_infer_thread_help"),"</h5>")),min = 1, value = 4, step = 1))),
                                      bsTooltip(id = "rna_grn_infer_thread_help",
                                                title = "Number of threads used."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "rna_grn_infer_top", label=HTML(paste0("<h5><b>Select top:</b>",add_help("rna_grn_infer_top_help"),"</h5>")),min = 0, value = 0, step = 1))),
                                      bsTooltip(id = "rna_grn_infer_top_help",
                                                title = "If this value (N) > 1, select top N interactions. If 0 < N < 1, select N% interactions. 0 means no filtering."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(numericInput(inputId = "rna_grn_infer_threshold", label=HTML(paste0("<h5><b>Select threshold:</b>",add_help("rna_grn_infer_threshold_help"),"</h5>")),min = 0, value = 0, step = 0.1))),
                                      bsTooltip(id = "rna_grn_infer_threshold_help",
                                                title = "The threshold used to select interactions. 0 means no filtering."
                                                ,placement = "top", trigger = "hover"),
                                      conditionalPanel(
                                        condition = "input.rna_grn_infer_method == 'ARACNe'",
                                        column(3,h5(numericInput(inputId = "rna_grn_infer_eps", label=HTML(paste0("<h5><b>eps:</b>",add_help("rna_grn_infer_eps_help"),"</h5>")),min = 0, value = 0, step = 0.01))),
                                        bsTooltip(id = "rna_grn_infer_eps_help",
                                                  title = "Numeric value indicating the threshold used when removing an edge in triplet. "
                                                  ,placement = "top", trigger = "hover")
                                      ),
                                      conditionalPanel(
                                        condition = "input.rna_grn_infer_method == 'ARACNe-AP'",
                                        column(3,h5(textInput(inputId = "rna_grn_infer_mipvalue", label = HTML(paste0("<h5><b>MI pvalue:</b>",add_help("rna_grn_infer_mipvalue_help"),"</h5>")), value = "1E-8"))),
                                        bsTooltip(id = "rna_grn_infer_mipvalue_help",
                                                  title = "The p-value threshold for the MI to be significant."
                                                  ,placement = "top", trigger = "hover"),
                                        column(3,h5(numericInput(inputId = "rna_grn_infer_bootstrap", label=HTML(paste0("<h5><b>Bootstrap number:</b>",add_help("rna_grn_infer_bootstrap_help"),"</h5>")),min = 0, value = 100, step = 1))),
                                        bsTooltip(id = "rna_grn_infer_bootstrap_help",
                                                  title = "The number of reproducible bootstraps."
                                                  ,placement = "top", trigger = "hover"),
                                        column(3,h5(textInput(inputId = "rna_grn_infer_consolidate_pvalue", label = HTML(paste0("<h5><b>Consolidate pvalue:</b>",add_help("rna_grn_infer_consolidate_pvalue_help"),"</h5>")), value = "0.05"))),
                                        bsTooltip(id = "rna_grn_infer_consolidate_pvalue_help",
                                                  title = "The p-value threshold for the Poisson test of edge significance in multi-bootstrap mode."
                                                  ,placement = "top", trigger = "hover")
                                      )
                                    )),
                                  conditionalPanel(
                                    condition = "input.rna_grn_infer_method == 'ARACNe-AP'",
                                    shiny::fluidRow(
                                      shiny::column(
                                        width = 12,
                                        column(3,h5(selectInput(inputId = "rna_grn_infer_consolidate_correction", label = HTML(paste0("<h5><b>Consolidate correction:</b>",add_help("rna_grn_infer_consolidate_correction_help"),"</h5>")), choices= c("true", "false"), selected = "true"))),
                                        bsTooltip(id = "rna_grn_infer_consolidate_correction_help",
                                                  title = "Whether to perform Bonferroni correction when consolidating bootstraps."
                                                  ,placement = "top", trigger = "hover")
                                      ))
                                  ),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(4,h5(checkboxInput("rna_grn_infer_load_data", tags$b("Load Example Data"), TRUE), id = "example_rna_grn_infer_load_button")),
                                      column(4,h5(downloadButton('rna_grn_infer_down_data', tags$b('Download Example Data'), href = "https://showteeth.tech/data/holoReg_example.zip"),id = "example_rna_grn_infer_down_button")),
                                      column(12,h5(actionButton("rna_grn_infer_run", tags$b("Run",id = "rna_grn_infer_run_button"), icon = shiny::icon("paper-plane"))))
                                    ))
                                ),
                                shiny::fluidRow(
                                  shiny::column(
                                    width = 12,
                                    shinydashboard::box(
                                      title = p("TF-target pairs", HTML('&nbsp;'), HTML('&nbsp;'),downloadButton(outputId='rna_grn_infer_table_down',label = "Download table",style="padding: 1px 1px 1px 1px;font-size: 60%; ")), status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(style="overflow-x:auto",DT::dataTableOutput('rna_grn_infer_table')))
                                  )
                                )
        ),
        ############################  ** TF-target network  ############################
        shinydashboard::tabItem(tabName = "infergrn_rna_genie_viz",
                                shinydashboard::box(
                                  title = "Options",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(textInput(inputId = "rna_grn_infer_viz_subset", label = HTML(paste0("<h5><b>Subset genes:</b>",add_help("rna_grn_infer_viz_subset_help"),"</h5>")), placeholder = "E2F1,MYBL2,FOXM1,ZNF367"))),
                                      bsTooltip(id = "rna_grn_infer_viz_subset_help",
                                                title = "Genes (TFs or targets) used to extract a subset of the network (A-B, C-D, B-C, setting subset.genes = 'B' can get A-B and B-C), separated by comma."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "rna_grn_infer_viz_threshold", label=HTML(paste0("<h5><b>Weight threshold:</b>",add_help("rna_grn_infer_viz_threshold_help"),"</h5>")),min = 0, value = 0.015, step = 0.1))),
                                      bsTooltip(id = "rna_grn_infer_viz_threshold_help",
                                                title = "The weight/MI threshold used to filter the links. 0 means no filtering."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(textInput(inputId = "rna_grn_infer_viz_label", label = HTML(paste0("<h5><b>Label genes:</b>",add_help("rna_grn_infer_viz_label_help"),"</h5>")), placeholder = "E2F1,MYBL2,FOXM1,ZNF367"))),
                                      bsTooltip(id = "rna_grn_infer_viz_label_help",
                                                title = "Genes (TFs or targets) to label, separated by comma."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "rna_grn_infer_viz_layout", label=HTML(paste0("<h5><b>Layout:</b>",add_help("rna_grn_infer_viz_layout_help"),"</h5>")), choices=c("igraph::layout_randomly", "igraph::layout_in_circle", "igraph::layout_on_sphere", "igraph::layout_with_drl", "igraph::layout_with_fr", "igraph::layout_with_kk", "igraph::layout_with_lgl", "igraph::layout_as_tree", "igraph::layout_nicely"), selected = "igraph::layout_with_fr"))),
                                      bsTooltip(id = "rna_grn_infer_viz_layout_help",
                                                title = "The network layout."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(12,h5(actionButton("rna_grn_infer_viz_run", tags$b("Run",id = "rna_grn_infer_viz_run_button"), icon = shiny::icon("paper-plane"))))
                                    )),
                                ),
                                shinydashboard::box(
                                  title = "Options (advanced)",status = "success",solidHeader = TRUE,collapsible = TRUE,width = NULL, collapsed = TRUE,
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(numericInput(inputId = "rna_grn_infer_viz_ew", label=HTML(paste0("<h5><b>Edge width:</b>",add_help("rna_grn_infer_viz_ew_help"),"</h5>")),min = 0, value = 0.6, step = 0.1))),
                                      bsTooltip(id = "rna_grn_infer_viz_ew_help",
                                                title = "The width of the edge."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(textInput(inputId = "rna_grn_infer_viz_ec", label = HTML(paste0("<h5><b>Edge color:</b>",add_help("rna_grn_infer_viz_ec_help"),"</h5>")), value = "black"))),
                                      bsTooltip(id = "rna_grn_infer_viz_ec_help",
                                                title = "The color of the edge."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "rna_grn_infer_viz_ea", label=HTML(paste0("<h5><b>Edge opacity:</b>",add_help("rna_grn_infer_viz_ea_help"),"</h5>")),min = 0, max = 1, value = 0.8, step = 0.1))),
                                      bsTooltip(id = "rna_grn_infer_viz_ea_help",
                                                title = "The opacity of the eage."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(textInput(inputId = "rna_grn_infer_viz_nc", label = HTML(paste0("<h5><b>Node color:</b>",add_help("rna_grn_infer_viz_nc_help"),"</h5>")), value = "red,blue"))),
                                      bsTooltip(id = "rna_grn_infer_viz_nc_help",
                                                title = "The color vector for TFs and targets, separated by comma."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(textInput(inputId = "rna_grn_infer_viz_ns", label = HTML(paste0("<h5><b>Node size:</b>",add_help("rna_grn_infer_viz_ns_help"),"</h5>")), value = "5,4"))),
                                      bsTooltip(id = "rna_grn_infer_viz_ns_help",
                                                title = "The size vector for TFs and targets, separated by comma."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "rna_grn_infer_viz_na", label=HTML(paste0("<h5><b>Node opacity:</b>",add_help("rna_grn_infer_viz_na_help"),"</h5>")),min = 0, max = 1, value = 1, step = 0.1))),
                                      bsTooltip(id = "rna_grn_infer_viz_na_help",
                                                title = "The opacity of the node."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "rna_grn_infer_viz_nls", label=HTML(paste0("<h5><b>Node label size:</b>",add_help("rna_grn_infer_viz_nls_help"),"</h5>")),min = 0, value = 2.5, step = 0.5))),
                                      bsTooltip(id = "rna_grn_infer_viz_nls_help",
                                                title = "The size of the node label."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(textInput(inputId = "rna_grn_infer_viz_nlc", label = HTML(paste0("<h5><b>Node label color:</b>",add_help("rna_grn_infer_viz_nlc_help"),"</h5>")), value = "navy"))),
                                      bsTooltip(id = "rna_grn_infer_viz_nlc_help",
                                                title = "The color of the node label."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(numericInput(inputId = "rna_grn_infer_viz_nll", label=HTML(paste0("<h5><b>Node label length:</b>",add_help("rna_grn_infer_viz_nll_help"),"</h5>")),min = 0, value = 0.5, step = 0.1))),
                                      bsTooltip(id = "rna_grn_infer_viz_nll_help",
                                                title = "The line length of the node label."
                                                ,placement = "top", trigger = "hover")
                                    ))
                                ),
                                shinydashboard::box(
                                  title = "Options (adjust plot)",status = "warning",solidHeader = TRUE,collapsible = TRUE,width = NULL,collapsed = TRUE,
                                  shiny::fluidRow(
                                    # Options
                                    shiny::column(
                                      width = 12,
                                      column(6,h5(sliderInput(inputId="rna_grn_infer_viz_height",label="Plot height:", min = 100, max = 1000, value = 500,step=50))),
                                      column(6,h5(sliderInput(inputId="rna_grn_infer_viz_width",label="Plot width:", min = 100, max = 1000, value = 500,step=50)))
                                    )
                                  )),
                                shiny::fluidRow(
                                  shiny::column(
                                    width = 12,
                                    shinydashboard::box(
                                      title = p("TF-target network",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='rna_grn_infer_viz_plot_down',label = "Download PDF",style="padding: 1px 1px 1px 1px;font-size: 60%; ")),status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(shiny::plotOutput("rna_grn_infer_viz_plot", height=500), align = "center"), style = 'display:block;width:100%;overflow-y: scroll;'
                                    )
                                  )
                                )
        ),
        ############################  * WGCNA  ############################
        ############################  ** infer  ############################
        shinydashboard::tabItem(tabName = "infergrn_rna_wgcna_infer",
                                shinydashboard::box(
                                  title = "Options",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(selectInput(inputId = "wgcna_trait_col", label=HTML(paste0("<h5><b>Trait column:</b>",add_help("wgcna_trait_col_help"),"</h5>")), choices=NULL, multiple = TRUE))),
                                      bsTooltip(id = "wgcna_trait_col_help",
                                                title = "Column in Sample metadata file (Preprocessing) to generate 0-1 trait matrix. Multiple selections allowed."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "wgcna_soft_threshold", label=HTML(paste0("<h5><b>Soft threshold:</b>",add_help("wgcna_soft_threshold_help"),"</h5>")),min = 0, value = 0, step = 1))),
                                      bsTooltip(id = "wgcna_soft_threshold_help",
                                                title = "Soft-thresholding power used for network construction. 0 means automatic selection."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(textInput(inputId = "wgcna_power_vec", label = HTML(paste0("<h5><b>Power vector:</b>",add_help("wgcna_power_vec_help"),"</h5>")), value = "c(c(1:10), seq(from = 12, to=20, by=2))"))),
                                      bsTooltip(id = "wgcna_power_vec_help",
                                                title = "Vector of soft-thresholding powers for which the scale free topology fit indices are to be calculated. Used when Soft threshold is 0."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "wgcna_rsquared", label=HTML(paste0("<h5><b>Rsquared threshold:</b>",add_help("wgcna_rsquared_help"),"</h5>")),min = 0, max = 1, value = 0.85, step = 0.05))),
                                      bsTooltip(id = "wgcna_rsquared_help",
                                                title = "Desired minimum scale free topology fitting index R^2. Used when Soft threshold is 0."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(selectInput(inputId = "wgcna_cor_method", label=HTML(paste0("<h5><b style='color:red;'>Cor method:</b>",add_help("wgcna_cor_method_help"),"</h5>")), choices=c("pearson", "bicor"), selected = "pearson"))),
                                      bsTooltip(id = "wgcna_cor_method_help",
                                                title = "Method used to calculate co-expression similarity for correlation networks. Chosen from pearson and bicor."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "wgcna_net_type", label=HTML(paste0("<h5><b style='color:red;'>Network type:</b>",add_help("wgcna_net_type_help"),"</h5>")), choices=c("unsigned", "signed", "signed hybrid"), selected = "unsigned"))),
                                      bsTooltip(id = "wgcna_net_type_help",
                                                title = "Network type, chosen from unsigned, signed, signed hybrid."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(textInput(inputId = "wgcna_other_paras", label = HTML(paste0("<h5><b style='color:red;'>Other parameters:</b>",add_help("wgcna_other_paras_help"),"</h5>")), value = "maxPOutliers= 0.001;minModuleSize = 250;TOMType = 'signed'"))),
                                      bsTooltip(id = "wgcna_other_paras_help",
                                                title = "Other parameters for WGCNA, separated by semicolons."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "wgcna_me_plot_type", label=HTML(paste0("<h5><b>ME plot type:</b>",add_help("wgcna_me_plot_type_help"),"</h5>")), choices=c("boxplot", "violin", "ridge"), selected = "ridge"))),
                                      bsTooltip(id = "wgcna_me_plot_type_help",
                                                title = "The type of module eigengene plot, chosen from boxplot, violin, ridge."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(12,h5(actionButton("wgcna_run", tags$b("Run",id = "wgcna_run_button"), icon = shiny::icon("paper-plane"))))
                                    )),
                                ),
                                shinydashboard::box(
                                  title = "Options (adjust plot)",status = "warning",solidHeader = TRUE,collapsible = TRUE,width = NULL,collapsed = TRUE,
                                  shiny::fluidRow(
                                    # Options
                                    conditionalPanel(
                                      condition = "input.wgcna_soft_threshold == 0",
                                      shiny::column(
                                        width = 12,
                                        column(6,h5(sliderInput(inputId="wgcna_soft_threshold_height",label="Plot height (SoftThreshold):", min = 100, max = 1000, value = 500,step=50))),
                                        column(6,h5(sliderInput(inputId="wgcna_soft_threshold_width",label="Plot width (SoftThreshold):", min = 500, max = 2000, value = 1100,step=50)))
                                      )
                                    ),
                                    shiny::column(
                                      width = 12,
                                      column(6,h5(sliderInput(inputId="wgcna_module_cor_height",label="Plot height (ModuleCor):", min = 100, max = 1000, value = 500,step=50))),
                                      column(6,h5(sliderInput(inputId="wgcna_module_cor_width",label="Plot width (ModuleCor):", min = 100, max = 1000, value = 500,step=50))),
                                      column(6,h5(sliderInput(inputId="wgcna_module_size_height",label="Plot height (ModuleSize):", min = 100, max = 1000, value = 500,step=50))),
                                      column(6,h5(sliderInput(inputId="wgcna_module_size_width",label="Plot width (ModuleSize):", min = 100, max = 1000, value = 500,step=50))),
                                      column(6,h5(sliderInput(inputId="wgcna_module_eigengene_height",label="Plot height (ModuleEigengene):", min = 100, max = 1000, value = 500,step=50))),
                                      column(6,h5(sliderInput(inputId="wgcna_module_eigengene_width",label="Plot width (ModuleEigengene):", min = 100, max = 1000, value = 500,step=50)))
                                    )
                                  )),
                                conditionalPanel(
                                  condition = "input.wgcna_soft_threshold == 0",
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      shinydashboard::box(
                                        title = p("Determination of soft-thresholding power",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='wgcna_soft_threshold_plot_down',label = "Download PDF",style="padding: 1px 1px 1px 1px;font-size: 60%; ")),status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                        div(shiny::plotOutput("wgcna_soft_threshold_plot", height=500), align = "center"), style = 'display:block;width:100%;overflow-y: scroll;'
                                      )
                                    )
                                  )
                                ),
                                shiny::fluidRow(
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = p("Module size", HTML('&nbsp;'), HTML('&nbsp;'),downloadButton(outputId='wgcna_module_size_table_down',label = "Download table",style="padding: 1px 1px 1px 1px;font-size: 60%; ")), status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(style="overflow-x:auto",DT::dataTableOutput('wgcna_module_size_table')))
                                  ),
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = p("Module genes", HTML('&nbsp;'), HTML('&nbsp;'),downloadButton(outputId='wgcna_module_genes_table_down',label = "Download table",style="padding: 1px 1px 1px 1px;font-size: 60%; ")), status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(style="overflow-x:auto",DT::dataTableOutput('wgcna_module_genes_table')))
                                  ),
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = p("Module correlation",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='wgcna_module_cor_plot_down',label = "Download PDF",style="padding: 1px 1px 1px 1px;font-size: 60%; ")),status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(shiny::plotOutput("wgcna_module_cor_plot", height=500), align = "center"), style = 'display:block;width:100%;overflow-y: scroll;'
                                    )
                                  ),
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = p("Module size plot",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='wgcna_module_size_plot_down',label = "Download PDF",style="padding: 1px 1px 1px 1px;font-size: 60%; ")),status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(shiny::plotOutput("wgcna_module_size_plot", height=500), align = "center"), style = 'display:block;width:100%;overflow-y: scroll;'
                                    )
                                  ),
                                  shiny::column(
                                    width = 12,
                                    shinydashboard::box(
                                      title = p("Module eigengene plot",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='wgcna_me_plot_down',label = "Download PDF",style="padding: 1px 1px 1px 1px;font-size: 60%; ")),status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(shiny::plotOutput("wgcna_me_plot", height=500), align = "center"), style = 'display:block;width:100%;overflow-y: scroll;'
                                    )
                                  )
                                )
        ),
        ############################  ** hub genes  ############################
        shinydashboard::tabItem(tabName = "infergrn_rna_wgcna_hub",
                                shinydashboard::box(
                                  title = "Options",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(numericInput(inputId = "wgcna_connect_threshold", label=HTML(paste0("<h5><b>Connectivity threshold:</b>",add_help("wgcna_connect_threshold_help"),"</h5>")),min = 0, value = 0.1, step = 0.1))),
                                      bsTooltip(id = "wgcna_connect_threshold_help",
                                                title = "Connectivity threshold used for hub gene identification. If this value (N) >= 1, select top N genes, descending order according to intramodular connectivity. If 0 < N < 1, select top N fraction, descending order according to intramodular connectivity."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "wgcna_mm_threshold", label=HTML(paste0("<h5><b>MM threshold:</b>",add_help("wgcna_mm_threshold_help"),"</h5>")),min = 0, value = 0.8, step = 0.1))),
                                      bsTooltip(id = "wgcna_mm_threshold_help",
                                                title = "Module membership threshold used for hub gene identification (filter out genes with module membership smaller than this value)."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "wgcna_mm_pvalue_threshold", label=HTML(paste0("<h5><b>MM pvalue threshold:</b>",add_help("wgcna_mm_pvalue_threshold_help"),"</h5>")),min = 0, value = 0.05, step = 0.01))),
                                      bsTooltip(id = "wgcna_mm_pvalue_threshold_help",
                                                title = "The pvalue threshold (module membership) used for hub gene identification (filter out genes with pvalue bigger than this value)."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(12,h5(actionButton("wgcna_hub_run", tags$b("Run",id = "wgcna_hub_run_button"), icon = shiny::icon("paper-plane"))))
                                    )),
                                ),
                                shiny::fluidRow(
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = p("MM & Connectivity & Gene significance", HTML('&nbsp;'), HTML('&nbsp;'),downloadButton(outputId='wgcna_mm_connect_gs_table_down',label = "Download table",style="padding: 1px 1px 1px 1px;font-size: 60%; ")), status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(style="overflow-x:auto",DT::dataTableOutput('wgcna_mm_connect_gs_table')))
                                  ),
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = p("Hub genes", HTML('&nbsp;'), HTML('&nbsp;'),downloadButton(outputId='wgcna_hub_genes_table_down',label = "Download table",style="padding: 1px 1px 1px 1px;font-size: 60%; ")), status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(style="overflow-x:auto",DT::dataTableOutput('wgcna_hub_genes_table')))
                                  )
                                )
        ),
        ############################  ** trait-associated modules  ############################
        shinydashboard::tabItem(tabName = "infergrn_rna_wgcna_tg",
                                shinydashboard::box(
                                  title = "Options (adjust plot)",status = "warning",solidHeader = TRUE,collapsible = TRUE,width = NULL,collapsed = TRUE,
                                  shiny::fluidRow(
                                    # Options
                                    shiny::column(
                                      width = 12,
                                      column(6,h5(sliderInput(inputId="wgcna_module_trait_height",label="Plot height:", min = 100, max = 1000, value = 500,step=50))),
                                      column(6,h5(sliderInput(inputId="wgcna_module_trait_width",label="Plot width:", min = 100, max = 1000, value = 500,step=50)))
                                    )
                                  )),
                                shiny::fluidRow(
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = p("Module-trait PCC", HTML('&nbsp;'), HTML('&nbsp;'),downloadButton(outputId='wgcna_mt_pcc_table_down',label = "Download table",style="padding: 1px 1px 1px 1px;font-size: 60%; ")), status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(style="overflow-x:auto",DT::dataTableOutput('wgcna_mt_pcc_table')))
                                  ),
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = p("Module-trait PCC pvalue", HTML('&nbsp;'), HTML('&nbsp;'),downloadButton(outputId='wgcna_mt_pccp_table_down',label = "Download table",style="padding: 1px 1px 1px 1px;font-size: 60%; ")), status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(style="overflow-x:auto",DT::dataTableOutput('wgcna_mt_pccp_table')))
                                  ),
                                  shiny::column(
                                    width = 12,
                                    shinydashboard::box(
                                      title = p("Module-trait association",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='wgcna_mt_ass_plot_down',label = "Download PDF",style="padding: 1px 1px 1px 1px;font-size: 60%; ")),status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(shiny::plotOutput("wgcna_mt_ass_plot", height=500), align = "center"), style = 'display:block;width:100%;overflow-y: scroll;'
                                    )
                                  )
                                )
        ),
        ############################  ** FEA  ############################
        shinydashboard::tabItem(tabName = "infergrn_rna_wgcna_fea",
                                shinydashboard::box(
                                  title = "Options",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(4,h5(selectInput(inputId = "wgcna_go_module", label=HTML(paste0("<h5><b style='color:red;'>Module:</b>",add_help("wgcna_go_module_help"),"</h5>")), choices=NULL))),
                                      bsTooltip(id = "wgcna_go_module_help",
                                                title = "Perform GO enrichment analysis on a given module."
                                                ,placement = "top", trigger = "hover"),
                                      column(4,h5(selectInput(inputId = "wgcna_go_gene_type", label=HTML(paste0("<h5><b style='color:red;'>Gene type:</b>",add_help("wgcna_go_gene_type_help"),"</h5>")), choices=NULL))),
                                      bsTooltip(id = "wgcna_go_gene_type_help",
                                                title = "Gene name type."
                                                ,placement = "top", trigger = "hover"),
                                      column(4,h5(selectInput(inputId = "wgcna_go_type", label=HTML(paste0("<h5><b>GO type:</b>",add_help("wgcna_go_type_help"),"</h5>")), choices=c("BP","MF","CC","ALL"), selected = "BP"))),
                                      bsTooltip(id = "wgcna_go_type_help",
                                                title = "The GO type to perform, chosen from BP (Biological Processes), MF (Molecular Functions), CC (Cellular Components), ALL (all above types)."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(12,h5(actionButton("wgcna_fea_run", tags$b("Run",id = "wgcna_fea_run_button"), icon = shiny::icon("paper-plane"))))
                                    ))
                                ),
                                shinydashboard::box(
                                  title = "Options (advanced)",status = "success",solidHeader = TRUE,collapsible = TRUE,width = NULL,collapsed = TRUE,
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(numericInput(inputId = "wgcna_go_enrich_pvalue", label=HTML(paste0("<h5><b>Pvalue threshold:</b>",add_help("wgcna_go_enrich_pvalue_help"),"</h5>")),min = 0, value = 0.05, step = 0.01))),
                                      bsTooltip(id = "wgcna_go_enrich_pvalue_help",
                                                title = "P-value threshold of GO analysis."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "wgcna_go_padj_method", label=HTML(paste0("<h5><b>Padj method:</b>",add_help("wgcna_go_padj_method_help"),"</h5>")), choices=c("BH", "holm", "hochberg", "hommel", "bonferroni", "BY", "fdr", "none"), selected = "BH"))),
                                      bsTooltip(id = "wgcna_go_padj_method_help",
                                                title = "Method used to adjust p-value, chosen from BH, holm, hochberg, hommel, bonferroni, BY, fdr, none."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "wgcna_go_enrich_qvalue", label=HTML(paste0("<h5><b>Qvalue threshold:</b>",add_help("wgcna_go_enrich_qvalue_help"),"</h5>")),min = 0, value = 0.05, step = 0.01))),
                                      bsTooltip(id = "wgcna_go_enrich_qvalue_help",
                                                title = "Qvalue threshold of GO analysis."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "wgcna_go_show_term", label=HTML(paste0("<h5><b>Show term:</b>",add_help("wgcna_go_show_term_help"),"</h5>")),min = 0, value = 15, step = 1))),
                                      bsTooltip(id = "wgcna_go_show_term_help",
                                                title = "The number of GO terms to show."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(numericInput(inputId = "wgcna_go_term_width", label=HTML(paste0("<h5><b>Term width:</b>",add_help("wgcna_go_term_width_help"),"</h5>")),min = 0, value = 50, step = 1))),
                                      bsTooltip(id = "wgcna_go_term_width_help",
                                                title = "The width of shown GO terms."
                                                ,placement = "top", trigger = "hover")
                                    ))
                                ),
                                shinydashboard::box(
                                  title = "Options (adjust plot)",status = "warning",solidHeader = TRUE,collapsible = TRUE,width = NULL,collapsed = TRUE,
                                  shiny::fluidRow(
                                    # Options
                                    shiny::column(
                                      width = 12,
                                      column(6,h5(sliderInput(inputId="wgcna_go_plot_height",label="Plot height:", min = 100, max = 2000, value = 500,step=50))),
                                      column(6,h5(sliderInput(inputId="wgcna_go_plot_width",label="Plot width:", min = 100, max = 2000, value = 700,step=50)))
                                    )
                                  )),
                                shiny::fluidRow(
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = p("GO enrichment results",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='wgcna_go_table_down',label = "Download table",style="padding: 1px 1px 1px 1px;font-size: 60%; ")),status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(style="overflow-x:auto",DT::dataTableOutput('wgcna_go_table'))
                                    )),
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = p("GO enrichment plot", HTML('&nbsp;'), HTML('&nbsp;'),downloadButton(outputId='wgcna_go_plot_down',label = "Download PDF",style="padding: 1px 1px 1px 1px;font-size: 60%; ")),status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(shiny::plotOutput("wgcna_go_plot", height=500), align = "center"), style = 'display:block;width:100%;overflow-y: scroll;'
                                    ))
                                )
        ),
        ############################  ** VizNetwork  ############################
        shinydashboard::tabItem(tabName = "infergrn_rna_wgcna_viz",
                                shinydashboard::box(
                                  title = "Options",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(selectInput(inputId = "wgcna_viz_module", label=HTML(paste0("<h5><b style='color:red;'>Module:</b>",add_help("wgcna_viz_module_help"),"</h5>")), choices=NULL))),
                                      bsTooltip(id = "wgcna_viz_module_help",
                                                title = "The module to visualize."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "wgcna_viz_threshold", label=HTML(paste0("<h5><b>Threshold:</b>",add_help("wgcna_viz_threshold_help"),"</h5>")),min = 0, value = 0.02, step = 0.01))),
                                      bsTooltip(id = "wgcna_viz_threshold_help",
                                                title = "Threshold for including edges in the plot. Because we use TOM instead of the adjacency matrix, Threshold should be smaller than that used for the adjacency matrix."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(textInput(inputId = "wgcna_viz_subset", label = HTML(paste0("<h5><b>Subset genes:</b>",add_help("wgcna_viz_subset_help"),"</h5>")), placeholder = "E2F1,MYBL2,FOXM1,ZNF367"))),
                                      bsTooltip(id = "wgcna_viz_subset_help",
                                                title = "Genes (TFs or targets) used to extract a subset of the network (A-B, C-D, B-C, setting subset.genes = 'B' can get A-B and B-C), separated by comma."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(textInput(inputId = "wgcna_viz_label", label = HTML(paste0("<h5><b>Label genes:</b>",add_help("wgcna_viz_label_help"),"</h5>")), placeholder = "E2F1,MYBL2,FOXM1,ZNF367"))),
                                      bsTooltip(id = "wgcna_viz_label_help",
                                                title = "Genes (TFs or targets)  to label, separated by comma."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(textInput(inputId = "wgcna_viz_tf", label = HTML(paste0("<h5><b>TFs:</b>",add_help("wgcna_viz_tf_help"),"</h5>")), placeholder = "E2F1,MYBL2,FOXM1,ZNF367"))),
                                      bsTooltip(id = "wgcna_viz_tf_help",
                                                title = "Treat these genes as TFs (node size and color are different from targets), separated by comma."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "wgcna_viz_layout", label=HTML(paste0("<h5><b>Layout:</b>",add_help("wgcna_viz_layout_help"),"</h5>")), choices=c("igraph::layout_randomly", "igraph::layout_in_circle", "igraph::layout_on_sphere", "igraph::layout_with_drl", "igraph::layout_with_fr", "igraph::layout_with_kk", "igraph::layout_with_lgl", "igraph::layout_as_tree", "igraph::layout_nicely"), selected = "igraph::layout_with_fr"))),
                                      bsTooltip(id = "wgcna_viz_layout_help",
                                                title = "The network layout."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(12,h5(actionButton("wgcna_viz_run", tags$b("Run",id = "wgcna_viz_run_button"), icon = shiny::icon("paper-plane"))))
                                    )),
                                ),
                                shinydashboard::box(
                                  title = "Options (advanced)",status = "success",solidHeader = TRUE,collapsible = TRUE,width = NULL, collapsed = TRUE,
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(numericInput(inputId = "wgcna_viz_ew", label=HTML(paste0("<h5><b>Edge width:</b>",add_help("wgcna_viz_ew_help"),"</h5>")),min = 0, value = 0.6, step = 0.1))),
                                      bsTooltip(id = "wgcna_viz_ew_help",
                                                title = "The width of the edge."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(textInput(inputId = "wgcna_viz_ec", label = HTML(paste0("<h5><b>Edge color:</b>",add_help("wgcna_viz_ec_help"),"</h5>")), value = "black"))),
                                      bsTooltip(id = "wgcna_viz_ec_help",
                                                title = "The color of the edge."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "wgcna_viz_ea", label=HTML(paste0("<h5><b>Edge opacity:</b>",add_help("wgcna_viz_ea_help"),"</h5>")),min = 0, max = 1, value = 0.8, step = 0.1))),
                                      bsTooltip(id = "wgcna_viz_ea_help",
                                                title = "The opacity of the eage."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(textInput(inputId = "wgcna_viz_nc", label = HTML(paste0("<h5><b>Node color:</b>",add_help("wgcna_viz_nc_help"),"</h5>")), value = "red,blue"))),
                                      bsTooltip(id = "wgcna_viz_nc_help",
                                                title = "The color vector for TFs and targets, separated by comma."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(textInput(inputId = "wgcna_viz_ns", label = HTML(paste0("<h5><b>Node size:</b>",add_help("wgcna_viz_ns_help"),"</h5>")), value = "5,4"))),
                                      bsTooltip(id = "wgcna_viz_ns_help",
                                                title = "The size vector for TFs and targets, separated by comma."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "wgcna_viz_na", label=HTML(paste0("<h5><b>Node opacity:</b>",add_help("wgcna_viz_na_help"),"</h5>")),min = 0, max = 1, value = 1, step = 0.1))),
                                      bsTooltip(id = "wgcna_viz_na_help",
                                                title = "The opacity of the node."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "wgcna_viz_nls", label=HTML(paste0("<h5><b>Node label size:</b>",add_help("wgcna_viz_nls_help"),"</h5>")),min = 0, value = 2.5, step = 0.5))),
                                      bsTooltip(id = "wgcna_viz_nls_help",
                                                title = "The size of the node label."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(textInput(inputId = "wgcna_viz_nlc", label = HTML(paste0("<h5><b>Node label color:</b>",add_help("wgcna_viz_nlc_help"),"</h5>")), value = "navy"))),
                                      bsTooltip(id = "wgcna_viz_nlc_help",
                                                title = "The color of the node label."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(numericInput(inputId = "wgcna_viz_nll", label=HTML(paste0("<h5><b>Node label length:</b>",add_help("wgcna_viz_nll_help"),"</h5>")),min = 0, value = 0.5, step = 0.1))),
                                      bsTooltip(id = "wgcna_viz_nll_help",
                                                title = "The line length of the node label."
                                                ,placement = "top", trigger = "hover")
                                    ))
                                ),
                                shinydashboard::box(
                                  title = "Options (adjust plot)",status = "warning",solidHeader = TRUE,collapsible = TRUE,width = NULL,collapsed = TRUE,
                                  shiny::fluidRow(
                                    # Options
                                    shiny::column(
                                      width = 12,
                                      column(6,h5(sliderInput(inputId="wgcna_viz_height",label="Plot height:", min = 100, max = 1000, value = 500,step=50))),
                                      column(6,h5(sliderInput(inputId="wgcna_viz_width",label="Plot width:", min = 100, max = 1000, value = 500,step=50)))
                                    )
                                  )),
                                shiny::fluidRow(
                                  shiny::column(
                                    width = 12,
                                    shinydashboard::box(
                                      title = p("Network",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='wgcna_viz_plot_down',label = "Download PDF",style="padding: 1px 1px 1px 1px;font-size: 60%; ")),status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(shiny::plotOutput("wgcna_viz_plot", height=500), align = "center"), style = 'display:block;width:100%;overflow-y: scroll;'
                                    )
                                  )
                                )
        ),
        ############################  ** export to cytoscape  ############################
        shinydashboard::tabItem(tabName = "infergrn_rna_wgcna_e2c",
                                shinydashboard::box(
                                  title = "Options",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(4,h5(selectInput(inputId = "wgcna_e2c_module", label=HTML(paste0("<h5><b style='color:red;'>Module:</b>",add_help("wgcna_e2c_module_help"),"</h5>")), choices=NULL))),
                                      bsTooltip(id = "wgcna_e2c_module_help",
                                                title = "The module to export."
                                                ,placement = "top", trigger = "hover"),
                                      column(4,h5(numericInput(inputId = "wgcna_e2c_threshold", label=HTML(paste0("<h5><b>Threshold:</b>",add_help("wgcna_e2c_threshold_help"),"</h5>")),min = 0, value = 0.02, step = 0.01))),
                                      bsTooltip(id = "wgcna_e2c_threshold_help",
                                                title = "Threshold for including edges in the output. Because we use TOM instead of the adjacency matrix, Threshold should be smaller than that used for the adjacency matrix."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(12,h5(actionButton("wgcna_e2c_run", tags$b("Run",id = "wgcna_e2c_run_button"), icon = shiny::icon("paper-plane"))))
                                    ))
                                ),
                                shiny::fluidRow(
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = p("Edge",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='wgcna_e2c_edge_table_down',label = "Download table",style="padding: 1px 1px 1px 1px;font-size: 60%; ")),status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(style="overflow-x:auto",DT::dataTableOutput('wgcna_e2c_edge_table'))
                                    )),
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = p("Node",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='wgcna_e2c_node_table_down',label = "Download table",style="padding: 1px 1px 1px 1px;font-size: 60%; ")),status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(style="overflow-x:auto",DT::dataTableOutput('wgcna_e2c_node_table'))
                                    ))
                                )
        ),

        ############################  * Module TF  ############################
        shinydashboard::tabItem(tabName = "infergrn_rna_inte",
                                shinydashboard::box(
                                  title = "Options",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(selectInput(inputId = "wgcna_inte_method", label=HTML(paste0("<h5><b>Method:</b>",add_help("wgcna_inte_method_help"),"</h5>")), choices = c("sum", "median", "mean"), selected = "median"))),
                                      bsTooltip(id = "wgcna_inte_method_help",
                                                title = "The module to export."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(12,h5(actionButton("wgcna_inte_run", tags$b("Run",id = "wgcna_inte_run_button"), icon = shiny::icon("paper-plane"))))
                                    ))
                                ),
                                shiny::fluidRow(
                                  shiny::column(
                                    width = 12,
                                    shinydashboard::box(
                                      title = p("TF-module matrix",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='wgcna_inte_tm_table_down',label = "Download table",style="padding: 1px 1px 1px 1px;font-size: 60%; ")),status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(style="overflow-x:auto",DT::dataTableOutput('wgcna_inte_tm_table'))
                                    ))
                                ),
                                shinydashboard::box(
                                  title = "Plot options",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(selectInput(inputId = "wgcna_inte_module", label=HTML(paste0("<h5><b style='color:red;'>Module:</b>",add_help("wgcna_inte_module_help"),"</h5>")), choices=NULL))),
                                      bsTooltip(id = "wgcna_inte_module_help",
                                                title = "The module to plot."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "wgcna_inte_show", label=HTML(paste0("<h5><b>Show TF:</b>",add_help("wgcna_inte_show_help"),"</h5>")),min = 0, value = 15, step = 1))),
                                      bsTooltip(id = "wgcna_inte_show_help",
                                                title = "The number of top TFs to show."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "wgcna_inte_type", label=HTML(paste0("<h5><b>Plot type:</b>",add_help("wgcna_inte_type_help"),"</h5>")), choices = c("bar", "dot"), selected = "bar"))),
                                      bsTooltip(id = "wgcna_inte_type_help",
                                                title = "The type of the plot, chosen from bar and dot."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(textInput(inputId = "wgcna_inte_color", label = HTML(paste0("<h5><b>Fill color:</b>",add_help("wgcna_inte_color_help"),"</h5>")), value = "red"))),
                                      bsTooltip(id = "wgcna_inte_color_help",
                                                title = "Fill color."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(12,h5(actionButton("wgcna_inte_plot_run", tags$b("Run",id = "wgcna_inte_plot_run_button"), icon = shiny::icon("paper-plane"))))
                                    ))
                                ),
                                shinydashboard::box(
                                  title = "Options (adjust plot)",status = "warning",solidHeader = TRUE,collapsible = TRUE,width = NULL,collapsed = TRUE,
                                  shiny::fluidRow(
                                    # Options
                                    shiny::column(
                                      width = 12,
                                      column(6,h5(sliderInput(inputId="wgcna_inte_plot_height",label="Plot height:", min = 100, max = 2000, value = 500,step=50))),
                                      column(6,h5(sliderInput(inputId="wgcna_inte_plot_width",label="Plot width:", min = 100, max = 2000, value = 500,step=50)))
                                    )
                                  )),
                                shiny::fluidRow(
                                  shiny::column(
                                    width = 12,
                                    shinydashboard::box(
                                      title = p("Module TF plot", HTML('&nbsp;'), HTML('&nbsp;'),downloadButton(outputId='wgcna_inte_plot_down',label = "Download PDF",style="padding: 1px 1px 1px 1px;font-size: 60%; ")),status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(shiny::plotOutput("wgcna_inte_plot", height=500), align = "center"), style = 'display:block;width:100%;overflow-y: scroll;'
                                    ))
                                )
        ),

        ############################  InferTFs (ATAC-seq)  ############################
        ############################  * Motif enrichment  ############################
        shinydashboard::tabItem(tabName = "infertfs_atac_motif",
                                shinydashboard::box(
                                  title = "Options",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                  shiny::fluidRow(
                                    # options
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(fileInput("atac_tf_me_da", HTML(paste0("<h5><b>DA results (xlsx):</b>",add_help("atac_tf_me_da_help"),"</h5>")), accept = c(".xlsx")),id = "atac_tf_me_da_button")),
                                      bsTooltip(id = "atac_tf_me_da_help",
                                                title = "Specify the xlsx file contains all differential analysis results ('All results' in 'DA', row names should be peaks). Can be output by DESeq2 or edgeR."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "atac_tf_me_signif", label=HTML(paste0("<h5><b>Signif criterion:</b>",add_help("atac_tf_me_signif_help"),"</h5>")), choices=c("padj","pvalue", "PValue", "FDR"), selected = "padj"))),
                                      bsTooltip(id = "atac_tf_me_signif_help",
                                                title = "The criterion to select differentially accessible regions, chosen from padj (adjusted pvalue) and pvalue (DA file is from DESeq2), PValue and FDR (DA file is from edgeR)."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "atac_tf_me_signif_threshold", label=HTML(paste0("<h5><b>Signif threshold:</b>",add_help("atac_tf_me_signif_threshold_help"),"</h5>")),min = 0, value = 0.05, step = 0.01))),
                                      bsTooltip(id = "atac_tf_me_signif_threshold_help",
                                                title = "Significance threshold to get differentially accessible regions."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "atac_tf_me_lgc_threshold", label=HTML(paste0("<h5><b>Log2FC threshold:</b>",add_help("atac_tf_me_lgc_threshold_help"),"</h5>")),min = 0, value = 0.25, step = 0.1))),
                                      bsTooltip(id = "atac_tf_me_lgc_threshold_help",
                                                title = "Log2 fold change threshold to get differentially accessible regions."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(selectInput(inputId = "atac_tf_me_reg_type", label = HTML(paste0("<h5><b style='color:red;'>Regulation:</b>",add_help("atac_tf_me_reg_type_help"),"</h5>")), choices= c("Up_regulated", "Down_regulated", "Not_regulated"), selected = "Up_regulated"))),
                                      bsTooltip(id = "atac_tf_me_reg_type_help",
                                                title = "Perform motif enrichment on which regulation type, chosen from Up_regulated, Down_regulated, Not_regulated."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "atac_tf_me_method", label = HTML(paste0("<h5><b>Method:</b>",add_help("atac_tf_me_method_help"),"</h5>")), choices= c("HOMER", "MEMEChIP"), selected = "HOMER"))),
                                      bsTooltip(id = "atac_tf_me_method_help",
                                                title = "Method used to perform motif enrichment, chosen from HOMER and MEMEChIP."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(textInput(inputId = "atac_tf_me_other_paras", label = HTML(paste0("<h5><b>Parameters:</b>",add_help("atac_tf_me_other_paras_help"),"</h5>")), value = "-len 8,10,12 -size -100,50 -S 25"))),
                                      bsTooltip(id = "atac_tf_me_other_paras_help",
                                                title = "Other parameters to pass to findMotifsGenome.pl, eg: -len 8,10,12 -size -100,50 -S 25."
                                                ,placement = "top", trigger = "hover"),
                                      conditionalPanel(
                                        condition = "input.atac_tf_me_method == 'HOMER'",
                                        column(3,h5(selectInput(inputId = "atac_tf_me_genome", label=HTML(paste0("<h5><b>Genome:</b>",add_help("atac_tf_me_genome_help"),"</h5>")), choices=c("hg38", "mm10", "custom"), selected = "mm10"))),
                                        bsTooltip(id = "atac_tf_me_genome_help",
                                                  title = "The genome used to find motifs, chosen from hg38, mm10."
                                                  ,placement = "top", trigger = "hover"),
                                        conditionalPanel(
                                          condition = "input.atac_tf_me_genome == 'custom'",
                                          column(3,h5(fileInput("atac_tf_me_genome_file", label = HTML(paste0("<h5><b>Genome file (fasta):</b>",add_help("atac_tf_me_genome_file_help"),"</h5>"))),id = "atac_tf_me_genome_file_button")),
                                          bsTooltip(id = "atac_tf_me_genome_file_help",
                                                    title = "The genome file used to perform motif enrichment."
                                                    ,placement = "top", trigger = "hover")

                                        )
                                      ),
                                      conditionalPanel(
                                        condition = "input.atac_tf_me_method == 'MEMEChIP'",
                                        column(3,h5(fileInput("atac_tf_me_genome_file2", label = HTML(paste0("<h5><b>Genome file (fasta):</b>",add_help("atac_tf_me_genome_file_help2"),"</h5>"))),id = "atac_tf_me_genome_file_button2")),
                                        bsTooltip(id = "atac_tf_me_genome_file_help2",
                                                  title = "The genome file used to perform motif enrichment."
                                                  ,placement = "top", trigger = "hover"),
                                        column(3,h5(fileInput("atac_tf_me_motif_db", label = HTML(paste0("<h5><b>Motif DB (meme):</b>",add_help("atac_tf_me_motif_db_help"),"</h5>"))),id = "atac_tf_me_motif_db_button")),
                                        bsTooltip(id = "atac_tf_me_motif_db_help",
                                                  title = "File contains known motifs in meme format."
                                                  ,placement = "top", trigger = "hover")
                                      )
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(4,h5(checkboxInput("atac_tf_me_load_data", tags$b("Load Example Data"), TRUE), id = "example_atac_tf_me_load_button")),
                                      column(4,h5(downloadButton('atac_tf_me_down_data', tags$b('Download Example Data'), href = "https://showteeth.tech/data/holoReg_example.zip"),id = "example_atac_tf_me_down_button")),
                                      column(12,h5(actionButton("atac_tf_me_run", tags$b("Run",id = "atac_tf_me_run_button"), icon = shiny::icon("paper-plane"))))
                                    ))
                                ),
                                shiny::fluidRow(
                                  shiny::column(
                                    width = 12,
                                    shinydashboard::box(
                                      title = p("Enriched motifs", HTML('&nbsp;'), HTML('&nbsp;'),downloadButton(outputId='atac_tf_me_enriched_down',label = "Download TAR",style="padding: 1px 1px 1px 1px;font-size: 60%; ")), status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(style="overflow-x:auto",DT::dataTableOutput('atac_tf_me_enriched_table')))
                                  )
                                )
        ),
        ############################  * Differential deviation  ############################
        shinydashboard::tabItem(tabName = "infertfs_atac_devia",
                                shinydashboard::box(
                                  title = "Options",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                  shiny::fluidRow(
                                    # options
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(fileInput("devia_cnt", HTML(paste0("<h5><b>Count matrix file (tsv):</b>",add_help("devia_cnt_help"),"</h5>"))),id = "devia_cnt_button")),
                                      bsTooltip(id = "devia_cnt_help",
                                                title = "Raw peak count matrix file (tab-separated), row names are peaks (format: chr:start-end|geneId|annoType or chr:start-end), column names are samples. Should smaller than 100GB."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(fileInput("devia_meta", HTML(paste0("<h5><b>Sample metadata file (tsv):</b>",add_help("devia_meta_help"),"</h5>"))),id = "devia_meta_button")),
                                      bsTooltip(id = "devia_meta_help",
                                                title = "Tab-separated sample metadata file, row names are samples, column name is sample condition. Should smaller than 100GB."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "devia_group_key", label = HTML(paste0("<h5><b style='color:red;'>Group key:</b>",add_help("devia_group_key_help"),"</h5>")), choices= NULL), id = "devia_group_key_button")),
                                      bsTooltip(id = "devia_group_key_help",
                                                title = "Column in input sample metadata file indicates sample condition."
                                                ,placement = "top", trigger = "hover"),
                                      # column(3,h5(textInput(inputId = "devia_ref_group", label = HTML(paste0("<h5><b>Ref group:</b>",add_help("devia_ref_group_help"),"</h5>")), value = ""))),
                                      column(3,uiOutput("devia_ref_group_ui")),
                                      bsTooltip(id = "devia_ref_group_help",
                                                title = "Column in input sample metadata file indicates the control condition."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(selectInput(inputId = "devia_motif", label = HTML(paste0("<h5 style='color:red;'><b>Motif set:</b>",add_help("devia_motif_help"),"</h5>")), choices= c("human_pwms_v1", "mouse_pwms_v1", "human_pwms_v2", "mouse_pwms_v2", "homer_pwms", "encode_pwms"), selected = "homer_pwms"))),
                                      bsTooltip(id = "devia_motif_help",
                                                title = "The motif set used, chosen from human_pwms_v1, mouse_pwms_v1, human_pwms_v2, mouse_pwms_v2, homer_pwms, and encode_pwms."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "devia_min_counts", label=HTML(paste0("<h5><b>Min counts:</b>",add_help("devia_min_counts_help"),"</h5>")),min = 0, value = 10, step = 1))),
                                      bsTooltip(id = "devia_min_counts_help",
                                                title = "A peak is considered to be detected if the corresponding number of read is bigger than this value."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "devia_signif", label=HTML(paste0("<h5><b>Signif criterion:</b>",add_help("devia_signif_help"),"</h5>")), choices=c("padj","pvalue"), selected = "padj"))),
                                      bsTooltip(id = "devia_signif_help",
                                                title = "The criterion to get motifs with differential deviations, chosen from padj and pvalue."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "devia_signif_threshold", label=HTML(paste0("<h5><b>Signif threshold:</b>",add_help("devia_signif_threshold_help"),"</h5>")),min = 0, value = 0.05, step = 0.01))),
                                      bsTooltip(id = "devia_signif_threshold_help",
                                                title = "Significance threshold to get motifs with differential deviations."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(4,h5(checkboxInput("devia_load_data", tags$b("Load Example Data"), TRUE), id = "example_devia_load_button")),
                                      column(4,h5(downloadButton('devia_down_data', tags$b('Download Example Data'), href = "https://showteeth.tech/data/holoReg_example.zip"),id = "example_devia_down_button")),
                                      column(12,h5(actionButton("devia_run", tags$b("Run",id = "devia_run_button"), icon = shiny::icon("paper-plane"))))
                                    ))
                                ),
                                shiny::fluidRow(
                                  shiny::column(
                                    width = 12,
                                    shinydashboard::box(
                                      title = p("All results", HTML('&nbsp;'), HTML('&nbsp;'),downloadButton(outputId='devia_res_table_down',label = "Download TAR",style="padding: 1px 1px 1px 1px;font-size: 60%; ")), status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(style="overflow-x:auto",DT::dataTableOutput('devia_res_table')))
                                  ),
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = p("Up results", HTML('&nbsp;'), HTML('&nbsp;'),downloadButton(outputId='devia_up_table_down',label = "Download TAR",style="padding: 1px 1px 1px 1px;font-size: 60%; ")), status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(style="overflow-x:auto",DT::dataTableOutput('devia_up_table')))
                                  ),
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = p("Down results", HTML('&nbsp;'), HTML('&nbsp;'),downloadButton(outputId='devia_down_table_down',label = "Download TAR",style="padding: 1px 1px 1px 1px;font-size: 60%; ")), status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(style="overflow-x:auto",DT::dataTableOutput('devia_down_table')))
                                  )
                                ),
                                shinydashboard::box(
                                  title = "Plot options",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(selectInput(inputId = "devia_vis_reg", label = HTML(paste0("<h5><b>Regulation:</b>",add_help("devia_vis_reg_help"),"</h5>")), choices= c("Up", "Down"), selected = "Up"))),
                                      bsTooltip(id = "devia_vis_reg_help",
                                                title = "The regulation type, chosen from Up and Down."
                                                ,placement = "top", trigger = "hover"),
                                      # column(3,h5(textInput(inputId = "devia_vis_label", label = HTML(paste0("<h5><b>Highlight motif:</b>",add_help("devia_vis_label_help"),"</h5>")), value = NULL))),
                                      column(3,h5(selectInput(inputId = "devia_vis_label", label = HTML(paste0("<h5><b>Highlight motif:</b>",add_help("devia_vis_label_help"),"</h5>")), choices = NULL, multiple = TRUE))),
                                      bsTooltip(id = "devia_vis_label_help",
                                                title = "Motifs to label."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "devia_vis_alpha", label=HTML(paste0("<h5><b>Point opacity:</b>",add_help("devia_vis_alpha_help"),"</h5>")),min = 0, max = 1, value = 0.6, step = 0.1))),
                                      bsTooltip(id = "devia_vis_alpha_help",
                                                title = "The opacity of the point for visualization."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(textInput(inputId = "devia_vis_color", label = HTML(paste0("<h5><b>Highlight color:</b>",add_help("devia_vis_color_help"),"</h5>")), value = "red"))),
                                      bsTooltip(id = "devia_vis_color_help",
                                                title = "Point color for labeled motifs."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(12,h5(actionButton("devia_plot_run", tags$b("Run",id = "devia_plot_run_button"), icon = shiny::icon("paper-plane"))))
                                    ))
                                ),
                                shinydashboard::box(
                                  title = "Options (adjust plot)",status = "warning",solidHeader = TRUE,collapsible = TRUE,width = NULL,collapsed = TRUE,
                                  shiny::fluidRow(
                                    # Options
                                    shiny::column(
                                      width = 12,
                                      column(6,h5(sliderInput(inputId="devia_plot_height",label="Plot height:", min = 100, max = 2000, value = 500,step=50))),
                                      column(6,h5(sliderInput(inputId="devia_plot_width",label="Plot width:", min = 100, max = 2000, value = 500,step=50)))
                                    )
                                  )),
                                shiny::fluidRow(
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = "Differential deviation plot (interactive)",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(plotly::plotlyOutput("devia_plot_i", height=500), align = "center"), style = 'display:block;width:100%;overflow-y: scroll;'
                                    )
                                  ),
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = p("Differential deviation plot",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='devia_plot_down',label = "Download PDF",style="padding: 1px 1px 1px 1px;font-size: 60%; ")),status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(shiny::plotOutput("devia_plot", height=500), align = "center"), style = 'display:block;width:100%;overflow-y: scroll;'
                                    )
                                  ))
        ),
        ############################  * TF-CRE network  ############################
        shinydashboard::tabItem(tabName = "infertfs_atac_viz",
                                shinydashboard::box(
                                  title = "Options",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                  shiny::fluidRow(
                                    # options
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(fileInput("atac_viz_peak", HTML(paste0("<h5><b>Peak file (tsv):</b>",add_help("atac_viz_peak_help"),"</h5>"))),id = "atac_viz_peak_button")),
                                      bsTooltip(id = "atac_viz_peak_help",
                                                title = "Specify the file (tab-separated) contains peaks (the first column, format: chr:start-end|geneId|annoType or chr:start-end)."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "atac_viz_motif_source", label = HTML(paste0("<h5><b>Motif source:</b>",add_help("atac_viz_motif_source_help"),"</h5>")), choices= c("JASPAR", "human_pwms_v1", "mouse_pwms_v1", "human_pwms_v2", "mouse_pwms_v2", "homer_pwms", "encode_pwms"), selected = "homer_pwms"))),
                                      bsTooltip(id = "atac_viz_motif_source_help",
                                                title = "The source of motifs, chosen from chromVARmotifs (human_pwms_v1, mouse_pwms_v1, human_pwms_v2, mouse_pwms_v2, homer_pwms, encode_pwms) and JASPAR."
                                                ,placement = "top", trigger = "hover"),
                                      conditionalPanel(
                                        condition = "input.atac_viz_motif_source == 'JASPAR'",
                                        column(3,h5(textInput(inputId = "atac_viz_motif_id", label = HTML(paste0("<h5><b style='color:red;'>Motif ID:</b>",add_help("atac_viz_motif_id_help"),"</h5>")), placeholder = "MA0002.1"))),
                                        bsTooltip(id = "atac_viz_motif_id_help",
                                                  title = "The motif ID in JASPAR."
                                                  ,placement = "top", trigger = "hover")
                                      ),
                                      conditionalPanel(
                                        condition = "input.atac_viz_motif_source != 'JASPAR'",
                                        column(3,h5(textInput(inputId = "atac_viz_motif_regex", label = HTML(paste0("<h5><b style='color:red;'>Motif regex:</b>",add_help("atac_viz_motif_regex_help"),"</h5>")), placeholder = "runx"))),
                                        bsTooltip(id = "atac_viz_motif_regex_help",
                                                  title = "The regex to extract motifs (case-insensitive)."
                                                  ,placement = "top", trigger = "hover"),
                                      ),
                                      column(3,h5(numericInput(inputId = "atac_viz_pvalue", label=HTML(paste0("<h5><b>Pvalue threshold:</b>",add_help("atac_viz_pvalue_help"),"</h5>")),min = 0, value = 5e-05, step = 1e-05))),
                                      bsTooltip(id = "atac_viz_pvalue_help",
                                                title = "The p-value threshold."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(4,h5(checkboxInput("atac_viz_load_data", tags$b("Load Example Data"), TRUE), id = "example_atac_viz_load_button")),
                                      column(4,h5(downloadButton('atac_viz_down_data', tags$b('Download Example Data'), href = "https://showteeth.tech/data/holoReg_example.zip"),id = "example_atac_viz_down_button")),
                                      column(12,h5(actionButton("atac_viz_map_run", tags$b("Run",id = "atac_viz_map_run_button"), icon = shiny::icon("paper-plane"))))
                                    ))
                                ),
                                shiny::fluidRow(
                                  shiny::column(
                                    width = 12,
                                    shinydashboard::box(
                                      title = p("TF-CRE network (table)", HTML('&nbsp;'), HTML('&nbsp;'),downloadButton(outputId='atac_viz_table_down',label = "Download table",style="padding: 1px 1px 1px 1px;font-size: 60%; ")), status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(style="overflow-x:auto",DT::dataTableOutput('atac_viz_table')))
                                  )
                                ),
                                shinydashboard::box(
                                  title = "Plot options",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(textInput(inputId = "atac_viz_subset_peak", label = HTML(paste0("<h5><b>Subset peak:</b>",add_help("atac_viz_subset_peak_help"),"</h5>")), placeholder = "chr1:118440678-118440831|68204|I,chr14:20223406-20223538|16529|DI"))),
                                      bsTooltip(id = "atac_viz_subset_peak_help",
                                                title = "Peak used to extract a subset of the network (A-B, C-D, B-C, setting subset.genes = 'B' can get A-B and B-C), separated by comma."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "atac_viz_subset_motif", label = HTML(paste0("<h5><b>Subset motif:</b>",add_help("atac_viz_subset_motif_help"),"</h5>")), choices= NULL, multiple = TRUE))),
                                      bsTooltip(id = "atac_viz_subset_motif_help",
                                                title = "Motif used to extract a subset of the network (A-B, C-D, B-C, setting subset.genes = 'B' can get A-B and B-C), separated by comma."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(textInput(inputId = "atac_viz_label_peak", label = HTML(paste0("<h5><b>Label peak:</b>",add_help("atac_viz_label_peak_help"),"</h5>")), placeholder = "chr1:118440678-118440831|68204|I,chr14:20223406-20223538|16529|DI"))),
                                      bsTooltip(id = "atac_viz_label_peak_help",
                                                title = "Peak to label, separated by comma."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "atac_viz_label_motif", label = HTML(paste0("<h5><b>Label motif:</b>",add_help("atac_viz_label_motif_help"),"</h5>")), choices= NULL, multiple = TRUE))),
                                      bsTooltip(id = "atac_viz_label_motif_help",
                                                title = "Motif to label, separated by comma."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(numericInput(inputId = "atac_viz_threshold", label=HTML(paste0("<h5><b>MatchScore threshold:</b>",add_help("atac_viz_threshold_help"),"</h5>")),min = 0, value = 0, step = 0.01))),
                                      bsTooltip(id = "atac_viz_threshold_help",
                                                title = "The matchScore threshold for including edges in the plot."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "atac_viz_layout", label=HTML(paste0("<h5><b>Layout:</b>",add_help("atac_viz_layout_help"),"</h5>")), choices=c("igraph::layout_randomly", "igraph::layout_in_circle", "igraph::layout_on_sphere", "igraph::layout_with_drl", "igraph::layout_with_fr", "igraph::layout_with_kk", "igraph::layout_with_lgl", "igraph::layout_as_tree", "igraph::layout_nicely"), selected = "igraph::layout_with_fr"))),
                                      bsTooltip(id = "atac_viz_layout_help",
                                                title = "The network layout."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(12,h5(actionButton("atac_viz_run", tags$b("Run",id = "atac_viz_run_button"), icon = shiny::icon("paper-plane"))))
                                    )),
                                ),
                                shinydashboard::box(
                                  title = "Plot Options (advanced)",status = "success",solidHeader = TRUE,collapsible = TRUE,width = NULL, collapsed = TRUE,
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(numericInput(inputId = "atac_viz_ew", label=HTML(paste0("<h5><b>Edge width:</b>",add_help("atac_viz_ew_help"),"</h5>")),min = 0, value = 0.6, step = 0.1))),
                                      bsTooltip(id = "atac_viz_ew_help",
                                                title = "The width of the edge."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(textInput(inputId = "atac_viz_ec", label = HTML(paste0("<h5><b>Edge color:</b>",add_help("atac_viz_ec_help"),"</h5>")), value = "black"))),
                                      bsTooltip(id = "atac_viz_ec_help",
                                                title = "The color of the edge."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "atac_viz_ea", label=HTML(paste0("<h5><b>Edge opacity:</b>",add_help("atac_viz_ea_help"),"</h5>")),min = 0, max = 1, value = 0.8, step = 0.1))),
                                      bsTooltip(id = "atac_viz_ea_help",
                                                title = "The opacity of the eage."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(textInput(inputId = "atac_viz_nc", label = HTML(paste0("<h5><b>Node color:</b>",add_help("atac_viz_nc_help"),"</h5>")), value = "red,blue"))),
                                      bsTooltip(id = "atac_viz_nc_help",
                                                title = "The color vector for TFs and targets, separated by comma."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(textInput(inputId = "atac_viz_ns", label = HTML(paste0("<h5><b>Node size:</b>",add_help("atac_viz_ns_help"),"</h5>")), value = "5,4"))),
                                      bsTooltip(id = "atac_viz_ns_help",
                                                title = "The size vector for TFs and targets, separated by comma."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "atac_viz_na", label=HTML(paste0("<h5><b>Node opacity:</b>",add_help("atac_viz_na_help"),"</h5>")),min = 0, max = 1, value = 1, step = 0.1))),
                                      bsTooltip(id = "atac_viz_na_help",
                                                title = "The opacity of the node."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "atac_viz_nls", label=HTML(paste0("<h5><b>Node label size:</b>",add_help("atac_viz_nls_help"),"</h5>")),min = 0, value = 2.5, step = 0.5))),
                                      bsTooltip(id = "atac_viz_nls_help",
                                                title = "The size of the node label."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(textInput(inputId = "atac_viz_nlc", label = HTML(paste0("<h5><b>Node label color:</b>",add_help("atac_viz_nlc_help"),"</h5>")), value = "navy"))),
                                      bsTooltip(id = "atac_viz_nlc_help",
                                                title = "The color of the node label."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(numericInput(inputId = "atac_viz_nll", label=HTML(paste0("<h5><b>Node label length:</b>",add_help("atac_viz_nll_help"),"</h5>")),min = 0, value = 0.5, step = 0.1))),
                                      bsTooltip(id = "atac_viz_nll_help",
                                                title = "The line length of the node label."
                                                ,placement = "top", trigger = "hover")
                                    ))
                                ),
                                shinydashboard::box(
                                  title = "Options (adjust plot)",status = "warning",solidHeader = TRUE,collapsible = TRUE,width = NULL,collapsed = TRUE,
                                  shiny::fluidRow(
                                    # Options
                                    shiny::column(
                                      width = 12,
                                      column(6,h5(sliderInput(inputId="atac_viz_height",label="Plot height:", min = 100, max = 1000, value = 500,step=50))),
                                      column(6,h5(sliderInput(inputId="atac_viz_width",label="Plot width:", min = 100, max = 1000, value = 500,step=50)))
                                    )
                                  )),
                                shiny::fluidRow(
                                  shiny::column(
                                    width = 12,
                                    shinydashboard::box(
                                      title = p("TF-CRE network (plot)",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='atac_viz_plot_down',label = "Download PDF",style="padding: 1px 1px 1px 1px;font-size: 60%; ")),status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(shiny::plotOutput("atac_viz_plot", height=500), align = "center"), style = 'display:block;width:100%;overflow-y: scroll;'
                                    )
                                  )
                                )
        ),

        ############################  Infer targets (multi-omics)  ############################
        ############################  * Infer  ############################
        shinydashboard::tabItem(tabName = "infertargets_inte_infer",
                                shinydashboard::box(
                                  title = "Options",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                  shiny::fluidRow(
                                    # options
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(fileInput("inte_infer_da", HTML(paste0("<h5><b>DA results (xlsx):</b>",add_help("inte_infer_da_help"),"</h5>")), accept = c(".xlsx")),id = "inte_infer_da_button")),
                                      bsTooltip(id = "inte_infer_da_help",
                                                title = "Specify the xlsx file contains all differential analysis results ('All results' in 'DA', row names should be genes). "
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(fileInput("inte_infer_pa", HTML(paste0("<h5><b>Annotated peaks (xlsx):</b>",add_help("inte_infer_pa_help"),"</h5>")), accept = c(".xlsx")),id = "inte_infer_pa_button")),
                                      bsTooltip(id = "inte_infer_pa_help",
                                                title = "Specify the xlsx file contains peak annotation results ('Peak annotation results' in 'PeakAnnotation'). "
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "inte_infer_method", label = HTML(paste0("<h5 style='color:red;'><b>Method:</b>",add_help("inte_infer_method_help"),"</h5>")), choices= c("FixedCutoff", "DistanceWeighted"), selected = "FixedCutoff"))),
                                      bsTooltip(id = "inte_infer_method_help",
                                                title = "The method used to integrate multi-omics data, chosen from FixedCutoff and DistanceWeighted (BETA)."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "inte_infer_signif", label=HTML(paste0("<h5><b>Signif criterion:</b>",add_help("inte_infer_signif_help"),"</h5>")), choices=c("padj","pvalue"), selected = "padj"))),
                                      bsTooltip(id = "inte_infer_signif_help",
                                                title = "The criterion to select differentially expressed genes, chosen from padj (adjusted pvalue) and pvalue."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  conditionalPanel(
                                    condition = "input.inte_infer_method == 'FixedCutoff'",
                                    shiny::fluidRow(
                                      shiny::column(
                                        width = 12,
                                        column(3,h5(numericInput(inputId = "inte_infer_signif_threshold", label=HTML(paste0("<h5><b>Signif threshold:</b>",add_help("inte_infer_signif_threshold_help"),"</h5>")),min = 0, value = 0.05, step = 0.01))),
                                        bsTooltip(id = "inte_infer_signif_threshold_help",
                                                  title = "Significance threshold to get differentially expressed genes."
                                                  ,placement = "top", trigger = "hover"),
                                        column(3,h5(numericInput(inputId = "inte_infer_lgc_threshold", label=HTML(paste0("<h5><b>Log2FC threshold:</b>",add_help("inte_infer_lgc_threshold_help"),"</h5>")),min = 0, value = 1, step = 0.1))),
                                        bsTooltip(id = "inte_infer_lgc_threshold_help",
                                                  title = "Log2 fold change threshold to get differentially expressed genes."
                                                  ,placement = "top", trigger = "hover"),
                                        column(3,h5(selectInput(inputId = "inte_infer_anno_key", label=HTML(paste0("<h5><b style='color:red;'>Peak anno region:</b>",add_help("inte_infer_anno_key_help"),"</h5>")), choices=c("Promoter", "5' UTR", "3' UTR", "Exon", "Intron", "Downstream", "Distal Intergenic", "All"), selected = "Promoter"))),
                                        bsTooltip(id = "inte_infer_anno_key_help",
                                                  title = "The genomic annotation used in annotation column of the peak annotation."
                                                  ,placement = "top", trigger = "hover"),
                                        column(3,h5(selectInput(inputId = "inte_infer_rna_merge", label=HTML(paste0("<h5><b style='color:red;'>RNA merge key:</b>",add_help("inte_infer_rna_merge_help"),"</h5>")), choices=NULL))),
                                        bsTooltip(id = "inte_infer_rna_merge_help",
                                                  title = "Column name in DA contains genes for integration, none means row names (SYMBOL in the example data). The gene ID type should match that of ChIP merge key."
                                                  ,placement = "top", trigger = "hover")
                                      )),
                                    shiny::fluidRow(
                                      shiny::column(
                                        width = 12,
                                        column(3,h5(selectInput(inputId = "inte_infer_chip_merge", label=HTML(paste0("<h5><b style='color:red;'>ChIP merge key:</b>",add_help("inte_infer_chip_merge_help"),"</h5>")), choices=NULL))),
                                        bsTooltip(id = "inte_infer_chip_merge_help",
                                                  title = "Column name in Annotated peak contains genes for integration. The gene ID type should match that of RNA merge key."
                                                  ,placement = "top", trigger = "hover"),
                                        column(3,h5(fileInput("inte_infer_pa2", HTML(paste0("<h5><b>ATAC annotated peaks (xlsx, optional):</b>",add_help("inte_infer_pa2_help"),"</h5>")), accept = c(".xlsx")),id = "inte_infer_pa_button")),
                                        bsTooltip(id = "inte_infer_pa2_help",
                                                  title = "Specify the xlsx file contains ATAC-seq peak annotation results ('Peak annotation results' in 'PeakAnnotation'). If provided, integrate RNA-seq, ATAC-seq, and ChIP-seq."
                                                  ,placement = "top", trigger = "hover"),
                                        column(3,h5(selectInput(inputId = "inte_infer_atac_merge", label=HTML(paste0("<h5><b>ATAC merge key:</b>",add_help("inte_infer_atac_merge_help"),"</h5>")), choices=NULL))),
                                        bsTooltip(id = "inte_infer_atac_merge_help",
                                                  title = "Column name in ATAC annotated peak contains genes for integration. The gene ID type should match that of RNA merge key and ChIP merge key."
                                                  ,placement = "top", trigger = "hover")
                                      )),
                                    shiny::fluidRow(
                                      shiny::column(
                                        width = 12,
                                        column(4,h5(checkboxInput("inte_infer_load_data", tags$b("Load Example Data"), TRUE), id = "example_inte_infer_load_button")),
                                        column(4,h5(downloadButton('inte_infer_down_data', tags$b('Download Example Data'), href = "https://showteeth.tech/data/holoReg_example.zip"),id = "example_inte_infer_down_button"))
                                        # column(12,h5(actionButton("inte_infer_run", tags$b("Run",id = "inte_infer_button"), icon = shiny::icon("paper-plane"))))
                                      ))
                                  ),
                                  conditionalPanel(
                                    condition = "input.inte_infer_method == 'DistanceWeighted'",
                                    shiny::fluidRow(
                                      shiny::column(
                                        width = 12,
                                        column(3,h5(selectInput(inputId = "inte_beta_status", label=HTML(paste0("<h5><b style='color:red;'>RNA status:</b>",add_help("inte_beta_status_help"),"</h5>")), choices=c("activation", "knockdown"), selected = "knockdown"))),
                                        bsTooltip(id = "inte_beta_status_help",
                                                  title = "The type of RNA-seq, TF activation/overexpression/stimulation (activation) vs control or TF knockdown/knockout/inhibition (knockdown)."
                                                  ,placement = "top", trigger = "hover"),
                                        column(3,h5(selectInput(inputId = "inte_beta_genome", label=HTML(paste0("<h5><b>Genome:</b>",add_help("inte_beta_genome_help"),"</h5>")), choices=c("hg38", "hg19", "hg18", "mm10", "mm9", "custom"), selected = "custom"))),
                                        bsTooltip(id = "inte_beta_genome_help",
                                                  title = "Genome used, chosen from hg38, hg19, hg18, mm10, mm9, custom. For hg38/hg19/hg18/mm10/mm9, valid chromosomes are: chr1-22, chrX, chrY. For other species, please use custom and provide GTF file."
                                                  ,placement = "top", trigger = "hover"),
                                        column(3,h5(selectInput(inputId = "inte_beta_rna_gk", label=HTML(paste0("<h5><b>RNA gene key:</b>",add_help("inte_beta_rna_gk_help"),"</h5>")), choices=NULL))),
                                        bsTooltip(id = "inte_beta_rna_gk_help",
                                                  title = "For hg38/hg19/hg18/mm10/mm9, set this value to column representing SYMBOL and add --gname2 in Other parameters. For other species, set this value to column matching gene ID type of gene_id in GTF file and add --gname2 in Other parameters. none means row names."
                                                  ,placement = "top", trigger = "hover"),
                                        conditionalPanel(
                                          condition = "input.inte_beta_genome == 'custom'",
                                          column(3,h5(fileInput("inte_beta_genome_file", label = HTML(paste0("<h5><b>GTF file (gtf):</b>",add_help("inte_beta_genome_file_help"),"</h5>"))),id = "inte_beta_genome_file_button")),
                                          bsTooltip(id = "inte_beta_genome_file_help",
                                                    title = "The GTF file used to extract transcripts, should contain mRNA or transcript in the third column."
                                                    ,placement = "top", trigger = "hover")
                                        ),
                                        column(3,h5(textInput(inputId = "inte_beta_paras", label = HTML(paste0("<h5><b>Other parameters:</b>",add_help("inte_beta_paras_help"),"</h5>")), value = "--da 500 --gname2 --pn 1000000"))),
                                        bsTooltip(id = "inte_beta_paras_help",
                                                  title = "Parameters for BETA2 basic."
                                                  ,placement = "top", trigger = "hover")
                                      )),
                                    shiny::fluidRow(
                                      shiny::column(
                                        width = 12,
                                        column(4,h5(checkboxInput("inte_beta_load_data", tags$b("Load Example Data"), TRUE), id = "example_inte_beta_load_button")),
                                        column(4,h5(downloadButton('inte_beta_down_data', tags$b('Download Example Data'), href = "https://showteeth.tech/data/holoReg_example.zip"),id = "example_inte_beta_down_button"))
                                        # column(12,h5(actionButton("inte_beta_run", tags$b("Run",id = "inte_beta_button"), icon = shiny::icon("paper-plane"))))
                                      ))
                                  ),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(12,h5(actionButton("inte_infer_run", tags$b("Run",id = "inte_infer_button"), icon = shiny::icon("paper-plane"))))
                                    ))
                                ),
                                conditionalPanel(
                                  condition = "input.inte_infer_method == 'DistanceWeighted'",
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 6,
                                      shinydashboard::box(
                                        title = p("Up-regulated targets", HTML('&nbsp;'), HTML('&nbsp;'),downloadButton(outputId='inte_beta_up_targets_down',label = "Download table",style="padding: 1px 1px 1px 1px;font-size: 60%; "), HTML('&nbsp;'), HTML('&nbsp;'), downloadButton(outputId='inte_beta_tar_down',label = "Download TAR",style="padding: 1px 1px 1px 1px;font-size: 60%; ")), status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                        div(style="overflow-x:auto",DT::dataTableOutput('inte_beta_up_targets')))
                                    ),
                                    shiny::column(
                                      width = 6,
                                      shinydashboard::box(
                                        title = p("Down-regulated targets", HTML('&nbsp;'), HTML('&nbsp;'),downloadButton(outputId='inte_beta_down_targets_down',label = "Download table",style="padding: 1px 1px 1px 1px;font-size: 60%; ")), status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                        div(style="overflow-x:auto",DT::dataTableOutput('inte_beta_down_targets')))
                                    ),
                                    shiny::column(
                                      width = 6,
                                      shinydashboard::box(
                                        title = p("UpTargets associated peaks", HTML('&nbsp;'), HTML('&nbsp;'),downloadButton(outputId='inte_beta_up_peaks_down',label = "Download table",style="padding: 1px 1px 1px 1px;font-size: 60%; ")), status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                        div(style="overflow-x:auto",DT::dataTableOutput('inte_beta_up_peaks')))
                                    ),
                                    shiny::column(
                                      width = 6,
                                      shinydashboard::box(
                                        title = p("DownTargets associated peaks", HTML('&nbsp;'), HTML('&nbsp;'),downloadButton(outputId='inte_beta_down_peaks_down',label = "Download table",style="padding: 1px 1px 1px 1px;font-size: 60%; ")), status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                        div(style="overflow-x:auto",DT::dataTableOutput('inte_beta_down_peaks')))
                                    )
                                  )
                                ),
                                conditionalPanel(
                                  condition = "input.inte_infer_method == 'FixedCutoff'",
                                  shinydashboard::box(
                                    title = "Options (adjust plot)",status = "warning",solidHeader = TRUE,collapsible = TRUE,width = NULL,collapsed = TRUE,
                                    shiny::fluidRow(
                                      # Options
                                      shiny::column(
                                        width = 12,
                                        column(6,h5(sliderInput(inputId="inte_infer_plot_height",label="Plot height:", min = 100, max = 1000, value = 500,step=50))),
                                        column(6,h5(sliderInput(inputId="inte_infer_plot_width",label="Plot width:", min = 100, max = 1000, value = 500,step=50)))
                                      )
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 6,
                                      shinydashboard::box(
                                        title = p("Integration results", HTML('&nbsp;'), HTML('&nbsp;'),downloadButton(outputId='inte_infer_table_down',label = "Download table",style="padding: 1px 1px 1px 1px;font-size: 60%; ")), status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                        div(style="overflow-x:auto",DT::dataTableOutput('inte_infer_table')))
                                    ),
                                    shiny::column(
                                      width = 6,
                                      shinydashboard::box(
                                        title = p("Venn diagram",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='inte_infer_venn_down',label = "Download PDF",style="padding: 1px 1px 1px 1px;font-size: 60%; ")),status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                        div(shiny::plotOutput("inte_infer_venn", height=500), align = "center"), style = 'display:block;width:100%;overflow-y: scroll;'
                                      )
                                    )
                                  )
                                )
        ),
        ############################  * FEA  ############################
        shinydashboard::tabItem(tabName = "infertargets_inte_fea",
                                shinydashboard::box(
                                  title = "Options",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      conditionalPanel(
                                        condition = "input.inte_infer_method == 'FixedCutoff'",
                                        column(3,h5(selectInput(inputId = "infer_inte_fe_key", label=HTML(paste0("<h5><b style='color:red;'>GO key:</b>",add_help("infer_inte_fe_key_help"),"</h5>")), choices=NULL))),
                                        bsTooltip(id = "infer_inte_fe_key_help",
                                                  title = "The key type of integration results (Type column) to perform functional enrichment."
                                                  ,placement = "top", trigger = "hover")
                                      ),
                                      conditionalPanel(
                                        condition = "input.inte_infer_method == 'DistanceWeighted'",
                                        column(3,h5(selectInput(inputId = "infer_beta_fe_key", label=HTML(paste0("<h5><b style='color:red;'>GO key:</b>",add_help("infer_beta_fe_key_help"),"</h5>")), choices=c("UpTargets", "DownTargets"), selected = "UpTargets"))),
                                        bsTooltip(id = "infer_beta_fe_key_help",
                                                  title = "Perform functional enrichment on up-regulated targets (UpTargets) or down-regulated targets (DownTargets)."
                                                  ,placement = "top", trigger = "hover")
                                      ),
                                      column(3,h5(selectInput(inputId = "infer_inte_gene_key", label=HTML(paste0("<h5><b style='color:red;'>Gene key:</b>",add_help("infer_inte_gene_key_help"),"</h5>")), choices=NULL))),
                                      bsTooltip(id = "infer_inte_gene_key_help",
                                                title = "Gene key used to perform functional enrichment."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "infer_inte_go_gene_type", label=HTML(paste0("<h5><b style='color:red;'>Gene type:</b>",add_help("infer_inte_go_gene_type_help"),"</h5>")), choices=NULL))),
                                      bsTooltip(id = "infer_inte_go_gene_type_help",
                                                title = "Gene name type."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "infer_inte_go_type", label=HTML(paste0("<h5><b>GO type:</b>",add_help("infer_inte_go_type_help"),"</h5>")), choices=c("BP","MF","CC","ALL"), selected = "BP"))),
                                      bsTooltip(id = "infer_inte_go_type_help",
                                                title = "The GO type to perform, chosen from BP (Biological Processes), MF (Molecular Functions), CC (Cellular Components), ALL (all above types)."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(12,h5(actionButton("infer_inte_fea_run", tags$b("Run",id = "infer_inte_fea_run_button"), icon = shiny::icon("paper-plane"))))
                                    ))
                                ),
                                shinydashboard::box(
                                  title = "Options (advanced)",status = "success",solidHeader = TRUE,collapsible = TRUE,width = NULL,collapsed = TRUE,
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(numericInput(inputId = "infer_inte_go_enrich_pvalue", label=HTML(paste0("<h5><b>Pvalue threshold:</b>",add_help("infer_inte_go_enrich_pvalue_help"),"</h5>")),min = 0, value = 0.05, step = 0.01))),
                                      bsTooltip(id = "infer_inte_go_enrich_pvalue_help",
                                                title = "P-value threshold of GO analysis."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "infer_inte_go_padj_method", label=HTML(paste0("<h5><b>Padj method:</b>",add_help("infer_inte_go_padj_method_help"),"</h5>")), choices=c("BH", "holm", "hochberg", "hommel", "bonferroni", "BY", "fdr", "none"), selected = "BH"))),
                                      bsTooltip(id = "infer_inte_go_padj_method_help",
                                                title = "Method used to adjust p-value, chosen from BH, holm, hochberg, hommel, bonferroni, BY, fdr, none."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "infer_inte_go_enrich_qvalue", label=HTML(paste0("<h5><b>Qvalue threshold:</b>",add_help("infer_inte_go_enrich_qvalue_help"),"</h5>")),min = 0, value = 0.05, step = 0.01))),
                                      bsTooltip(id = "infer_inte_go_enrich_qvalue_help",
                                                title = "Qvalue threshold of GO analysis."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "infer_inte_go_show_term", label=HTML(paste0("<h5><b>Show term:</b>",add_help("infer_inte_go_show_term_help"),"</h5>")),min = 0, value = 15, step = 1))),
                                      bsTooltip(id = "infer_inte_go_show_term_help",
                                                title = "The number of GO terms to show."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(numericInput(inputId = "infer_inte_go_term_width", label=HTML(paste0("<h5><b>Term width:</b>",add_help("infer_inte_go_term_width_help"),"</h5>")),min = 0, value = 50, step = 1))),
                                      bsTooltip(id = "infer_inte_go_term_width_help",
                                                title = "The width of shown GO terms."
                                                ,placement = "top", trigger = "hover")
                                    ))
                                ),
                                shinydashboard::box(
                                  title = "Options (adjust plot)",status = "warning",solidHeader = TRUE,collapsible = TRUE,width = NULL,collapsed = TRUE,
                                  shiny::fluidRow(
                                    # Options
                                    shiny::column(
                                      width = 12,
                                      column(6,h5(sliderInput(inputId="infer_inte_go_plot_height",label="Plot height:", min = 100, max = 2000, value = 500,step=50))),
                                      column(6,h5(sliderInput(inputId="infer_inte_go_plot_width",label="Plot width:", min = 100, max = 2000, value = 700,step=50)))
                                    )
                                  )),
                                shiny::fluidRow(
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = p("GO enrichment results",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='infer_inte_go_table_down',label = "Download table",style="padding: 1px 1px 1px 1px;font-size: 60%; ")),status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(style="overflow-x:auto",DT::dataTableOutput('infer_inte_go_table'))
                                    )),
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = p("GO enrichment plot", HTML('&nbsp;'), HTML('&nbsp;'),downloadButton(outputId='infer_inte_go_plot_down',label = "Download PDF",style="padding: 1px 1px 1px 1px;font-size: 60%; ")),status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(shiny::plotOutput("infer_inte_go_plot", height=500), align = "center"), style = 'display:block;width:100%;overflow-y: scroll;'
                                    ))
                                )
        ),
        ############################  * Motif enrichment  ############################
        shinydashboard::tabItem(tabName = "infertargets_inte_me",
                                shinydashboard::box(
                                  title = "Options",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(selectInput(inputId = "infer_inte_me_key", label = HTML(paste0("<h5><b style='color:red;'>Motif key:</b>",add_help("infer_inte_me_key_help"),"</h5>")), choices= NULL))),
                                      bsTooltip(id = "infer_inte_me_key_help",
                                                title = "Perform motif enrichment on which type of peaks. If integration method is FixedCutoff, choose the value in Type column. If integration method is DistanceWeighted, chosen from UpPeaks, DownPeaks."
                                                ,placement = "top", trigger = "hover"),
                                      conditionalPanel(
                                        condition = "input.inte_infer_method == 'FixedCutoff'",
                                        column(3,h5(selectInput(inputId = "infer_inte_me_peak", label = HTML(paste0("<h5><b>Peak column:</b>",add_help("infer_inte_me_peak_help"),"</h5>")), choices= NULL))),
                                        bsTooltip(id = "infer_inte_me_peak_help",
                                                  title = "The column contians peaks."
                                                  ,placement = "top", trigger = "hover")
                                      ),
                                      column(3,h5(selectInput(inputId = "infer_inte_me_method", label = HTML(paste0("<h5><b>Method:</b>",add_help("infer_inte_me_method_help"),"</h5>")), choices= c("HOMER", "MEMEChIP"), selected = "HOMER"))),
                                      bsTooltip(id = "infer_inte_me_method_help",
                                                title = "Method used to perform motif enrichment, chosen from HOMER and MEMEChIP."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(textInput(inputId = "infer_inte_me_other_paras", label = HTML(paste0("<h5><b>Parameters:</b>",add_help("infer_inte_me_other_paras_help"),"</h5>")), value = "-len 8,10,12 -size -100,50 -S 25"))),
                                      bsTooltip(id = "infer_inte_me_other_paras_help",
                                                title = "Other parameters to pass to findMotifsGenome.pl, eg: -len 8,10,12 -size -100,50 -S 25."
                                                ,placement = "top", trigger = "hover"),
                                      conditionalPanel(
                                        condition = "input.infer_inte_me_method == 'HOMER'",
                                        column(3,h5(selectInput(inputId = "infer_inte_me_genome", label=HTML(paste0("<h5><b>Genome:</b>",add_help("infer_inte_me_genome_help"),"</h5>")), choices=c("hg38", "mm10", "custom"), selected = "mm10"))),
                                        bsTooltip(id = "infer_inte_me_genome_help",
                                                  title = "The genome used to find motifs, chosen from hg38, mm10."
                                                  ,placement = "top", trigger = "hover"),
                                        conditionalPanel(
                                          condition = "input.infer_inte_me_genome == 'custom'",
                                          column(3,h5(fileInput("infer_inte_me_genome_file", label = HTML(paste0("<h5><b>Genome file (fasta):</b>",add_help("infer_inte_me_genome_file_help"),"</h5>"))),id = "infer_inte_me_genome_file_button")),
                                          bsTooltip(id = "infer_inte_me_genome_file_help",
                                                    title = "The genome file used to perform motif enrichment."
                                                    ,placement = "top", trigger = "hover")

                                        )
                                      ),
                                      conditionalPanel(
                                        condition = "input.infer_inte_me_method == 'MEMEChIP'",
                                        column(3,h5(fileInput("infer_inte_me_genome_file2", label = HTML(paste0("<h5><b>Genome file (fasta):</b>",add_help("infer_inte_me_genome_file_help2"),"</h5>"))),id = "infer_inte_me_genome_file_button2")),
                                        bsTooltip(id = "infer_inte_me_genome_file_help2",
                                                  title = "The genome file used to perform motif enrichment."
                                                  ,placement = "top", trigger = "hover"),
                                        column(3,h5(fileInput("infer_inte_me_motif_db", label = HTML(paste0("<h5><b>Motif DB (meme):</b>",add_help("infer_inte_me_motif_db_help"),"</h5>"))),id = "infer_inte_me_motif_db_button")),
                                        bsTooltip(id = "infer_inte_me_motif_db_help",
                                                  title = "File contains known motifs in meme format."
                                                  ,placement = "top", trigger = "hover")
                                      )
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(12,h5(actionButton("infer_inte_me_run", tags$b("Run",id = "infer_inte_me_run_button"), icon = shiny::icon("paper-plane"))))
                                    ))
                                ),
                                shiny::fluidRow(
                                  shiny::column(
                                    width = 12,
                                    shinydashboard::box(
                                      title = p("Enriched motifs", HTML('&nbsp;'), HTML('&nbsp;'),downloadButton(outputId='infer_inte_me_enriched_down',label = "Download TAR",style="padding: 1px 1px 1px 1px;font-size: 60%; ")), status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(style="overflow-x:auto",DT::dataTableOutput('infer_inte_me_enriched_table')))
                                  )
                                )
        ),

        ############################  Infer TFs (multi-omics)  ############################
        ############################  * Infer  ############################
        shinydashboard::tabItem(tabName = "infertfs_inte_infer",
                                shinydashboard::box(
                                  title = "Options",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(fileInput("tf_inte_rna_da", HTML(paste0("<h5><b>RNA DA (xlsx):</b>",add_help("tf_inte_rna_da_help"),"</h5>")), accept = c(".xlsx")),id = "tf_inte_rna_da_button")),
                                      bsTooltip(id = "tf_inte_rna_da_help",
                                                title = "Specify the xlsx file contains all differential analysis results of RNA-seq ('All results' in 'DA', row names should be genes)."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "tf_inte_rna_signif", label=HTML(paste0("<h5><b>RNA signif criterion:</b>",add_help("tf_inte_rna_signif_help"),"</h5>")), choices=c("padj","pvalue"), selected = "padj"))),
                                      bsTooltip(id = "tf_inte_rna_signif_help",
                                                title = "The criterion to select differentially expressed genes, chosen from padj (adjusted pvalue) and pvalue."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "tf_inte_rna_signif_threshold", label=HTML(paste0("<h5><b>RNA signif threshold:</b>",add_help("tf_inte_rna_signif_threshold_help"),"</h5>")),min = 0, value = 0.05, step = 0.01))),
                                      bsTooltip(id = "tf_inte_rna_signif_threshold_help",
                                                title = "Significance threshold to get differentially expressed genes."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "tf_inte_rna_lgc_threshold", label=HTML(paste0("<h5><b>RNA Log2FC threshold:</b>",add_help("tf_inte_rna_lgc_threshold_help"),"</h5>")),min = 0, value = 0.5, step = 0.1))),
                                      bsTooltip(id = "tf_inte_rna_lgc_threshold_help",
                                                title = "Log2 fold change threshold to get differentially expressed genes."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(fileInput("tf_inte_peak_da", HTML(paste0("<h5><b>Peak DA (xlsx):</b>",add_help("tf_inte_peak_da_help"),"</h5>")), accept = c(".xlsx")),id = "tf_inte_peak_da_button")),
                                      bsTooltip(id = "tf_inte_peak_da_help",
                                                title = "Specify the xlsx file contains all differential analysis results of peak count-based data ('All results' in 'DA', row names should be peaks (chr:start-end|geneId|annoType))."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "tf_inte_peak_signif", label=HTML(paste0("<h5><b>Peak signif criterion:</b>",add_help("tf_inte_peak_signif_help"),"</h5>")), choices=c("padj","pvalue"), selected = "padj"))),
                                      bsTooltip(id = "tf_inte_peak_signif_help",
                                                title = "The criterion to select differentially accessible/binding peaks, chosen from padj (adjusted pvalue) and pvalue."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "tf_inte_peak_signif_threshold", label=HTML(paste0("<h5><b>Peak signif threshold:</b>",add_help("tf_inte_peak_signif_threshold_help"),"</h5>")),min = 0, value = 0.05, step = 0.01))),
                                      bsTooltip(id = "tf_inte_peak_signif_threshold_help",
                                                title = "Significance threshold to get differentially accessible/binding peaks."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "tf_inte_peak_lgc_threshold", label=HTML(paste0("<h5><b>Peak Log2FC threshold:</b>",add_help("tf_inte_peak_lgc_threshold_help"),"</h5>")),min = 0, value = 0.25, step = 0.1))),
                                      bsTooltip(id = "tf_inte_peak_lgc_threshold_help",
                                                title = "Log2 fold change threshold to get differentially accessible/binding peaks."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(selectInput(inputId = "tf_inte_method", label=HTML(paste0("<h5><b style='color:red;'>Method:</b>",add_help("tf_inte_method_help"),"</h5>")), choices=c("region","distance"), selected = "region"))),
                                      bsTooltip(id = "tf_inte_method_help",
                                                title = "How to assign peaks to genes, chosen from region (genes with differential peaks annotated to the given genomic region) and distance (the nearest genes of differential peaks or genes near differential peaks within a given distance)."
                                                ,placement = "top", trigger = "hover"),
                                      conditionalPanel(
                                        condition = "input.tf_inte_method == 'region'",
                                        column(3,h5(selectInput(inputId = "tf_inte_anno_key", label=HTML(paste0("<h5><b style='color:red;'>Peak anno region:</b>",add_help("tf_inte_anno_key_help"),"</h5>")), choices=c("Promoter", "5' UTR", "3' UTR", "Exon", "Intron", "Downstream", "Distal Intergenic"), selected = "Promoter"))),
                                        bsTooltip(id = "tf_inte_anno_key_help",
                                                  title = "The genomic region used."
                                                  ,placement = "top", trigger = "hover"),
                                        column(3,h5(selectInput(inputId = "tf_inte_rna_merge", label=HTML(paste0("<h5><b style='color:red;'>RNA merge key:</b>",add_help("tf_inte_rna_merge_help"),"</h5>")), choices=NULL))),
                                        bsTooltip(id = "tf_inte_rna_merge_help",
                                                  title = "Column name in RNA DA contains genes for integration, none means row names (SYMBOL in the example data). The gene ID type should match that of Peak merge key."
                                                  ,placement = "top", trigger = "hover"),
                                        column(3,h5(selectInput(inputId = "tf_inte_peak_merge", label=HTML(paste0("<h5><b style='color:red;'>Peak merge key:</b>",add_help("tf_inte_peak_merge_help"),"</h5>")), choices=NULL))),
                                        bsTooltip(id = "tf_inte_peak_merge_help",
                                                  title = "Column name in Peak DA contains peaks for integration, none means row names (the row names are in format chr:start-end|geneId|annoType, use geneId). The gene ID type should match that of RNA merge key."
                                                  ,placement = "top", trigger = "hover")
                                      ),
                                      conditionalPanel(
                                        condition = "input.tf_inte_method == 'distance'",
                                        column(3,h5(numericInput(inputId = "tf_inte_dist", label=HTML(paste0("<h5><b style='color:red;'>Distance:</b>",add_help("tf_inte_dist_help"),"</h5>")), min = 0, value = 0, step = 1))),
                                        bsTooltip(id = "tf_inte_dist_help",
                                                  title = "The distance threshold, no matter upstream or downstream. 0 means nearest genes. If > 0, please ensure that the gene ID type of RNA merge key should match that of TxDb (e.g. entrez ID for mouse TxDb.Mmusculus.UCSC.mm10.knownGene)."
                                                  ,placement = "top", trigger = "hover"),
                                        conditionalPanel(
                                          condition = "input.tf_inte_dist == 0",
                                          column(3,h5(selectInput(inputId = "tf_inte_rna_merge2", label=HTML(paste0("<h5><b style='color:red;'>RNA merge key:</b>",add_help("tf_inte_rna_merge2_help"),"</h5>")), choices=NULL))),
                                          bsTooltip(id = "tf_inte_rna_merge2_help",
                                                    title = "Column name in RNA DA contains genes for integration, none means row names (SYMBOL in the example data). The gene ID type should match that of Peak merge key."
                                                    ,placement = "top", trigger = "hover"),
                                          column(3,h5(selectInput(inputId = "tf_inte_peak_merge2", label=HTML(paste0("<h5><b style='color:red;'>Peak merge key:</b>",add_help("tf_inte_peak_merge2_help"),"</h5>")), choices=NULL))),
                                          bsTooltip(id = "tf_inte_peak_merge2_help",
                                                    title = "Column name in Peak DA contains peaks for integration, none means row names (the row names are in format chr:start-end|geneId|annoType, use geneId). The gene ID type should match that of RNA merge key."
                                                    ,placement = "top", trigger = "hover")
                                        ),
                                        conditionalPanel(
                                          condition = "input.tf_inte_dist != 0",
                                          column(3,h5(selectInput(inputId = "tf_inte_rna_merge3", label=HTML(paste0("<h5><b style='color:red;'>RNA merge key:</b>",add_help("tf_inte_rna_merge3_help"),"</h5>")), choices=NULL))),
                                          bsTooltip(id = "tf_inte_rna_merge3_help",
                                                    title = "Column name in RNA DA contains genes for integration, none means row names (SYMBOL in the example data). The gene ID type should match that of TxDb (e.g. entrez ID for mouse TxDb.Mmusculus.UCSC.mm10.knownGene)."
                                                    ,placement = "top", trigger = "hover"),
                                          column(3,h5(selectInput(inputId = "tf_inte_seq_type", label=HTML(paste0("<h5><b>Peak seq style:</b>",add_help("tf_inte_seq_type_help"),"</h5>")), choices=c("UCSC", "NCBI", "Ensembl", "none"), selected = "none"))),
                                          bsTooltip(id = "tf_inte_seq_type_help",
                                                    title = "The style of peak's chr, chosen from UCSC, NCBI, Ensembl, none (automatic identification). The genome used to generate the peak files should be compatible with TxDb."
                                                    ,placement = "top", trigger = "hover"),
                                          column(3,h5(selectInput(inputId = "tf_inte_txdb_seqtype", label=HTML(paste0("<h5><b>TxDb seq style:</b>",add_help("tf_inte_txdb_seqtype_help"),"</h5>")), choices=c("UCSC", "NCBI", "Ensembl", "none"), selected = "none"))),
                                          bsTooltip(id = "tf_inte_txdb_seqtype_help",
                                                    title = "The style of TxDb's chr, chosen from UCSC, NCBI, Ensembl, none (automatic identification). The genome used to generate the peak files should be compatible with TxDb."
                                                    ,placement = "top", trigger = "hover")
                                        )
                                      )
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(4,h5(checkboxInput("tf_inte_load_data", tags$b("Load Example Data"), TRUE), id = "example_tf_inte_load_button")),
                                      column(4,h5(downloadButton('tf_inte_down_data', tags$b('Download Example Data'), href = "https://showteeth.tech/data/holoReg_example.zip"),id = "example_tf_inte_down_button")),
                                      column(12,h5(actionButton("tf_inte_run", tags$b("Run",id = "tf_inte_run_button"), icon = shiny::icon("paper-plane"))))
                                    ))
                                ),
                                shiny::fluidRow(
                                  shiny::column(
                                    width = 12,
                                    shinydashboard::box(
                                      title = p("Integration results", HTML('&nbsp;'), HTML('&nbsp;'),downloadButton(outputId='tf_inte_table_down',label = "Download table",style="padding: 1px 1px 1px 1px;font-size: 60%; ")), status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(style="overflow-x:auto",DT::dataTableOutput('tf_inte_table')))
                                  )),
                                shinydashboard::box(
                                  title = "Plot options",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(numericInput(inputId = "tf_inte_alpha", label=HTML(paste0("<h5><b>Point opacity:</b>",add_help("tf_inte_alpha_help"),"</h5>")),min = 0, max = 1, value = 0.6, step = 0.1))),
                                      bsTooltip(id = "tf_inte_alpha_help",
                                                title = "The opacity of the point."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(textInput(inputId = "tf_inte_color", label = HTML(paste0("<h5><b>Point color:</b>",add_help("tf_inte_color_help"),"</h5>")), value = "grey,red,blue,grey"))),
                                      bsTooltip(id = "tf_inte_color_help",
                                                title = "The color vector for Down_Up (II), Up_Up (I), Down_Down (III), and Up_Down (IV), separated by comma."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "tf_inte_label_key", label = HTML(paste0("<h5><b>Label key:</b>",add_help("tf_inte_label_key_help"),"</h5>")), choices= NULL))),
                                      bsTooltip(id = "tf_inte_label_key_help",
                                                title = "Column name in Integration results that represents gene to label."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(textInput(inputId = "tf_inte_label_gene", label = HTML(paste0("<h5><b>Label gene:</b>",add_help("tf_inte_label_gene_help"),"</h5>")), placeholder = "Ccl3,Ccl5,Prdm1,Tcf7"))),
                                      bsTooltip(id = "tf_inte_label_gene_help",
                                                title = "Genes to label (should match genes in Label key), separated by comma."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(textInput(inputId = "tf_inte_size", label = HTML(paste0("<h5><b>Point size:</b>",add_help("tf_inte_size_help"),"</h5>")), value = "2,4"))),
                                      bsTooltip(id = "tf_inte_size_help",
                                                title = "The size vector for regular and labeled points, separated by comma."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "tf_inte_legend_position", label=HTML(paste0("<h5><b>Legend position:</b>",add_help("tf_inte_legend_position_help"),"</h5>")), choices=c("top", "bottom", "left", "right", "none"), selected = "top"))),
                                      bsTooltip(id = "tf_inte_legend_position_help",
                                                title = "Legend position, chosen from top, bottom, left, right, and none."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "tf_inte_corr", label=HTML(paste0("<h5><b>Show corr:</b>",add_help("tf_inte_corr_help"),"</h5>")), choices=c("true", "false"), selected = "true"))),
                                      bsTooltip(id = "tf_inte_corr_help",
                                                title = "Whether to add pearson correlation coefficient and its significance."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(12,h5(actionButton("tf_inte_plot_run", tags$b("Run",id = "tf_inte_plot_run_button"), icon = shiny::icon("paper-plane"))))
                                    )),
                                ),
                                shinydashboard::box(
                                  title = "Options (adjust plot)",status = "warning",solidHeader = TRUE,collapsible = TRUE,width = NULL,collapsed = TRUE,
                                  shiny::fluidRow(
                                    # Options
                                    shiny::column(
                                      width = 12,
                                      column(6,h5(sliderInput(inputId="tf_inte_plot_height",label="Plot height:", min = 100, max = 1000, value = 500,step=50))),
                                      column(6,h5(sliderInput(inputId="tf_inte_plot_width",label="Plot width:", min = 100, max = 1000, value = 500,step=50)))
                                    )
                                  )),
                                shiny::fluidRow(
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = "Quadrant diagram (interactive)",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(plotly::plotlyOutput("tf_inte_quad_i", height=500), align = "center"), style = 'display:block;width:100%;overflow-y: scroll;'
                                    )
                                  ),
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = p("Quadrant diagram",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='tf_inte_quad_down',label = "Download PDF",style="padding: 1px 1px 1px 1px;font-size: 60%; ")),status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(shiny::plotOutput("tf_inte_quad", height=500), align = "center"), style = 'display:block;width:100%;overflow-y: scroll;'
                                    )
                                  )
                                )
        ),
        ############################  * FEA  ############################
        shinydashboard::tabItem(tabName = "infertfs_inte_fea",
                                shinydashboard::box(
                                  title = "Options",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(selectInput(inputId = "tf_inte_fe_key", label=HTML(paste0("<h5><b style='color:red;'>GO key:</b>",add_help("tf_inte_fe_key_help"),"</h5>")), choices=NULL))),
                                      bsTooltip(id = "tf_inte_fe_key_help",
                                                title = "The key type of integration results (Type column) to perform functional enrichment."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "tf_inte_gene_key", label=HTML(paste0("<h5><b style='color:red;'>Gene key:</b>",add_help("tf_inte_gene_key_help"),"</h5>")), choices=NULL))),
                                      bsTooltip(id = "tf_inte_gene_key_help",
                                                title = "Gene key used to perform functional enrichment."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "tf_inte_go_gene_type", label=HTML(paste0("<h5 style='color:red;'><b>Gene type:</b>",add_help("tf_inte_go_gene_type_help"),"</h5>")), choices=NULL))),
                                      bsTooltip(id = "tf_inte_go_gene_type_help",
                                                title = "Gene name type."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "tf_inte_go_type", label=HTML(paste0("<h5><b>GO type:</b>",add_help("tf_inte_go_type_help"),"</h5>")), choices=c("BP","MF","CC","ALL"), selected = "BP"))),
                                      bsTooltip(id = "tf_inte_go_type_help",
                                                title = "The GO type to perform, chosen from BP (Biological Processes), MF (Molecular Functions), CC (Cellular Components), ALL (all above types)."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(12,h5(actionButton("tf_inte_fea_run", tags$b("Run",id = "tf_inte_fea_run_button"), icon = shiny::icon("paper-plane"))))
                                    ))
                                ),
                                shinydashboard::box(
                                  title = "Options (advanced)",status = "success",solidHeader = TRUE,collapsible = TRUE,width = NULL,collapsed = TRUE,
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(numericInput(inputId = "tf_inte_go_enrich_pvalue", label=HTML(paste0("<h5><b>Pvalue threshold:</b>",add_help("tf_inte_go_enrich_pvalue_help"),"</h5>")),min = 0, value = 0.05, step = 0.01))),
                                      bsTooltip(id = "tf_inte_go_enrich_pvalue_help",
                                                title = "P-value threshold of GO analysis."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "tf_inte_go_padj_method", label=HTML(paste0("<h5><b>Padj method:</b>",add_help("tf_inte_go_padj_method_help"),"</h5>")), choices=c("BH", "holm", "hochberg", "hommel", "bonferroni", "BY", "fdr", "none"), selected = "BH"))),
                                      bsTooltip(id = "tf_inte_go_padj_method_help",
                                                title = "Method used to adjust p-value, chosen from BH, holm, hochberg, hommel, bonferroni, BY, fdr, none."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "tf_inte_go_enrich_qvalue", label=HTML(paste0("<h5><b>Qvalue threshold:</b>",add_help("tf_inte_go_enrich_qvalue_help"),"</h5>")),min = 0, value = 0.05, step = 0.01))),
                                      bsTooltip(id = "tf_inte_go_enrich_qvalue_help",
                                                title = "Qvalue threshold of GO analysis."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "tf_inte_go_show_term", label=HTML(paste0("<h5><b>Show term:</b>",add_help("tf_inte_go_show_term_help"),"</h5>")),min = 0, value = 15, step = 1))),
                                      bsTooltip(id = "tf_inte_go_show_term_help",
                                                title = "The number of GO terms to show."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(numericInput(inputId = "tf_inte_go_term_width", label=HTML(paste0("<h5><b>Term width:</b>",add_help("tf_inte_go_term_width_help"),"</h5>")),min = 0, value = 50, step = 1))),
                                      bsTooltip(id = "tf_inte_go_term_width_help",
                                                title = "The width of shown GO terms."
                                                ,placement = "top", trigger = "hover")
                                    ))
                                ),
                                shinydashboard::box(
                                  title = "Options (adjust plot)",status = "warning",solidHeader = TRUE,collapsible = TRUE,width = NULL,collapsed = TRUE,
                                  shiny::fluidRow(
                                    # Options
                                    shiny::column(
                                      width = 12,
                                      column(6,h5(sliderInput(inputId="tf_inte_go_plot_height",label="Plot height:", min = 100, max = 2000, value = 500,step=50))),
                                      column(6,h5(sliderInput(inputId="tf_inte_go_plot_width",label="Plot width:", min = 100, max = 2000, value = 700,step=50)))
                                    )
                                  )),
                                shiny::fluidRow(
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = p("GO enrichment results",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='tf_inte_go_table_down',label = "Download table",style="padding: 1px 1px 1px 1px;font-size: 60%; ")),status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(style="overflow-x:auto",DT::dataTableOutput('tf_inte_go_table'))
                                    )),
                                  shiny::column(
                                    width = 6,
                                    shinydashboard::box(
                                      title = p("GO enrichment plot", HTML('&nbsp;'), HTML('&nbsp;'),downloadButton(outputId='tf_inte_go_plot_down',label = "Download PDF",style="padding: 1px 1px 1px 1px;font-size: 60%; ")),status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(shiny::plotOutput("tf_inte_go_plot", height=500), align = "center"), style = 'display:block;width:100%;overflow-y: scroll;'
                                    ))
                                )
        ),
        ############################  * Motif enrichment  ############################
        shinydashboard::tabItem(tabName = "infertfs_inte_me",
                                shinydashboard::box(
                                  title = "Options",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(selectInput(inputId = "tf_inte_me_key", label = HTML(paste0("<h5><b style='color:red;'>Motif key:</b>",add_help("tf_inte_me_key_help"),"</h5>")), choices= NULL))),
                                      bsTooltip(id = "tf_inte_me_key_help",
                                                title = "Perform motif enrichment on which type of peaks (Type column of integration results)."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "tf_inte_me_method", label = HTML(paste0("<h5><b>Method:</b>",add_help("tf_inte_me_method_help"),"</h5>")), choices= c("HOMER", "MEMEChIP"), selected = "HOMER"))),
                                      bsTooltip(id = "tf_inte_me_method_help",
                                                title = "Method used to perform motif enrichment, chosen from HOMER and MEMEChIP."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(textInput(inputId = "tf_inte_me_other_paras", label = HTML(paste0("<h5><b>Parameters:</b>",add_help("tf_inte_me_other_paras_help"),"</h5>")), value = "-len 8,10,12 -size -100,50 -S 25"))),
                                      bsTooltip(id = "tf_inte_me_other_paras_help",
                                                title = "Other parameters to pass to findMotifsGenome.pl, eg: -len 8,10,12 -size -100,50 -S 25."
                                                ,placement = "top", trigger = "hover"),
                                      conditionalPanel(
                                        condition = "input.tf_inte_me_method == 'HOMER'",
                                        column(3,h5(selectInput(inputId = "tf_inte_me_genome", label=HTML(paste0("<h5><b>Genome:</b>",add_help("tf_inte_me_genome_help"),"</h5>")), choices=c("hg38", "mm10", "custom"), selected = "mm10"))),
                                        bsTooltip(id = "tf_inte_me_genome_help",
                                                  title = "The genome used to find motifs, chosen from hg38, mm10."
                                                  ,placement = "top", trigger = "hover"),
                                        conditionalPanel(
                                          condition = "input.tf_inte_me_genome == 'custom'",
                                          column(3,h5(fileInput("tf_inte_me_genome_file", label = HTML(paste0("<h5><b>Genome file (fasta):</b>",add_help("tf_inte_me_genome_file_help"),"</h5>"))),id = "tf_inte_me_genome_file_button")),
                                          bsTooltip(id = "tf_inte_me_genome_file_help",
                                                    title = "The genome file used to perform motif enrichment."
                                                    ,placement = "top", trigger = "hover")

                                        )
                                      ),
                                      conditionalPanel(
                                        condition = "input.tf_inte_me_method == 'MEMEChIP'",
                                        column(3,h5(fileInput("tf_inte_me_genome_file2", label = HTML(paste0("<h5><b>Genome file (fasta):</b>",add_help("tf_inte_me_genome_file_help2"),"</h5>"))),id = "tf_inte_me_genome_file_button2")),
                                        bsTooltip(id = "tf_inte_me_genome_file_help2",
                                                  title = "The genome file used to perform motif enrichment."
                                                  ,placement = "top", trigger = "hover"),
                                        column(3,h5(fileInput("tf_inte_me_motif_db", label = HTML(paste0("<h5><b>Motif DB (meme):</b>",add_help("tf_inte_me_motif_db_help"),"</h5>"))),id = "tf_inte_me_motif_db_button")),
                                        bsTooltip(id = "tf_inte_me_motif_db_help",
                                                  title = "File contains known motifs in meme format."
                                                  ,placement = "top", trigger = "hover")
                                      )
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(12,h5(actionButton("tf_inte_me_run", tags$b("Run",id = "tf_inte_me_run_button"), icon = shiny::icon("paper-plane"))))
                                    ))
                                ),
                                shiny::fluidRow(
                                  shiny::column(
                                    width = 12,
                                    shinydashboard::box(
                                      title = p("Enriched motifs", HTML('&nbsp;'), HTML('&nbsp;'),downloadButton(outputId='tf_inte_me_enriched_down',label = "Download TAR",style="padding: 1px 1px 1px 1px;font-size: 60%; ")), status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(style="overflow-x:auto",DT::dataTableOutput('tf_inte_me_enriched_table')))
                                  )
                                )
        ),
        ############################  * Network  ############################
        ############################  ** TF-CRE  ############################
        shinydashboard::tabItem(tabName = "infertfs_inte_tfcre",
                                shinydashboard::box(
                                  title = "Options",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                  shiny::fluidRow(
                                    # options
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(selectInput(inputId = "inte_tfcre_key", label = HTML(paste0("<h5><b style='color:red;'>Peak type:</b>",add_help("inte_tfcre_key_help"),"</h5>")), choices= NULL))),
                                      bsTooltip(id = "inte_tfcre_key_help",
                                                title = "The type of peaks (Type column of integration results) used."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "inte_tfcre_motif", label = HTML(paste0("<h5 style='color:red;'><b>Motif:</b>",add_help("inte_tfcre_motif_help"),"</h5>")), choices= NULL, multiple = TRUE))),
                                      bsTooltip(id = "inte_tfcre_motif_help",
                                                title = "The motif used."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "inte_tfcre_pvalue", label=HTML(paste0("<h5><b>Pvalue threshold:</b>",add_help("inte_tfcre_pvalue_help"),"</h5>")),min = 0, value = 5e-05, step = 1e-05))),
                                      bsTooltip(id = "inte_tfcre_pvalue_help",
                                                title = "The p-value threshold."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(12,h5(actionButton("inte_tfcre_map_run", tags$b("Run",id = "inte_tfcre_map_run_button"), icon = shiny::icon("paper-plane"))))
                                    ))
                                ),
                                shiny::fluidRow(
                                  shiny::column(
                                    width = 12,
                                    shinydashboard::box(
                                      title = p("TF-CRE network (table)", HTML('&nbsp;'), HTML('&nbsp;'),downloadButton(outputId='inte_tfcre_table_down',label = "Download table",style="padding: 1px 1px 1px 1px;font-size: 60%; ")), status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(style="overflow-x:auto",DT::dataTableOutput('inte_tfcre_table')))
                                  )
                                ),
                                shinydashboard::box(
                                  title = "Plot options",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(textInput(inputId = "inte_tfcre_subset_peak", label = HTML(paste0("<h5><b>Subset peak:</b>",add_help("inte_tfcre_subset_peak_help"),"</h5>")), placeholder = "chr1:118440678-118440831|68204|I,chr14:20223406-20223538|16529|DI"))),
                                      bsTooltip(id = "inte_tfcre_subset_peak_help",
                                                title = "Peak used to extract a subset of the network (A-B, C-D, B-C, setting subset.genes = 'B' can get A-B and B-C), separated by comma."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "inte_tfcre_subset_motif", label = HTML(paste0("<h5><b>Subset motif:</b>",add_help("inte_tfcre_subset_motif_help"),"</h5>")), choices= NULL, multiple = TRUE))),
                                      bsTooltip(id = "inte_tfcre_subset_motif_help",
                                                title = "Motif used to extract a subset of the network (A-B, C-D, B-C, setting subset.genes = 'B' can get A-B and B-C), separated by comma."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(textInput(inputId = "inte_tfcre_label_peak", label = HTML(paste0("<h5><b>Label peak:</b>",add_help("inte_tfcre_label_peak_help"),"</h5>")), placeholder = "chr1:118440678-118440831|68204|I,chr14:20223406-20223538|16529|DI"))),
                                      bsTooltip(id = "inte_tfcre_label_peak_help",
                                                title = "Peak to label, separated by comma."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "inte_tfcre_label_motif", label = HTML(paste0("<h5><b>Label motif:</b>",add_help("inte_tfcre_label_motif_help"),"</h5>")), choices= NULL, multiple = TRUE))),
                                      bsTooltip(id = "inte_tfcre_label_motif_help",
                                                title = "Motif to label, separated by comma."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(numericInput(inputId = "inte_tfcre_threshold", label=HTML(paste0("<h5><b>MatchScore threshold:</b>",add_help("inte_tfcre_threshold_help"),"</h5>")),min = 0, value = 0, step = 0.01))),
                                      bsTooltip(id = "inte_tfcre_threshold_help",
                                                title = "The matchScore threshold for including edges in the plot."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "inte_tfcre_layout", label=HTML(paste0("<h5><b>Layout:</b>",add_help("inte_tfcre_layout_help"),"</h5>")), choices=c("igraph::layout_randomly", "igraph::layout_in_circle", "igraph::layout_on_sphere", "igraph::layout_with_drl", "igraph::layout_with_fr", "igraph::layout_with_kk", "igraph::layout_with_lgl", "igraph::layout_as_tree", "igraph::layout_nicely"), selected = "igraph::layout_with_fr"))),
                                      bsTooltip(id = "inte_tfcre_layout_help",
                                                title = "The network layout."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(12,h5(actionButton("inte_tfcre_run", tags$b("Run",id = "inte_tfcre_run_button"), icon = shiny::icon("paper-plane"))))
                                    )),
                                ),
                                shinydashboard::box(
                                  title = "Plot Options (advanced)",status = "success",solidHeader = TRUE,collapsible = TRUE,width = NULL, collapsed = TRUE,
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(numericInput(inputId = "inte_tfcre_ew", label=HTML(paste0("<h5><b>Edge width:</b>",add_help("inte_tfcre_ew_help"),"</h5>")),min = 0, value = 0.6, step = 0.1))),
                                      bsTooltip(id = "inte_tfcre_ew_help",
                                                title = "The width of the edge."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(textInput(inputId = "inte_tfcre_ec", label = HTML(paste0("<h5><b>Edge color:</b>",add_help("inte_tfcre_ec_help"),"</h5>")), value = "black"))),
                                      bsTooltip(id = "inte_tfcre_ec_help",
                                                title = "The color of the edge."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "inte_tfcre_ea", label=HTML(paste0("<h5><b>Edge opacity:</b>",add_help("inte_tfcre_ea_help"),"</h5>")),min = 0, max = 1, value = 0.8, step = 0.1))),
                                      bsTooltip(id = "inte_tfcre_ea_help",
                                                title = "The opacity of the eage."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(textInput(inputId = "inte_tfcre_nc", label = HTML(paste0("<h5><b>Node color:</b>",add_help("inte_tfcre_nc_help"),"</h5>")), value = "red,blue"))),
                                      bsTooltip(id = "inte_tfcre_nc_help",
                                                title = "The color vector for TFs and targets, separated by comma."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(textInput(inputId = "inte_tfcre_ns", label = HTML(paste0("<h5><b>Node size:</b>",add_help("inte_tfcre_ns_help"),"</h5>")), value = "5,4"))),
                                      bsTooltip(id = "inte_tfcre_ns_help",
                                                title = "The size vector for TFs and targets, separated by comma."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "inte_tfcre_na", label=HTML(paste0("<h5><b>Node opacity:</b>",add_help("inte_tfcre_na_help"),"</h5>")),min = 0, max = 1, value = 1, step = 0.1))),
                                      bsTooltip(id = "inte_tfcre_na_help",
                                                title = "The opacity of the node."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "inte_tfcre_nls", label=HTML(paste0("<h5><b>Node label size:</b>",add_help("inte_tfcre_nls_help"),"</h5>")),min = 0, value = 2.5, step = 0.5))),
                                      bsTooltip(id = "inte_tfcre_nls_help",
                                                title = "The size of the node label."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(textInput(inputId = "inte_tfcre_nlc", label = HTML(paste0("<h5><b>Node label color:</b>",add_help("inte_tfcre_nlc_help"),"</h5>")), value = "navy"))),
                                      bsTooltip(id = "inte_tfcre_nlc_help",
                                                title = "The color of the node label."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(numericInput(inputId = "inte_tfcre_nll", label=HTML(paste0("<h5><b>Node label length:</b>",add_help("inte_tfcre_nll_help"),"</h5>")),min = 0, value = 0.5, step = 0.1))),
                                      bsTooltip(id = "inte_tfcre_nll_help",
                                                title = "The line length of the node label."
                                                ,placement = "top", trigger = "hover")
                                    ))
                                ),
                                shinydashboard::box(
                                  title = "Options (adjust plot)",status = "warning",solidHeader = TRUE,collapsible = TRUE,width = NULL,collapsed = TRUE,
                                  shiny::fluidRow(
                                    # Options
                                    shiny::column(
                                      width = 12,
                                      column(6,h5(sliderInput(inputId="inte_tfcre_height",label="Plot height:", min = 100, max = 1000, value = 500,step=50))),
                                      column(6,h5(sliderInput(inputId="inte_tfcre_width",label="Plot width:", min = 100, max = 1000, value = 500,step=50)))
                                    )
                                  )),
                                shiny::fluidRow(
                                  shiny::column(
                                    width = 12,
                                    shinydashboard::box(
                                      title = p("TF-CRE network (plot)",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='inte_tfcre_plot_down',label = "Download PDF",style="padding: 1px 1px 1px 1px;font-size: 60%; ")),status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(shiny::plotOutput("inte_tfcre_plot", height=500), align = "center"), style = 'display:block;width:100%;overflow-y: scroll;'
                                    )
                                  )
                                )
        ),
        ############################  ** CRE-target  ############################
        shinydashboard::tabItem(tabName = "infertfs_inte_cret",
                                shinydashboard::box(
                                  title = "Options",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                  shiny::fluidRow(
                                    # options
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(selectInput(inputId = "inte_cret_key", label = HTML(paste0("<h5><b style='color:red;'>Viz key:</b>",add_help("inte_cret_key_help"),"</h5>")), choices= NULL))),
                                      bsTooltip(id = "inte_cret_key_help",
                                                title = "The type of results (Type column of integration results) to visualize."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "inte_cret_gene_key", label = HTML(paste0("<h5><b style='color:red;'>Gene key:</b>",add_help("inte_cret_gene_key_help"),"</h5>")), choices= NULL))),
                                      bsTooltip(id = "inte_cret_gene_key_help",
                                                title = "The column name of integration results contains genes to visualize and label."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(textInput(inputId = "inte_cret_subset_peak", label = HTML(paste0("<h5><b>Subset peak:</b>",add_help("inte_cret_subset_peak_help"),"</h5>")), placeholder = "chr1:118440678-118440831|68204|I,chr14:20223406-20223538|16529|DI"))),
                                      bsTooltip(id = "inte_cret_subset_peak_help",
                                                title = "Peak used to extract a subset of the network (A-B, C-D, B-C, setting subset.genes = 'B' can get A-B and B-C), separated by comma."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(textInput(inputId = "inte_cret_subset_gene", label = HTML(paste0("<h5><b>Subset gene:</b>",add_help("inte_cret_subset_gene_help"),"</h5>")), placeholder = "Ccl3,Ccl5,Cd28,Cx3cr1,Prdm1,Tcf7,Slamf6,Id3,Cxcr5"))),
                                      bsTooltip(id = "inte_cret_subset_gene_help",
                                                title = "Gene used to extract a subset of the network (A-B, C-D, B-C, setting subset.genes = 'B' can get A-B and B-C), separated by comma."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    # options
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(textInput(inputId = "inte_cret_label", label = HTML(paste0("<h5><b>Label peak/gene:</b>",add_help("inte_cret_label_help"),"</h5>")), placeholder = "chr1:118440678-118440831|68204|I,chr14:20223406-20223538|16529|DI,Ripor2"))),
                                      bsTooltip(id = "inte_cret_label_help",
                                                title = "Peak/Gene to label, separated by comma. If set to true, show all labels."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "inte_cret_layout", label=HTML(paste0("<h5><b>Layout:</b>",add_help("inte_cret_layout_help"),"</h5>")), choices=c("igraph::layout_randomly", "igraph::layout_in_circle", "igraph::layout_on_sphere", "igraph::layout_with_drl", "igraph::layout_with_fr", "igraph::layout_with_kk", "igraph::layout_with_lgl", "igraph::layout_as_tree", "igraph::layout_nicely"), selected = "igraph::layout_with_fr"))),
                                      bsTooltip(id = "inte_cret_layout_help",
                                                title = "The network layout."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(12,h5(actionButton("inte_cret_viz_run", tags$b("Run",id = "inte_cret_viz_run_button"), icon = shiny::icon("paper-plane"))))
                                    ))
                                ),
                                shinydashboard::box(
                                  title = "Plot Options (advanced)",status = "success",solidHeader = TRUE,collapsible = TRUE,width = NULL, collapsed = TRUE,
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(numericInput(inputId = "inte_cret_ew", label=HTML(paste0("<h5><b>Edge width:</b>",add_help("inte_cret_ew_help"),"</h5>")),min = 0, value = 0.6, step = 0.1))),
                                      bsTooltip(id = "inte_cret_ew_help",
                                                title = "The width of the edge."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(textInput(inputId = "inte_cret_ec", label = HTML(paste0("<h5><b>Edge color:</b>",add_help("inte_cret_ec_help"),"</h5>")), value = "black"))),
                                      bsTooltip(id = "inte_cret_ec_help",
                                                title = "The color of the edge."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "inte_cret_ea", label=HTML(paste0("<h5><b>Edge opacity:</b>",add_help("inte_cret_ea_help"),"</h5>")),min = 0, max = 1, value = 0.8, step = 0.1))),
                                      bsTooltip(id = "inte_cret_ea_help",
                                                title = "The opacity of the eage."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(textInput(inputId = "inte_cret_nc", label = HTML(paste0("<h5><b>Node color:</b>",add_help("inte_cret_nc_help"),"</h5>")), value = "red,blue"))),
                                      bsTooltip(id = "inte_cret_nc_help",
                                                title = "The color vector for CREs and targets, separated by comma."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(textInput(inputId = "inte_cret_ns", label = HTML(paste0("<h5><b>Node size:</b>",add_help("inte_cret_ns_help"),"</h5>")), value = "3,4"))),
                                      bsTooltip(id = "inte_cret_ns_help",
                                                title = "The size vector for CREs and targets, separated by comma."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "inte_cret_na", label=HTML(paste0("<h5><b>Node opacity:</b>",add_help("inte_cret_na_help"),"</h5>")),min = 0, max = 1, value = 1, step = 0.1))),
                                      bsTooltip(id = "inte_cret_na_help",
                                                title = "The opacity of the node."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "inte_cret_nls", label=HTML(paste0("<h5><b>Node label size:</b>",add_help("inte_cret_nls_help"),"</h5>")),min = 0, value = 2.5, step = 0.5))),
                                      bsTooltip(id = "inte_cret_nls_help",
                                                title = "The size of the node label."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(textInput(inputId = "inte_cret_nlc", label = HTML(paste0("<h5><b>Node label color:</b>",add_help("inte_cret_nlc_help"),"</h5>")), value = "navy"))),
                                      bsTooltip(id = "inte_cret_nlc_help",
                                                title = "The color of the node label."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(numericInput(inputId = "inte_cret_nll", label=HTML(paste0("<h5><b>Node label length:</b>",add_help("inte_cret_nll_help"),"</h5>")),min = 0, value = 0.5, step = 0.1))),
                                      bsTooltip(id = "inte_cret_nll_help",
                                                title = "The line length of the node label."
                                                ,placement = "top", trigger = "hover")
                                    ))
                                ),
                                shinydashboard::box(
                                  title = "Options (adjust plot)",status = "warning",solidHeader = TRUE,collapsible = TRUE,width = NULL,collapsed = TRUE,
                                  shiny::fluidRow(
                                    # Options
                                    shiny::column(
                                      width = 12,
                                      column(6,h5(sliderInput(inputId="inte_cret_height",label="Plot height:", min = 100, max = 1000, value = 500,step=50))),
                                      column(6,h5(sliderInput(inputId="inte_cret_width",label="Plot width:", min = 100, max = 1000, value = 500,step=50)))
                                    )
                                  )),
                                shiny::fluidRow(
                                  shiny::column(
                                    width = 12,
                                    shinydashboard::box(
                                      title = p("CRE-target network (plot)",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='inte_cret_plot_down',label = "Download PDF",style="padding: 1px 1px 1px 1px;font-size: 60%; ")),status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(shiny::plotOutput("inte_cret_plot", height=500), align = "center"), style = 'display:block;width:100%;overflow-y: scroll;'
                                    )
                                  )
                                )
        ),
        ############################  Infer GRN (multi-omics)  ############################
        ############################  * Infer  ############################
        shinydashboard::tabItem(tabName = "infergrn_inte_infer",
                                shinydashboard::box(
                                  title = "Options",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                  shiny::fluidRow(
                                    # options
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(fileInput("grn_inte_rna_mat", HTML(paste0("<h5><b>RNA mat (tsv):</b>",add_help("grn_inte_rna_mat_help"),"</h5>"))),id = "grn_inte_rna_mat_button")),
                                      bsTooltip(id = "grn_inte_rna_mat_help",
                                                title = "Raw count matrix file (tab-separated) of RNA-seq, row names are genes, column names are samples."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(fileInput("grn_inte_peak_mat", HTML(paste0("<h5><b>Peak mat (tsv):</b>",add_help("grn_inte_peak_mat_help"),"</h5>"))),id = "grn_inte_peak_mat_button")),
                                      bsTooltip(id = "grn_inte_peak_mat_help",
                                                title = "Raw peak count matrix file (tab-separated), row names are peaks (format: chr:start-end|geneId|annoType or chr:start-end), column names are samples."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "grn_inte_cor_method", label=HTML(paste0("<h5><b style='color:red;'>Cor method:</b>",add_help("grn_inte_cor_method_help"),"</h5>")), choices=c("pearson", "spearman"), selected = "pearson"))),
                                      bsTooltip(id = "grn_inte_cor_method_help",
                                                title = "Method used to calculate gene-peak correlations, chosen from pearson and spearman."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "grn_inte_cor_threshold", label=HTML(paste0("<h5><b>Cor threshold:</b>",add_help("grn_inte_cor_threshold_help"),"</h5>")),min = 0, max = 1, value = 0.2, step = 0.1))),
                                      bsTooltip(id = "grn_inte_cor_threshold_help",
                                                title = "The correlation threshold used to filter the results."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    # options
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(numericInput(inputId = "grn_inte_dist", label=HTML(paste0("<h5><b style='color:red;'>Distance:</b>",add_help("grn_inte_dist_help"),"</h5>")), min = 0, value = 250000, step = 1))),
                                      bsTooltip(id = "grn_inte_dist_help",
                                                title = "The distance threshold, no matter upstream or downstream."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "grn_inte_seq_type", label=HTML(paste0("<h5><b>Peak seq style:</b>",add_help("grn_inte_seq_type_help"),"</h5>")), choices=c("UCSC", "NCBI", "Ensembl", "none"), selected = "none"))),
                                      bsTooltip(id = "grn_inte_seq_type_help",
                                                title = "The style of peak's chr, chosen from UCSC, NCBI, Ensembl, none (automatic identification). The genome used to generate the peak files should be compatible with TxDb."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "grn_inte_txdb_seqtype", label=HTML(paste0("<h5><b>TxDb seq style:</b>",add_help("grn_inte_txdb_seqtype_help"),"</h5>")), choices=c("UCSC", "NCBI", "Ensembl", "none"), selected = "none"))),
                                      bsTooltip(id = "grn_inte_txdb_seqtype_help",
                                                title = "The style of TxDb's chr, chosen from UCSC, NCBI, Ensembl, none (automatic identification). The genome used to generate the peak files should be compatible with TxDb."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "grn_inte_bg_method", label=HTML(paste0("<h5><b style='color:red;'>BG peak method:</b>",add_help("grn_inte_bg_method_help"),"</h5>")), choices=c("random", "chromVAR", "none"), selected = "random"))),
                                      bsTooltip(id = "grn_inte_bg_method_help",
                                                title = "The method used to generate background peaks for p-value calculation (permutation test), chosen from random, chromVAR, and none (do not calculate p-value)."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    # options
                                    shiny::column(
                                      width = 12,
                                      conditionalPanel(
                                        condition = "input.grn_inte_bg_method != 'none'",
                                        column(3,h5(numericInput(inputId = "grn_inte_bg_num", label=HTML(paste0("<h5><b>BG peak num:</b>",add_help("grn_inte_bg_num_help"),"</h5>")),min = 1, value = 500, step = 1))),
                                        bsTooltip(id = "grn_inte_bg_num_help",
                                                  title = "The number of background peaks used for permutation test."
                                                  ,placement = "top", trigger = "hover"),

                                      ),
                                      column(3,h5(selectInput(inputId = "grn_inte_padj_method", label=HTML(paste0("<h5><b>Padj method:</b>",add_help("grn_inte_padj_method_help"),"</h5>")), choices=c("BH", "holm", "hochberg", "hommel", "bonferroni", "BY", "fdr", "none"), selected = "BH"))),
                                      bsTooltip(id = "grn_inte_padj_method_help",
                                                title = "Method used to adjust p-value, chosen from BH, holm, hochberg, hommel, bonferroni, BY, fdr, none."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(4,h5(checkboxInput("grn_inte_load_data", tags$b("Load Example Data"), TRUE), id = "example_grn_inte_load_button")),
                                      column(4,h5(downloadButton('grn_inte_down_data', tags$b('Download Example Data'), href = "https://showteeth.tech/data/holoReg_example.zip"),id = "example_grn_inte_down_button")),
                                      column(12,h5(actionButton("grn_inte_run", tags$b("Run",id = "grn_inte_run_button"), icon = shiny::icon("paper-plane"))))
                                    ))
                                ),
                                shiny::fluidRow(
                                  shiny::column(
                                    width = 12,
                                    shinydashboard::box(
                                      title = p("Gene-peak correlations (table)", HTML('&nbsp;'), HTML('&nbsp;'),downloadButton(outputId='grn_inte_table_down',label = "Download table",style="padding: 1px 1px 1px 1px;font-size: 60%; ")), status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(style="overflow-x:auto",DT::dataTableOutput('grn_inte_table')))
                                  )),
                                shinydashboard::box(
                                  title = "Plot options",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(numericInput(inputId = "grn_inte_heat_threshold", label=HTML(paste0("<h5><b>Cor threshold:</b>",add_help("grn_inte_heat_threshold_help"),"</h5>")),min = 0, max = 1, value = 0.6, step = 0.1))),
                                      bsTooltip(id = "grn_inte_heat_threshold_help",
                                                title = "The abs(correlation) threshold used to visualize."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "grn_inte_heat_dist", label=HTML(paste0("<h5><b>Distance:</b>",add_help("grn_inte_heat_dist_help"),"</h5>")), min = 0, value = 10000, step = 1))),
                                      bsTooltip(id = "grn_inte_heat_dist_help",
                                                title = "The distance threshold used to visualize, no matter upstream or downstream."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(textInput(inputId = "grn_inte_label_gene", label = HTML(paste0("<h5><b>Label gene:</b>",add_help("grn_inte_label_gene_help"),"</h5>")), placeholder = "OsMH_07G0384500"))),
                                      bsTooltip(id = "grn_inte_label_gene_help",
                                                title = "Genes to label, separated by comma."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(textInput(inputId = "grn_inte_label_peak", label = HTML(paste0("<h5><b>Label peak:</b>",add_help("grn_inte_label_peak_help"),"</h5>")), placeholder = "Chr07:24743939-24744812|OsMH_07G0384500|P"))),
                                      bsTooltip(id = "grn_inte_label_peak_help",
                                                title = "Peaks to label, separated by comma."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(textInput(inputId = "grn_inte_color", label = HTML(paste0("<h5><b>Group color:</b>",add_help("grn_inte_color_help"),"</h5>")), value = "blue,red"))),
                                      bsTooltip(id = "grn_inte_color_help",
                                                title = "The color vector for RNA-seq and peak samples, separated by comma."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(textInput(inputId = "grn_inte_range", label = HTML(paste0("<h5><b>Z-score range:</b>",add_help("grn_inte_range_help"),"</h5>")), value = "-2,2"))),
                                      bsTooltip(id = "grn_inte_range_help",
                                                title = "The Z-score range of the heatmap, separated by comma. -2,2 means min = -2 and max = 2"
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(textInput(inputId = "grn_inte_range_color", label = HTML(paste0("<h5><b>Range colormap:</b>",add_help("grn_inte_range_color_help"),"</h5>")), value = "green,black,red"))),
                                      bsTooltip(id = "grn_inte_range_color_help",
                                                title = "The Z-score range colormap, separated by comma. green,black,red means min Z-score range = green, 0 = black, max Z-score range = red."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "grn_inte_legend_height", label=HTML(paste0("<h5><b>Legend height:</b>",add_help("grn_inte_legend_height_help"),"</h5>")),min = 0, value = 5, step = 1))),
                                      bsTooltip(id = "grn_inte_legend_height_help",
                                                title = "The legend height of heatmap."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(numericInput(inputId = "grn_inte_link_height", label=HTML(paste0("<h5><b>Link length:</b>",add_help("grn_inte_link_height_help"),"</h5>")),min = 0, value = 4, step = 1))),
                                      bsTooltip(id = "grn_inte_link_height_help",
                                                title = "The link length of heatmap when adding label features."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "grn_inte_heat_height", label=HTML(paste0("<h5><b>Heatmap height:</b>",add_help("grn_inte_heat_height_help"),"</h5>")),min = 0, value = 20, step = 1))),
                                      bsTooltip(id = "grn_inte_heat_height_help",
                                                title = "The height of heatmap."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "grn_inte_heat_width", label=HTML(paste0("<h5><b>Heatmap width:</b>",add_help("grn_inte_heat_width_help"),"</h5>")),min = 0, value = 20, step = 1))),
                                      bsTooltip(id = "grn_inte_heat_width_help",
                                                title = "The width of heatmap."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(12,h5(actionButton("grn_inte_plot_run", tags$b("Run",id = "grn_inte_plot_run_button"), icon = shiny::icon("paper-plane"))))
                                    ))
                                ),
                                shinydashboard::box(
                                  title = "Options (adjust plot)",status = "warning",solidHeader = TRUE,collapsible = TRUE,width = NULL,collapsed = TRUE,
                                  shiny::fluidRow(
                                    # Options
                                    shiny::column(
                                      width = 12,
                                      column(6,h5(sliderInput(inputId="grn_inte_height",label="Plot height:", min = 100, max = 2000, value = 500,step=50))),
                                      column(6,h5(sliderInput(inputId="grn_inte_width",label="Plot width:", min = 100, max = 2000, value = 900,step=50)))
                                    )
                                  )),
                                shiny::fluidRow(
                                  shiny::column(
                                    width = 12,
                                    shinydashboard::box(
                                      title = p("Gene-peak correlations (heatmap)",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='grn_inte_plot_down',label = "Download PDF",style="padding: 1px 1px 1px 1px;font-size: 60%; ")),status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(shiny::plotOutput("grn_inte_plot", height=500), align = "center"), style = 'display:block;width:100%;overflow-y: scroll;'
                                    )
                                  )
                                )
        ),
        ############################  * Visualize  ############################
        shinydashboard::tabItem(tabName = "infergrn_inte_viz",
                                shinydashboard::box(
                                  title = "Options",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                  shiny::fluidRow(
                                    # options
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(selectInput(inputId = "grn_inte_viz_gene", label=HTML(paste0("<h5><b>Gene:</b>",add_help("grn_inte_viz_gene_help"),"</h5>")), choices=NULL))),
                                      bsTooltip(id = "grn_inte_viz_gene_help",
                                                title = "Gene used to visualize."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(selectInput(inputId = "grn_inte_viz_peak", label=HTML(paste0("<h5><b>Peak:</b>",add_help("grn_inte_viz_peak_help"),"</h5>")), choices=NULL))),
                                      bsTooltip(id = "grn_inte_viz_peak_help",
                                                title = "Peak used to visualize."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(12,h5(actionButton("infergrn_inte_viz_run", tags$b("Run",id = "infergrn_inte_viz_run_button"), icon = shiny::icon("paper-plane"))))
                                    ))
                                ),
                                shinydashboard::box(
                                  title = "Options (adjust plot)",status = "warning",solidHeader = TRUE,collapsible = TRUE,width = NULL,collapsed = TRUE,
                                  shiny::fluidRow(
                                    # Options
                                    shiny::column(
                                      width = 12,
                                      column(6,h5(sliderInput(inputId="grn_inte_viz_height",label="Plot height:", min = 100, max = 1000, value = 500,step=50))),
                                      column(6,h5(sliderInput(inputId="grn_inte_viz_width",label="Plot width:", min = 100, max = 1000, value = 500,step=50)))
                                    )
                                  )),
                                shiny::fluidRow(
                                  shiny::column(
                                    width = 12,
                                    shinydashboard::box(
                                      title = p("Gene-peak correlation",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='grn_inte_viz_down',label = "Download PDF",style="padding: 1px 1px 1px 1px;font-size: 60%; ")),status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(shiny::plotOutput("grn_inte_viz", height=500), align = "center"), style = 'display:block;width:100%;overflow-y: scroll;'
                                    )
                                  )
                                )
        ),
        ############################  * CRE-target  ############################
        shinydashboard::tabItem(tabName = "infergrn_inte_net",
                                shinydashboard::box(
                                  title = "Options",status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                  shiny::fluidRow(
                                    # options
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(selectInput(inputId = "grn_cret_key", label = HTML(paste0("<h5><b style='color:red;'>Viz key:</b>",add_help("grn_cret_key_help"),"</h5>")), choices= c("Positive", "Negative"), selected = "Positive"))),
                                      bsTooltip(id = "grn_cret_key_help",
                                                title = "The type of results (Type column of integration results) to visualize, chosen from Positive (positive pearson correlation coefficients) and Negative (negative pearson correlation coefficients)."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(textInput(inputId = "grn_cret_subset_peak", label = HTML(paste0("<h5><b>Subset peak:</b>",add_help("grn_cret_subset_peak_help"),"</h5>")), placeholder = "Chr07:24743939-24744812|OsMH_07G0384500|P"))),
                                      bsTooltip(id = "grn_cret_subset_peak_help",
                                                title = "Peak used to extract a subset of the network (A-B, C-D, B-C, setting subset.genes = 'B' can get A-B and B-C), separated by comma."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(textInput(inputId = "grn_cret_subset_gene", label = HTML(paste0("<h5><b>Subset gene:</b>",add_help("grn_cret_subset_gene_help"),"</h5>")), placeholder = "OsMH_07G0384500"))),
                                      bsTooltip(id = "grn_cret_subset_gene_help",
                                                title = "Gene (should match genes in the Near_Gene column) used to extract a subset of the network (A-B, C-D, B-C, setting subset.genes = 'B' can get A-B and B-C), separated by comma."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(textInput(inputId = "grn_cret_label", label = HTML(paste0("<h5><b>Label peak/gene:</b>",add_help("grn_cret_label_help"),"</h5>")), placeholder = "OsMH_07G0384500"))),
                                      bsTooltip(id = "grn_cret_label_help",
                                                title = "Peak/Gene to label, separated by comma. If set to true, show all labels."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    # options
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(selectInput(inputId = "grn_cret_layout", label=HTML(paste0("<h5><b>Layout:</b>",add_help("grn_cret_layout_help"),"</h5>")), choices=c("igraph::layout_randomly", "igraph::layout_in_circle", "igraph::layout_on_sphere", "igraph::layout_with_drl", "igraph::layout_with_fr", "igraph::layout_with_kk", "igraph::layout_with_lgl", "igraph::layout_as_tree", "igraph::layout_nicely"), selected = "igraph::layout_with_fr"))),
                                      bsTooltip(id = "grn_cret_layout_help",
                                                title = "The network layout."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(12,h5(actionButton("grn_cret_viz_run", tags$b("Run",id = "grn_cret_viz_run_button"), icon = shiny::icon("paper-plane"))))
                                    ))
                                ),
                                shinydashboard::box(
                                  title = "Options (advanced)",status = "success",solidHeader = TRUE,collapsible = TRUE,width = NULL, collapsed = TRUE,
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(numericInput(inputId = "grn_cret_ew", label=HTML(paste0("<h5><b>Edge width:</b>",add_help("grn_cret_ew_help"),"</h5>")),min = 0, value = 0.6, step = 0.1))),
                                      bsTooltip(id = "grn_cret_ew_help",
                                                title = "The width of the edge."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(textInput(inputId = "grn_cret_ec", label = HTML(paste0("<h5><b>Edge color:</b>",add_help("grn_cret_ec_help"),"</h5>")), value = "black"))),
                                      bsTooltip(id = "grn_cret_ec_help",
                                                title = "The color of the edge."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "grn_cret_ea", label=HTML(paste0("<h5><b>Edge opacity:</b>",add_help("grn_cret_ea_help"),"</h5>")),min = 0, max = 1, value = 0.8, step = 0.1))),
                                      bsTooltip(id = "grn_cret_ea_help",
                                                title = "The opacity of the eage."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(textInput(inputId = "grn_cret_nc", label = HTML(paste0("<h5><b>Node color:</b>",add_help("grn_cret_nc_help"),"</h5>")), value = "red,blue"))),
                                      bsTooltip(id = "grn_cret_nc_help",
                                                title = "The color vector for CREs and targets, separated by comma."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(textInput(inputId = "grn_cret_ns", label = HTML(paste0("<h5><b>Node size:</b>",add_help("grn_cret_ns_help"),"</h5>")), value = "3,4"))),
                                      bsTooltip(id = "grn_cret_ns_help",
                                                title = "The size vector for CREs and targets, separated by comma."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "grn_cret_na", label=HTML(paste0("<h5><b>Node opacity:</b>",add_help("grn_cret_na_help"),"</h5>")),min = 0, max = 1, value = 1, step = 0.1))),
                                      bsTooltip(id = "grn_cret_na_help",
                                                title = "The opacity of the node."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(numericInput(inputId = "grn_cret_nls", label=HTML(paste0("<h5><b>Node label size:</b>",add_help("grn_cret_nls_help"),"</h5>")),min = 0, value = 2.5, step = 0.5))),
                                      bsTooltip(id = "grn_cret_nls_help",
                                                title = "The size of the node label."
                                                ,placement = "top", trigger = "hover"),
                                      column(3,h5(textInput(inputId = "grn_cret_nlc", label = HTML(paste0("<h5><b>Node label color:</b>",add_help("grn_cret_nlc_help"),"</h5>")), value = "navy"))),
                                      bsTooltip(id = "grn_cret_nlc_help",
                                                title = "The color of the node label."
                                                ,placement = "top", trigger = "hover")
                                    )),
                                  shiny::fluidRow(
                                    shiny::column(
                                      width = 12,
                                      column(3,h5(numericInput(inputId = "grn_cret_nll", label=HTML(paste0("<h5><b>Node label length:</b>",add_help("grn_cret_nll_help"),"</h5>")),min = 0, value = 0.5, step = 0.1))),
                                      bsTooltip(id = "grn_cret_nll_help",
                                                title = "The line length of the node label."
                                                ,placement = "top", trigger = "hover")
                                    ))
                                ),
                                shinydashboard::box(
                                  title = "Options (adjust plot)",status = "warning",solidHeader = TRUE,collapsible = TRUE,width = NULL,collapsed = TRUE,
                                  shiny::fluidRow(
                                    # Options
                                    shiny::column(
                                      width = 12,
                                      column(6,h5(sliderInput(inputId="grn_cret_height",label="Plot height:", min = 100, max = 1000, value = 500,step=50))),
                                      column(6,h5(sliderInput(inputId="grn_cret_width",label="Plot width:", min = 100, max = 1000, value = 500,step=50)))
                                    )
                                  )),
                                shiny::fluidRow(
                                  shiny::column(
                                    width = 12,
                                    shinydashboard::box(
                                      title = p("CRE-target network (plot)",HTML('&nbsp;'),HTML('&nbsp;'),downloadButton(outputId='grn_cret_plot_down',label = "Download PDF",style="padding: 1px 1px 1px 1px;font-size: 60%; ")),status = "primary",solidHeader = TRUE,collapsible = TRUE,width = NULL,
                                      div(shiny::plotOutput("grn_cret_plot", height=500), align = "center"), style = 'display:block;width:100%;overflow-y: scroll;'
                                    )
                                  )
                                )
        )
      )
    )
  ),
  tags$footer(
    tags$div(
      list(
        # hr(),
        br(),
        HTML("<p style='color:white;font-size:20px;'>&copy; 2026 Gaolab @ Institute of Microbiology, Chinese Academy of Sciences | All rights reserved |</p>")
      )
    ),
    style = "position: absolute; width: 100%; text-align: center;background-color: #3B444B;"
  ))
