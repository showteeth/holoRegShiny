# The Shiny application of [holoReg](https://github.com/showteeth/holoReg)

To run this application, please install [holoReg](https://github.com/showteeth/holoReg) first.

## File structure

* `examples` folder: contains all example datasets used.
  * **Count-based data**: 
    * **Load data**: `debchip_count.txt` and `debchip_meta.txt` (**RNA-seq via Upload**); `atac_rawCount_noAnno.txt` and `atac_meta.txt` (**ATAC-seq via Upload**); `debchip_GEO_meta.txt` (**RNA-seq metadata via GEO**).
    * **GSEA**: `m5.go.bp.v2022.1.Mm.entrez.gmt`
    * **Utils**: `debchip_count.txt` and `debchip_meta.txt` (**ID conversion** and **Normalization**); `fea_viz.xlsx` (**Enrichment plot**).
  * **Peak-based data**: `debchip_peaks.bed`.
  * **InferTFs (RNA-seq)**: 
    * **TF enrichment**: `TF_enrichment_genes.txt` and `TF_enrichment_control_genes.txt` (for `TFEA.ChIP` only).
    * **Motif enrichment**: `Genes_for_motif_enrichment_and_targets.txt`.
  * **InferTargets (RNA-seq)**: `Genes_for_motif_enrichment_and_targets.txt`.
  * **InferGRN (RNA-seq)**: 
    * **Preprocessing**: `GRN_RNA_meta.txt` and `GRN_RNA_rawCount_symbol.txt`.
    * **GENIE3/ARACNeAP**: `GRN_RNA_TF.txt`.
  * **InferTFs (ATAC-seq)**: 
    * **Motif enrichment**: `atac_da_res.xlsx`.
    * **Differential deviation**: `atac_meta.txt` and `atac_rawCount.txt`.
    * **TF-CRE network**: `atac_UpPeak.txt`.
  * **InferTargets**: `debchip_da_res.xlsx` and `debchip_chip_anno.xlsx` (**FixedCutoff**); `BETA_da_res.xlsx`, `BETA_peaks.xlsx`, and `c_elegans.PRJNA13758.WS245.annotations.used.gtf` (**DistanceWeighted**).
  * **InferTFs**: `rna_da_res.xlsx` and `atac_da_res.xlsx`.
  * **InferGRN**: `InteGRN_rna_rawCount.txt` and `InteGRN_atac_rawCount.txt`.
* `scripts` folder: contains all scripts used.
* `www` folder: contains all images and logos used.
* `server.R` and `ui.R`: contain codes used to generate the Shiny application.

<hr />

## Usage



