# The Shiny application of [holoReg](https://github.com/showteeth/holoReg)

To run this application, please install [holoReg](https://github.com/showteeth/holoReg) first.

<mark>**A demo instance is available at [holoRegShiny](https://yabean.shinyapps.io/holoregshiny/).**</mark>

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

There are two ways to run the Shiny application: **Docker image** and **command line**.

### Docker image

```bash
# pull the image
docker pull soyabean/holoregshiny:0.4.1 # small size, without the Human and Mouse Data Libraries required by BART (https://github.com/zanglab/bart2)
# docker pull soyabean/holoregshiny:0.4.2 # full size

# run the image
docker run --rm -p 3838:3838 holoregshiny:0.4.1
# docker run --rm -p 3838:3838 holoregshiny:0.4.2 # full size
```

After running the above codes, open browser and enter `http://localhost:3838/`. The Shiny application is ready to use.

<hr />

### Command line

Clone the codes:
```bash
git clone git@github.com:showteeth/holoRegShiny.git
```

Open R and run:
```r
shiny::runApp('/path/to/holoRegShiny')
```

<hr />

## Contact
For any question, feature request or bug report please write an email to `songyb0519@gmail.com`.

<hr />

