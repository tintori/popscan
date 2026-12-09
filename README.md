# popscan

R package for processing scanner image timecourse data into population growth data, curves, stats, and plots.
Example Workflow

## Before collecting data:
### 1. Make a meta data table and layout

```r
make_exp_design(strains = c("hf000", "hf025", "hf050", "hf075", "hf100"),
                conditions = c("0uM", "100uM"),
                rep_num = 9,
                output_path = "~/path/to/experiment_name",
                seed = 1,
                exp_prefix = "N2_CB4856_chrom_sub_cisp")
```

## After collecting data:
### 2. Import meta data table and add raw image file info

```r
meta <- cleanMeta(in.table = "~/path/to/experiment_name_meta.csv",
          scandir = "/path/to/test_scan_data_folder/")
```

### 3. Make crop coordinates

```r
meta_w_ccs <- drawCrops(exp.design = meta,
                        save.to.file = "~/path/to/exp/output/meta_w_crop_coords.txt")
```

### 4. Crop images

```r
cropRawImages(exp.design = meta_w_ccs)
```

### 5. Transform images to histograms of pixel intensity

```r
pixelTables(exp.design = meta_w_ccs)
```

### 6. Reduce each image to a single standard deviation value

```r
meta_cc_sd <- growthCurves(exp.design = meta_w_ccs,
             save.to.file = "~/path/to/exp/output/meta_w_crop_coords.txt")
```

### 7. Calculate endpoint for each plate

```r
meta_cc_sd_tts <- timeToStarve(sd.table = meta_cc_sd, inspect.each = T,
                               save.to.file = "~/path/to/exp/output/meta_w_tts.txt")
```

## Plotting your results:

The above is a totally reasonable stopping point, where you will have a table with the amount of time each culture took to starve. If you want to plot these data yourself, do so with this table. If you want to use some pre-build plotting functions, continue

### 8. Make plots of traces (growth curves)

```r
plotTraces(sd.table = meta_cc_sd, meta.tts = meta_cc_sd_tts,
           save.to.folder = "~/path/to/exp/output/plot_traces")
```

### 9. Make plots of ratios (sensitivity scores)

```r
plotRatios(sd.table = meta_cc_sd, meta.tts = meta_cc_sd_tts,
    save.to.folder = "~/path/to/exp/output/plot_ratios")
```
