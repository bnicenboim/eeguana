# Select independent components (or sources) to keep.

This function will transform the channels according to the independent
components that are kept or removed.

## Usage

``` r
eeg_ica_keep(.data, ...)
```

## Arguments

- .data:

  An eeg_ica_lst object

- ...:

  Components to keep from the mixing matrix of the ICA transformation.
  See [dplyr::select](https://dplyr.tidyverse.org/reference/select.html)
  and
  [tidyselect::select_helpers](https://tidyselect.r-lib.org/reference/language.html)
  for details.

## See also

Other preprocessing functions:
[`eeg_baseline()`](https://bruno.nicenboim.me/eeguana/reference/eeg_baseline.md),
[`eeg_downsample()`](https://bruno.nicenboim.me/eeguana/reference/eeg_downsample.md),
[`eeg_ica()`](https://bruno.nicenboim.me/eeguana/reference/eeg_ica.md),
[`eeg_rereference()`](https://bruno.nicenboim.me/eeguana/reference/eeg_rereference.md),
[`eeg_segment()`](https://bruno.nicenboim.me/eeguana/reference/eeg_segment.md),
[`filt`](https://bruno.nicenboim.me/eeguana/reference/filt.md)

Other ICA functions:
[`eeg_browse()`](https://bruno.nicenboim.me/eeguana/reference/eeg_browse.md),
[`eeg_ica()`](https://bruno.nicenboim.me/eeguana/reference/eeg_ica.md),
[`eeg_ica_cor_tbl()`](https://bruno.nicenboim.me/eeguana/reference/eeg_ica_cor_tbl.md),
[`eeg_ica_show()`](https://bruno.nicenboim.me/eeguana/reference/eeg_ica_show.md),
[`eeg_ica_summary_tbl()`](https://bruno.nicenboim.me/eeguana/reference/eeg_ica_summary_tbl.md),
[`eeg_ica_var_tbl()`](https://bruno.nicenboim.me/eeguana/reference/eeg_ica_var_tbl.md),
[`plot_components()`](https://bruno.nicenboim.me/eeguana/reference/plot_components.md)

## Examples

``` r
# For demonstration only, since ICA won't converge
# Suppressing an important warning:
suppressWarnings(data_faces_10_trials %>%
  eeg_ica(-EOGH, -EOGV, -M1, -M2, .method = fast_ICA, .config = list(maxit = 10))) %>%
  eeg_ica_keep(-ICA1)
#> # ICA is being done using fast_ICA...
#> # ICA finished in 9 iterations. With a tolerance of 0.938927. (Maximum expected tolerance: 1e-06.)
#> # ICA took 0.39 secs
#> # EEG data:
#> 
#> # Signal table:
#>          .id      .sample           Fp1           Fpz           Fp2
#>        <int> <sample_int> <channel_dbl> <channel_dbl> <channel_dbl>
#>     1:     1        15000     -36.33057     -5.496818     -8.651884
#>     2:     1        15001     -31.80818    -13.484339     -7.448677
#>     3:     1        15002     -28.47444    -18.372477     -4.453908
#>     4:     1        15003     -28.21678    -18.960227     -2.165525
#>     5:     1        15004     -30.28488    -17.419485     -0.481601
#>    ---                                                             
#> 43325:     1        58324     -18.77027    -13.564580     -9.522397
#> 43326:     1        58325     -19.31059    -13.047949     -9.147278
#> 43327:     1        58326     -18.58038    -13.567797     -9.797314
#> 43328:     1        58327     -16.76223    -14.445762    -10.984565
#> 43329:     1        58328     -15.28362    -14.914103    -11.561205
#>                   F7            F3            Fz            F4            F8
#>        <channel_dbl> <channel_dbl> <channel_dbl> <channel_dbl> <channel_dbl>
#>     1:    -7.7965476    -11.645714    -0.4765245     3.5328071      3.686438
#>     2:    -0.5196444    -10.942178    -4.2935115     0.2102378      6.107548
#>     3:     5.8427113     -7.910238    -7.0238919    -2.3008262      7.150882
#>     4:     8.1532093     -6.403988    -7.9816026    -2.2685519      6.737465
#>     5:     7.6450132     -5.586311    -7.2665407    -0.9763462      7.217179
#>    ---                                                                      
#> 43325:     1.1961665     -9.513055    -7.2083566    -5.7684787     -9.577795
#> 43326:     0.2457772     -8.590084    -6.3459053    -4.3075407     -9.071999
#> 43327:    -0.1629754     -8.591280    -5.8557584    -3.3622814     -8.033889
#> 43328:    -0.1985314     -9.049161    -6.0286970    -2.5212819     -6.713600
#> 43329:    -0.1072640     -9.239767    -6.0664290    -1.9945610     -5.496829
#>                  FC5           FC1           FC2           FC6            M1
#>        <channel_dbl> <channel_dbl> <channel_dbl> <channel_dbl> <channel_dbl>
#>     1:    -0.1241545    -9.0400861     0.2135558    18.2321735    -1.8668146
#>     2:     1.8241095    -9.7629804    -4.4300783     2.6224299    -3.2960243
#>     3:    -2.8751818    -7.5238295    -8.1146597    -6.6825847    -3.7450671
#>     4:    -8.1745620    -6.9785991    -9.6345945    -5.8507946    -3.7946916
#>     5:    -5.9462244    -7.0597245    -8.8495902    -0.4565338    -3.2719884
#>    ---                                                                      
#> 43325:    -4.7234136    -0.2695235    -2.5137156   -10.1208048     0.8050708
#> 43326:    -6.7155135     0.7444958    -1.1385601    -8.1401115     0.9832335
#> 43327:    -5.3568364     1.1268156    -0.6279150    -6.3700426     1.2051768
#> 43328:    -1.1931153    -0.1832901    -1.1061982    -5.0970623     1.4103985
#> 43329:     3.9294463    -1.7456502    -1.5156579    -4.6510130     1.1627738
#>                   T7            C3            Cz            C4            T8
#>        <channel_dbl> <channel_dbl> <channel_dbl> <channel_dbl> <channel_dbl>
#>     1:    -16.332321  -10.20700402   -14.3704523    7.67883779   -23.8082312
#>     2:     -8.815549   -9.81712087   -14.4070183    2.72735075    -4.6983731
#>     3:     -4.393433   -3.68500328   -13.0445277   -0.31056172    11.8796743
#>     4:     -8.716177    0.06007614   -14.5787892   -0.92916216    11.9639988
#>     5:    -14.105199   -0.15176161   -16.4111146   -0.05841497     5.2671904
#>    ---                                                                      
#> 43325:      1.191007    2.41414798    -2.3204894   -6.60544638    -4.4181336
#> 43326:      1.451298    3.82179794    -0.6410646   -4.72211932    -4.1924291
#> 43327:      1.773751    4.11057427     0.5549369   -3.44889128    -0.2321206
#> 43328:      1.982516    1.44331584    -0.2156560   -3.99154372     4.2705495
#> 43329:      1.905490   -2.20179805    -1.7130479   -4.44540017     6.2619188
#>                   M2           CP5           CP1           CP2           CP6
#>        <channel_dbl> <channel_dbl> <channel_dbl> <channel_dbl> <channel_dbl>
#>     1:     1.8668146    -1.3634003    -17.928535     -9.474869      7.057669
#>     2:     3.2960243    -2.6605154    -17.720642    -10.105929     10.111772
#>     3:     3.7450671     0.2827328    -14.258825     -8.340500     14.052685
#>     4:     3.7946916     4.7318974    -13.635432     -8.728381     16.441910
#>     5:     3.2719884     7.5433620    -14.611996    -10.007517     14.649551
#>    ---                                                                      
#> 43325:    -0.8050708     5.3846645      3.445574     -6.164083    -13.263670
#> 43326:    -0.9832335     5.4903991      4.739022     -4.282847    -10.314549
#> 43327:    -1.2051768     5.0628642      5.309418     -3.001241     -7.606867
#> 43328:    -1.4103985     3.2788758      3.628182     -3.936110     -6.938851
#> 43329:    -1.1627738     1.4578573      1.356650     -5.395897     -6.763728
#>                   P7            P3            Pz            P4            P8
#>        <channel_dbl> <channel_dbl> <channel_dbl> <channel_dbl> <channel_dbl>
#>     1:     0.8634880     -6.789563   -12.7397406     -5.620302   -12.3909192
#>     2:     0.4577991     -9.188724   -13.8098299     -4.889294    -6.5154681
#>     3:     2.0967541     -7.562307   -12.3610913     -2.715846    -0.8718784
#>     4:     4.3504609     -6.251115   -13.3871840     -2.672486    -0.4060562
#>     5:     5.4879704     -5.869842   -15.0481435     -4.654434    -4.0556856
#>    ---                                                                      
#> 43325:     7.9871870      3.798181    -1.8011948     -8.920992   -10.3744963
#> 43326:     7.2756799      4.073278    -0.4041226     -6.998460    -8.6319201
#> 43327:     5.2769966      3.613883     0.6567378     -4.940403    -5.6298826
#> 43328:     2.9306710      1.003107    -0.4890376     -4.532842    -3.5753774
#> 43329:     1.4725173     -1.782452    -2.3894330     -4.927447    -2.9841146
#>                  POz            O1            Oz            O2          EOGV
#>        <channel_dbl> <channel_dbl> <channel_dbl> <channel_dbl> <channel_dbl>
#>     1:   -15.5474399   -12.8446667   -16.3901393   -15.7300070    -205.85693
#>     2:   -14.8817868   -10.4063079   -12.7990367   -11.5279839    -214.15259
#>     3:   -12.5564114    -7.2318954    -9.1571792    -7.5903166    -220.57965
#>     4:   -13.2340253    -6.2559594    -9.5379295    -8.0208868    -218.24934
#>     5:   -15.5028578    -8.4474077   -13.9870358   -12.6029594    -217.16670
#>    ---                                                                      
#> 43325:    -2.5452892     2.9125588    -3.7323249    -7.3200045      18.41424
#> 43326:    -1.1542094     2.8083264    -2.5341477    -5.5480408      19.22052
#> 43327:     0.2891072     1.9607513    -0.9392323    -2.5790540      19.74028
#> 43328:    -0.1585205     0.4091903    -0.3784186    -0.5276809      19.20309
#> 43329:    -1.4928711    -0.5477966    -0.6372058    -0.3041685      18.72752
#>                 EOGH
#>        <channel_dbl>
#>     1:    164.320831
#>     2:    158.389755
#>     3:    157.559784
#>     4:    162.165161
#>     5:    168.559723
#>    ---              
#> 43325:      6.434383
#> 43326:      7.837689
#> 43327:      8.659687
#> 43328:      8.609533
#> 43329:      8.829977
#> 
#> ## Events table:
#>        .id        .type .description     .initial       .final .channel
#>      <int>       <char>       <char> <sample_int> <sample_int>   <char>
#>   1:     1 Bad Interval  Bad Min-Max        15000        15128      FC6
#>   2:     1 Bad Interval  Bad Min-Max        15000        15146       F8
#>   3:     1 Bad Interval  Bad Min-Max        15000        15142      Fp1
#>   4:     1 Bad Interval  Bad Min-Max        15000        15132      Fp2
#>   5:     1 Bad Interval  Bad Min-Max        15000        15140      Fpz
#>  ---                                                                   
#> 540:     1 Bad Interval  Bad Min-Max        55058        55400      Fpz
#> 541:     1 Bad Interval  Bad Min-Max        55077        55314       F8
#> 542:     1     Stimulus         s130        56380        56380     <NA>
#> 543:     1     Stimulus          s70        56750        56750     <NA>
#> 544:     1     Stimulus         s130        58328        58328     <NA>
#> 
#> # ICA:
#> # Component_names:ICA2, ICA3, ICA4, ICA5, ICA6, ICA7, ICA8, ICA9, ICA10, ICA11, ICA12, ICA13, ICA14, ICA15, ICA16, ICA17, ICA18, ICA19, ICA20, ICA21, ICA22, ICA23, ICA24, ICA25, ICA26, ICA27, ICA28, ICA29, ICA30
#> # Channels_used: Fp1, Fpz, Fp2, F7, F3, Fz, F4, F8, FC5, FC1, FC2, FC6, T7, C3, Cz, C4, T8, CP5, CP1, CP2, CP6, P7, P3, Pz, P4, P8, POz, O1, Oz, O2
#> 
#> # Segments table:
#>      .id .recording segment
#>    <int>     <char>   <int>
#> 1:     1 faces.vhdr       1
```
