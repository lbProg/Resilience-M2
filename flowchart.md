# Flowchart of data processing, analyses and results

```mermaid
flowchart TD
  env1["Wimereux environmental data
  (Somlit_export_hydro_20260122_115800.csv)"]
  env2["Correct pH by removing 0.2
  units before 2021-09-07"]
  env3["Keep SOMLIT quality codes 2, 3, 6, 7"]
  env4["Wimereux environmental data
  (wimereux_env.csv)"]
  env5["Select Point C - surface
  Keep O, S, SIOH, NH4, PO4, PHEO, pH
  Compute monthly mean"]
	env6["Gravelines environmental data
  (Q2_IGA_GravA_ENV_SEANOE.csv)"]
	env7["Keep T, chla, NO3
	Compute monthly mean"]
	env8["Join variables by keeping Graveline dates"]
  env9["Impute missing data (package missMDA)"]

  env1 --> env2 --> env3 --> env4 --> env5
  env6 --> env7
  env5 & env7 --> env8 --> env9
```