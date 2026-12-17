# PS530_Forbes_Lederman_Replication
Replication and extension of Forbes and Lederman (2009) for PS 530 Final Paper

Author: Haejin Choi  

## Data
The original replication data are available at:
https://doi.org/10.3886/E113335V1
Download the original replication package, extract its contents into a folder named Replication Package_Raw, and arrange the local folders as shown below.
```text
Final Paper/
├── Replication Package_Raw/
│   └── 20051176_data/
│       └── 20051176_data_main/
└── PS530_Forbes_Lederman_Replication/
    └── Forbes_Lederman_Replication_HaejinChoi.R
```

## Instruction

Open R or RStudio, set the working directory to the repository folder, and run:

```r
install.packages(c("haven", "dplyr"))
source("Forbes_Lederman_Replication_HaejinChoi.R")
```

Tested using R version 4.6.1.
