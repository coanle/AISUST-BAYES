# Data

The data are not distributed with this repository.

Download *Flash Eurobarometer 486 (SMEs, Start-ups, Scale-ups and Entrepreneurship)*, study ZA7637, data file version 2.0.0, in Stata format from the [GESIS Data Archive](https://search.gesis.org/research_data/ZA7637) (free registration required) and save it in this folder as `flash_486.dta`.

`script/01_data_import.R` reads this file and writes the five imputed datasets to `imp_eurobarometro_def.RData` in the same folder.
