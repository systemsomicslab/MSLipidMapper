# LIPID MAPS class annotation data

| File | Content | Source / licence |
|---|---|---|
| `lmsd_lipid_index.tsv.gz` | One row per LMSD record: LM_ID, InChIKey, abbreviation, Goslin-normalised species and molecular species names, LIPID MAPS category / main class / sub class / level-4 class codes | Derived from the LIPID MAPS Structure Database (LMSD), CC BY 4.0 |
| `lmsd_classes.csv` | LIPID MAPS classification codes and names | Derived from LMSD, CC BY 4.0 |
| `lipidmaps_to_pathway_class.csv` | LIPID MAPS classification code -> MS-LipidMapper pathway node class (MS-DIAL ontology name) | Curated for MS-LipidMapper |

## Attribution

`lmsd_lipid_index.tsv.gz` and `lmsd_classes.csv` contain data adapted from the
**LIPID MAPS® Structure Database (LMSD)**, © LIPID MAPS®,
<https://www.lipidmaps.org/databases/lmsd>, licensed under the
[Creative Commons Attribution 4.0 International licence (CC BY 4.0)](https://creativecommons.org/licenses/by/4.0/).

Changes: the LMSD SDF export (`LMSD.sdf.zip`, last updated 2026-11-30) was
reduced to the identifier and classification fields listed above, and lipid
abbreviations / names were normalised with Goslin (rgoslin). Structures and
all other fields were removed.

Please cite LIPID MAPS when you use these annotations; see
<https://www.lipidmaps.org> for the current citation guidance.

## Rebuilding

Download `LMSD.sdf.zip` from <https://www.lipidmaps.org/databases/lmsd/download>, then
from the package root:

```sh
Rscript scripts/build_lipidmaps_index.R path/to/LMSD.sdf.zip
Rscript scripts/update_pathway_lipidmaps_ids.R   # refresh LipidMAPS_ID of pathway map nodes
```
