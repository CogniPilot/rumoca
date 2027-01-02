# Rumoca library survey

[GitHub Actions run 53264438824](https://github.com/CogniPilot/rumoca/actions/runs/53264438824) · [`7b57471a21b408929a4b114c5064bbc07f50b091`](https://github.com/CogniPilot/rumoca/commit/7b57471a21b408929a4b114c5064bbc07f50b091)


**Buildings_latest** On the same models as upstream, Rumoca compiled **433/1859** and completed **408/1855** simulations. Local OMC completed 1744/1855. We compared 402 traces. **379/1855 strict-high**. The 95% target is 1763.


Across the full roster, **379 strict-high out of 402 comparisons** across 1879 reported model runs. The comparator skipped 6 and flagged 0 missing traces.

[OpenModelica suite](https://raw.githubusercontent.com/OpenModelica/OpenModelicaLibraryTesting/master/configs/conf.json) · [Results and source revisions](results.json)

Configurations requested **1** · Models in available rosters **1879**. Each library links to its model results. ⚠ marks missing evidence.

**High** counts strict-high trace comparisons. The Rumoca and OMC columns count completed simulations independently. Skipped and missing traces use the comparator's counts. A failed build can prevent comparison before either count applies.

| Library | Results / planned | Compiled | Balanced | Rumoca | OMC | Compared | High | Near | Deviation | Fallback | Skipped | Missing |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| [Buildings_latest](libraries/Buildings_latest.md) | 1879/1879 | 433 | 433 | 408 | 1744 | 402 | 379 | 12 | 11 | 0 | 6 | 0 |
