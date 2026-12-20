**AI-based management and European workers: a re-analysis of Special Eurobarometer 554**
This project re-analyses the Eurobarometer 101.4 survey (Special Eurobarometer 554, "Artificial Intelligence and the future of work", fieldwork April–May 2024 by Verian) in R. It does three things:

1. Checks the data for routing, weighting and coding issues.
2. Reproduces the official results: every figure checked matches the official report to within one percentage point.
3. Goes beyond the report by linking workers' experience of AI-based management (QB7) to their attitudes towards AI at work (QB5), their opinion of those same uses (QB8) and the rules they support (QB11).

A full description of the methods and results is in the methods and findings note.

Author: Eleonora Volpe · R 4.6.2 · haven, labelled, survey, srvyr, tidyverse, scales, broom

**Key findings**
1. Attitudes vary widely across Europe. 62% of Europeans view robots and AI at work positively, from 85% in Denmark to 47% in Portugal.
2. Among workers, occupation matters most. Managers are 17.7 points more likely than manual workers to view AI at work positively, holding age, gender, education, financial situation, workplace size, sector and country constant. Most of the raw education and income gaps disappear once these are taken into account.
3. Experience goes with acceptance. Compared with similar workers who are not exposed, workers whose workplace uses digital tools for 1–2 management activities (hiring, allocating tasks, scheduling, monitoring, assessing performance) are 9.5 points more likely to view AI at work positively, and those exposed to 3–5 activities 19.6 points more likely.
4. Workers view the uses they experience more positively. For each activity, exposed workers view that same use 21–36 points more positively than comparable unexposed workers. Monitoring nevertheless remains the least accepted use in both groups.
5. Exposed workers want AI governed, not restricted. The share calling each rule at least "important" rises with exposure for every rule, with involving workers in decisions rising most (75% → 90%). But the share calling restrictive rules "very important" falls (limiting monitoring: 40% → 30%), while strong support for process rules, such as transparency and worker involvement, stays stable.

**Figures**

Attitudes by country (QB5)

QB5 by country

Attitudes by group (QB5)

QB5 by group

Who is positive among workers: regression results

QB5 regression

Exposure to AI-based management and attitudes

Exposure regression

Experience vs opinion of the same use (QB7 × QB8)

Experience vs opinion


**Limitations**
1. Cross-sectional data: all results are associations, not causal effects.
2. Exposure is self-reported and depends on workers noticing the technology.
3. Confidence intervals assume simple random sampling, because sampling points are not released, so they are somewhat too narrow.
4. Logit models would be a natural robustness check for the linear probability models.

**Sources**
1. European Commission (2025). Eurobarometer 101.4 (2024). GESIS, Cologne. ZA8844, version 1.0.0. https://doi.org/10.4232/1.14471
2. European Commission, DG EMPL (2025). Artificial intelligence and the future of work – Eurobarometer report. Publications Office of the European Union. https://data.europa.eu/doi/10.2767/8591026
