# Typhoid Fever and Gastroenteritis in Indonesia’s Health Insurance, 2015-2024

ARC Working Paper No. 7, version 1 (29 November 2026). ARC Research Center, Infectious Disease. ARC Working Papers, Volume 1, Issue 2 (Disease in JKN claims, 2015 to 2024).

- Paper page: https://arcinstitute.or.id/working-papers/7/
- Version 1 PDF: attached to the release [v1](https://github.com/arc-idn/wp-007-gastro-typhoid/releases/tag/v1) (ARC-WP-007-v1.pdf)
- Licences: paper text and tables CC BY 4.0 (`LICENSE-text`), code MIT (`LICENSE`)

## The question

Typhoid and paratyphoid fever and other intestinal infections commonly bring people to care in Indonesia. The national health insurance scheme, Jaminan Kesehatan Nasional (JKN), pays for much of the care. Published studies of typhoid fever in Indonesia draw on surveillance sites and hospital series (Mujiyanto et al., 2025; Punjabi et al., 2013). JKN claims add a nationwide view of recorded care, but diagnosis codes on claims cannot establish laboratory confirmation. The study described care recorded in JKN claims for typhoid and paratyphoid fever and other enteric infections from 2015 to 2024. The eight research questions covered people served, service use across the pandemic years, characteristics of people served, care levels, hospital admissions, recorded outcomes and conditions, hospital payment, and estimate reliability.

<details><summary>Abstract</summary>

Background. Typhoid and paratyphoid fever and other intestinal infections commonly bring people to care in Indonesia. The national health insurance scheme, Jaminan Kesehatan Nasional (JKN), pays for much of the care. Published studies of typhoid fever in Indonesia draw on surveillance sites and hospital series (Mujiyanto et al., 2025; Punjabi et al., 2013). JKN claims add a nationwide view of recorded care, but diagnosis codes on claims cannot establish laboratory confirmation. The study described care recorded in JKN claims for typhoid and paratyphoid fever and other enteric infections from 2015 to 2024. The eight research questions covered people served, service use across the pandemic years, characteristics of people served, care levels, hospital admissions, recorded outcomes and conditions, hospital payment, and estimate reliability.

Methods. The study used the regular 1% sample of BPJS Kesehatan claims and the sample weight to produce weighted national projections. The study defined enteric infections as codes A01 to A09 of the tenth revision of the International Classification of Diseases (ICD-10), without cholera, in any diagnosis field. The three mutually exclusive diagnosis groups were, in order, typhoid and paratyphoid fever (A01), unspecified gastroenteritis (A09) and other specified enteric infections (A02 to A08). The study described people served, primary and hospital care use, admissions, death in hospital, and hospital payment based on the verified amount. The study tested whether findings depended on the definition and weights. The descriptive analysis used claims summary cells and assessed the framework hypotheses by description.

Findings. For 2024, the sample projects 5.59 million people served for an enteric infection and 1.42 million people served for typhoid and paratyphoid fever (25.5%). The number served for typhoid and paratyphoid fever fell from 1.46 million in 2019 to 0.61 million in 2021, then returned to 1.42 million in 2024. Among people served for typhoid and paratyphoid fever, 59.9% are aged 18 to 59 years and 27.9% are aged 5 to 17 years. Of people served for typhoid and paratyphoid fever, 44.9% belong to a subsidised segment, and 52.9% live in West, Central or East Java. The share using hospital care was 51.7% among people served for typhoid and paratyphoid fever, compared with 36.7% among all people served for an enteric infection. An admission for typhoid and paratyphoid fever lasts 3.51 days on average; of the admissions, 13.7% are classed severe, and 0.37% end in a recorded death, compared with 1.39% for unspecified gastroenteritis. Case fatality in hospital is 1.77% at ages 60 years and over and 1.85% in severity category III. Hospital payment for typhoid and paratyphoid fever was IDR 2.01 trillion in 2024, and a higher mean payment per record accounts for the whole rise since 2019. Inpatient records account for 94.7% of hospital payment for enteric infections. Capping weights at the 99th percentile lowers the count of people served for typhoid and paratyphoid fever by 8.9% and leaves diagnosis shares nearly unchanged. Age, sex, membership and province are missing for 61.2% of the 2022 records.

Interpretation. JKN claims describe a large population reaching hospitals for enteric care. Diagnosis codes define the typhoid and paratyphoid fever group, without establishing whether the disease was confirmed. Claims record diagnoses at billing. The 2024 recorded rate is 470.9 people served for typhoid and paratyphoid fever per 100,000 registered members. The rate is 3.4 times the typhoid incidence measured by culture at a Jakarta site, so the coded group probably includes clinically diagnosed fever of other causes. Case fatality in hospital is a lower bound, the payment covers hospital care only, and the totals depend on the largest weights. Laboratory results for a sample of claims, member counts by segment, province and age, and monthly claims would allow a calibrated estimate of confirmed disease, access and the pandemic course.

Keywords: typhoid fever; paratyphoid fever; gastroenteritis; national health insurance; claims data; service utilisation; hospital payment; Indonesia; JKN

</details>

## This repository is the paper

This working paper is published as an open repository. Its text, the code that produces every number in it, and the aggregate tables that passed a disclosure check are here, so anyone can read, rerun, question and improve the analysis. Contributions take the place of peer review: open an issue to report an error or ask a question, or open a pull request with a correction. An ARC editor reviews and merges, and a merged contribution makes its author a co-author of the next version. Each tagged release `vK` is version K of the paper on the ARC website. See `CONTRIBUTING.md`.

## What is in the repository

| Folder | Contents |
|---|---|
| `paper/` | The Quarto source of the paper: `report_gastro_typhoid_EN.qmd` with its chapters in `paper/sections/`, `_quarto.yml` and the reference list. The links `paper/R`, `paper/py` point to the code it runs. |
| `code/` | The analysis code (13 scripts in R, Python, with the style files of the render; 18 files in all). |
| `outputs/` | 1 aggregate tables behind the paper's exhibits that passed the disclosure check below. |
| `.env.example` | The names of the environment variables the code reads (paths and database settings). |

Paths to local folders and names of ARC machines in comments of the code and of the Quarto source were replaced by placeholders or environment variables; the analysis itself is unchanged.

**Not in the repository:** the restricted microdata and every file derived from individual records; 56 tables that did not pass the disclosure check (listed below); figure images, which the render draws again; workbooks that combine many tables; map boundary files; and internal working notes.

## Data access

**BPJS Kesehatan Sample Data (restricted).** The claims come from the BPJS Kesehatan Sample Data (Data Sampel BPJS Kesehatan), a sample of members of Indonesia's national health insurance scheme (JKN) with their primary care (FKTP) and hospital (FKRTL) claims, released by BPJS Kesehatan to registered researchers. Researchers apply to BPJS Kesehatan through its JKN data portal (linked from https://www.bpjs-kesehatan.go.id) or by a written request with a research proposal to the agency's public information office (PPID). The data are released under BPJS Kesehatan's terms of use, so ARC cannot share the files, and no row of them is in this repository.

## How to reproduce the paper

1. Obtain the data through the route above. Keep the files outside this repository, or under `data/`, which git ignores.
2. Install Quarto (1.4 or later); R (4.3 or later) with the packages the code loads (`DBI`, `RPostgres`, `dplyr`, `ggplot2`, `gt`, `jsonlite`, `knitr`, `tidyr`, `writexl`); Python 3 with the modules the scripts import (`bs4`, `matplotlib`, `numpy`, `pandas`); `requirements.txt` lists the versions.
3. Copy `.env.example` to `.Renviron` in the repository folder (or export the variables) and fill in the values.
4. If you work from a PostgreSQL copy of the sample, run the extraction scripts first; they read the connection settings from the `BPJS_DB_*` variables: `code/R/00_extract.R`.
5. Render the paper from the `paper/` folder: `cd paper && quarto render report_gastro_typhoid_EN.qmd`. The header comment of `report_gastro_typhoid_EN.qmd` describes the order of the steps. The render writes the tables behind the exhibits to `paper/outputs/`, which git ignores.
6. Compare the result with the version 1 PDF and with the tables in `outputs/`. If a number differs, open an issue.

On Windows, git may check out the folder links in `paper/` (`paper/R`, `paper/py`) as small text files; copy the folders of the same name from `code/` into `paper/` instead.

**Round 3 suppression.** The published edition carries further suppression from the third independent disclosure review (29 November 2026) that the paper source does not make by itself: cells withheld so that a small cell cannot be recovered by subtraction, groups merged, sentences reworded, and figure bars and labels removed. After every render, `paper/disclosure/round3/apply_round3.py` applies these edits to the rendered page, before the disclosure gate (`paper/_quarto.yml`). A rerun reproduces the published exhibits only through these steps. The step fails closed: if the rerun's page no longer matches the page the suppression was written for, the render stops and the page is renamed `<name>.NOT-FOR-PUBLICATION.html`. Nothing from a rerun is republished without that review: compare the page with the published version at https://arcinstitute.or.id/working-papers/7/ and update the suppression first.

## Disclosure control in the code

No count of people, claims, episodes or deaths under 10 may reach the paper, and the code enforces the rule each time
the paper is rendered, not only in this version:

- `code/R/sdc.R` is sourced by the number register: a registered count of 1 to 9 prints as "fewer than 10" in the text
  (numbers that are not counts of people, such as medians of days or numbers of checks, are listed in `SDC_KEEP`), and
  `sdc_fold()` folds the categories of a bar chart that hold fewer than 10 into a larger category;
- `paper/disclosure/gate.py` runs after every render (post-render step in `paper/_quarto.yml`). In every table it
  writes a count under 10 as `<10`, a value computed from it as `n<10`, and a further cell as `withheld` where a total
  or another printed number would reveal the hidden count by subtraction; it then stops the render with an error when a
  count under 10 is still written in the text or in a figure label. The phrases it accepts (proportions, category labels,
  definitions) are listed in `paper/disclosure/allow.json`;
- `.github/workflows/disclosure.yml` runs the same gate on every push and pull request (`gate.py --tree .`).

The gate needs Python 3 with `beautifulsoup4` (`pip install -r paper/disclosure/requirements.txt`).

## Disclosure check of the tables

Every table of the analysis was checked before it entered `outputs/`, and anything the check could not verify was left out. A table is kept only when it holds aggregates, with no row-level or person-level column; when every row that carries a number also carries the raw number of people it describes and that number is 10 or more; when every count cell is 10 or more; when no share implies a group of fewer than 10 people; and when no cell can be recovered by subtracting it from a total or from another published number of the paper or of another table.

<details><summary>Tables in outputs/ (1)</summary>

- `outputs/framework_fig1.csv`

</details>

<details><summary>Tables available on request under the data owner's terms (56)</summary>

These tables were withheld because the check could not verify them; they are available on request under the data owner's terms (partnership@arcinstitute.or.id).

- `A01.csv`
- `A02.csv`
- `A03.csv`
- `A04.csv`
- `A05.csv`
- `A06.csv`
- `B01.csv`
- `B02.csv`
- `B03.csv`
- `B04.csv`
- `C01.csv`
- `C02.csv`
- `C03.csv`
- `C04.csv`
- `D01.csv`
- `D02.csv`
- `D03.csv`
- `D04.csv`
- `D05.csv`
- `E01.csv`
- `E02.csv`
- `E03.csv`
- `E04.csv`
- `E05.csv`
- `F01.csv`
- `F02.csv`
- `F03.csv`
- `F04.csv`
- `G01.csv`
- `G02.csv`
- `H01.csv`
- `H02.csv`
- `H03.csv`
- `H04.csv`
- `H05.csv`
- `H06.csv`
- `H07.csv`
- `I01.csv`
- `I02.csv`
- `I03.csv`
- `I04.csv`
- `I05.csv`
- `INDEX.csv`
- `Q01.csv`
- `Q02.csv`
- `Q03.csv`
- `Q04.csv`
- `Q05.csv`
- `Q06.csv`
- `Q07.csv`
- `Q08.csv`
- `T11.csv`
- `T12.csv`
- `T13.csv`
- `T14.csv`
- `_numbers.csv`

</details>

## How to cite

ARC Research Center, Infectious Disease (2026). *Typhoid Fever and Gastroenteritis in Indonesia’s Health Insurance, 2015-2024* (ARC Working Paper No. 7, version 1). ARC Institute. https://arcinstitute.or.id/working-papers/7/

`CITATION.cff` holds the same reference in a form GitHub and reference managers read.

## Licences

The code in `code/` is released under the MIT licence (`LICENSE`). The paper text in `paper/` and the tables in `outputs/` are released under the Creative Commons Attribution 4.0 International licence (`LICENSE-text`). The data themselves belong to their owners and are not covered by either licence.
