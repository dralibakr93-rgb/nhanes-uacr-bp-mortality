# NHANES UACR and mortality analysis

The [analysis folder](analysis-v2/) contains the code and documentation for the study of UACR and mortality across blood-pressure and treatment states in NHANES 1999–2018. The analytic cohort includes 29,990 participants and 3,446 deaths.

From the repository root, run

```sh
cd analysis-v2
Rscript run_all.R
Rscript code/99_verify_outputs.R
```
