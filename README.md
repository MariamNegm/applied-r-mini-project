## Student Tech Habits and Career Preferences (R Mini-Project)

Applied Computing using R, 2026/2027, Faculty of Commerce, Benha University (BIS Program).
Instructor: Dr. Noha Nabawy.

## What it does
Merges two **synthetic** datasets (100 students), runs exploratory analysis, and tests
whether preferred career track is associated with internship completion.

## Key results
- Mean GPA 3.27 (SD 0.39); mean weekly study time 21.5 hours (SD 4.55).
- Median monthly tech spending USD 69.51 (right-skewed).
- Most preferred track: Data Science (34%).
- Internship completion: Data Science 55.9%, AI & ML 40.7%, Cybersecurity 35.0%, Software Engineering 27.8%.
- Chi-square test: χ²(3, N = 99) = 4.58, p = .205, Cramér's V = .22. **Not statistically significant.**

<img width="800" height="480" alt="image" src="https://github.com/user-attachments/assets/f707101e-171e-4987-a280-05024a8bdd81" />


## Run it
1. Download or clone this repository.
2. In RStudio, set the working directory to the project folder
   (Session > Set Working Directory > To Source File Location).
3. Run `source("analysis.R", echo = TRUE)`.

Requires R with the `readr` and `psych` packages (installed automatically if missing).

## Contents
| Path | Description |
|---|---|
| `analysis.R` | Annotated analysis script |
| `data/` | The two course CSV files |
| `figures/` | Charts |
| `outputs/` | Result tables and console log |
