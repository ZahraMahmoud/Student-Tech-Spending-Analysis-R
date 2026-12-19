# Student Academic Behaviour, Technology Spending & Early Employment Outcomes

A reproducible R statistical analysis of **100 students** examining distributions, monotonic correlations, categorical associations, and group differences in study hours, technology spending, career track, and early employment.

## Key Findings
| Research Question | Method | Result | Takeaway |
| :--- | :--- | :--- | :--- |
| Track × Employment Status | Chi-square + Monte-Carlo *p* | $\chi^2(6, N=100) = 23.60, p < .001, V = .34$ | Significant (medium effect): SWE leads full-time offers (38.9%), Data Science leads part-time (52.9%), Cybersecurity has 0 full-time offers |
| R Proficiency × Study Hours | One-way ANOVA + Tukey HSD | $F(2, 96) = 9.97, p < .001, \eta^2 = .172$ | Significant (large effect): Advanced learners study +5.14 h/week more than Beginners (95% CI [2.34, 7.95]); Kruskal-Wallis agrees ($H(2) = 17.57, p < .001$) |
| Track × Internship Completion | Chi-square | $\chi^2(3, N=99) = 4.58, p = .205, V = .22$ | Not significant |
| Numeric Pairwise Correlations | Spearman + Holm adjustment | Largest $\vert{}\rho\vert{} = .16$, all adj. $p = 1.00$ | No significant monotonic correlations |

## Repository Structure
```text
├── clean_analysis.R                           # Full analysis pipeline (seed = 2026)
├── R_Project.Rproj                            # RStudio project file
├── Student_Career_Preferences_Categorical.csv # Categorical input data
├── Student_Tech_Spending_Numeric.csv          # Numeric input data
├── figures/                                   # Exported ggplot2 & base-R charts
├── outputs/                                   # Summary tables, merged data, session info
├── deliverables/                              # Final report & slide deck
│   ├── R_Project_Report.pdf                   # 9-page written statistical report
│   └── R_Project_Presentation.pptx            # 5-slide executive deck
├── .gitignore                                 # Excludes local R session files
└── README.md                                  # Project overview & reproducibility guide
```

## Deliverables
- **Report:** [`deliverables/R_Project_Report.pdf`](deliverables/R_Project_Report.pdf)
- **Presentation:** [`deliverables/R_Project_Presentation.pdf`](deliverables/R_Project_Presentation.pdf)


*Prepared by Zahra Mahmoud · Introduction to Applied Computing using R (December 2026)*