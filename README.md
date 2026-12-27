
# Machine Learning-Assisted Student Team Formation

This project explores how machine learning and statistical analysis can support the formation of balanced student teams based on technical, finance, sustainability and communication skills.

It was developed as part of the Machine Learning and AI in Sustainable Finance course.

## Methods

- Synthetic data generation and data preprocessing
- Exploratory data analysis and correlation analysis
- Decision tree classificationa
- Random forest classification
- K-means clustering
- Skill-based team allocation
- Interactive dashboard development using R Markdown

## Key Findings

The analysis identified three complementary student profiles:

- **Quant-heavy:** Programming, machine learning and statistics.
- **Finance/ESG:** Finance and sustainability knowledge.
- **Communicators:** Communication and data visualisation.

Using these profiles, the proposed allocation method formed 11 teams of four students, each covering all three profiles.

## Tools

R, ggplot2, rpart, randomForest, factoextra, cluster, Plotly and R Markdown.

## Reproducibility

The analysis uses a fixed random seed (20) to support reproducibility. The repository includes the R code, synthetic dataset, figures, numerical results and interactive dashboard.

## Limitations

The dataset is synthetic and represents self-assessed skills rather than verified competencies. The findings demonstrate the proposed methodology and should not be generalised to actual student populations. Cross-validation requires further verification.

## Future Development

Extend the framework using mathematical optimisation, alternative team allocation methods and larger simulation experiments.
