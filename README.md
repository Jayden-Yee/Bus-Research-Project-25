# Morning Rise: Route 25 6:12 AM Bus Arrival Delay Analysis
## **Click to View Live Website:** [Bus research project](https://jayden-yee.github.io/Bus-Research-Project-25/)

Conducted an observational study using self-collected transit data to evaluate how operational and environmental factors affect morning bus arrival times for the 25 bus to UBC scheduled for 6:12 AM at the nearest bus stop to my house to better predict when to leave it.

## Repository Structure

```text
├── bus_data_files/
│   ├── data/                    # Raw and cleaned CSV datasets
│   ├── output/                  
│   ├── quant_profiling/app.R    # Interactive Shiny profiling app for quantitative and temporal variables
│   ├── Initial data profiling.R # Script to automate collection of some aspects of initial data profiling
│   ├── data_cleaning.R          # Script to clean raw bus data and write the cleaned data to file
│   └── Bus time arrival.R       # Script for the end-to-end data analysis workflow
├── bus_project_website/         # Quarto website source (*.qmd, _quarto.yml, styles.scss, charts/, shinylive extension)
└── docs/
