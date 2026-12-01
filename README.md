**Dataset Download**

The AeroViz dashboard uses two datasets for its analysis. Due to their large file sizes, the datasets are hosted separately on Google Drive.

**Download the datasets here:**

https://drive.google.com/drive/folders/15zrK8qrebWxApRsgJprRnDs8bXyWLADI?usp=sharing 


### Required Datasets

1. Airline_Delay_Cause (1).csv – Primary dataset containing U.S. airline delay statistics and delay causes from 2022–2024.
2. flight_data_2024 (2).csv – Secondary dataset containing flight origin–destination information used for airport connectivity analysis.

### Setup Instructions

1. Download both CSV files from the Google Drive folder.
2. Place both files inside the `data` folder in the AeroViz project directory.
3. Make sure the filenames match those referenced in the R application.
4. Open the project in RStudio.
5. Install the required R packages if they are not already installed.
6. Run `app.R` to launch the AeroViz dashboard.
