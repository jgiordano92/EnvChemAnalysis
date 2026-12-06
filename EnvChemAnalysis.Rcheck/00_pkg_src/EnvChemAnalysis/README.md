<<<<<<< HEAD
# Environmental-Chemical-Database-Summary-and-Analysis
=======
# Environmental-Chemical-Database-Assessment


This R package is developed to be used by pesticide residue scientists working from a specific data storage template.
The example dataset has been anonymizid for proprietary reasons, but the dataset in the "Data" folder is a real dataset from my company.
This package is capable of analyzing, summarizing, and visualizing large datasets very efficiently.

The package has 6 parts:

01_Import the database 
02_Clean the database
  Optimized functionality for later analysis steps
03_Standardize the crop names and convert country to continent
  Additional cleaning step. This step is tailored to the dataset in the data folder, but will need updating if additional countries or crop names are included in the source database
04_Convert cleaned and standardized dataset to S3
  Convers data to S3
05_Summarize the S3 dataset by crop
  Presents summary of residue data by crop with standard summary statistics
06_Residue_Data_Visualization
  Gives up to 6 graphs per crop showing various relationships between variables and residue concenration.
  
AI statement:
  For steps 01 - 04, I wrote the draft code and attempted troubleshooting myself. I used Copilot to troubleshoot if I was not able to resolve bugs.
  For step 05 and 06, I used a prompt for Copilot to write the first draft. I scrutinized the code line by line to ensure it was performing the analysis how I wanted, making many revisions. I consulted AI to explain when I did not understand a line of code
>>>>>>> bf0352a (Updated description and ReadME)
