# lidar-class-n-segment
A collection of scripts to aid in lidar point classification and tree segmentation from lidar point clouds. Scripts and workflows have been sourced from open data sources and updated with the assistance of Google Gemini (Gemini 4 Hydrogen).

This data will be fed into an ArcGIS SDK for JavaScript app, for resident use. The web app repo is found [here.](https://github.com/de-vlaminck/participatory-planning) This app is adapted from the [ESRI Participatory Planning demo app.](https://esri.github.io/participatory-planning/?#/)

Directory:

pipeline.json and run_tile.bat can be used to stream LAS files from Amazon Web Services, for faster downloading than Uget downloader.

footprint_clean_and_regularize.py can be run in arcpy environment or notebook to polish building footprints.

TreeSegmentandStats_V1.R is an R script that uses on LidR segmentation and appends crown statistics, currently the tool heavily over segments and needs to be tuned further for use.

AddressAppending_V1.R is an R script that appends PIDs to the standard user data field in the LAS file from a specified parcel layer. The script also outputs a .csv file that matches with the LAS file. Since the user data field is 8-bit (0-255), only 255 parcel chunks can be handled at one time.

VisualizeParcelization_V1.R is an R script to visualize the address appended LAS points in the native RGL 3D viewer in R.
