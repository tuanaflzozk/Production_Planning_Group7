# Production Planning and Control System — Group 7

## Run locally in RStudio
1. Extract the entire ZIP to one folder. Keep app.R, manifest.json, README.md and R/ together.
2. Close any older app.R editor tabs without saving accidental changes, then open the app.R inside the extracted folder.
3. Click Run App. If the button is unavailable, set the working directory to the folder containing app.R and run shiny::runApp() in the Console.
4. Install any missing R packages requested by the application. The existing deployment manifest lists the dependencies.

## Measurement settings
In the Aggregate Planning and Inventory Planning methods, use the Units & Currency bar under the module title to choose a product unit and currency or enter a custom label. The labels apply to inputs, output tables, supported graphs and inventory CSV results. They do not convert numbers, currencies or existing data. Enter quantities and costs consistently in the selected units. The existing whole-quantity rounding rules remain unchanged.

