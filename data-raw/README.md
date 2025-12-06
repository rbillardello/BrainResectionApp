# Raw Data Directory

Place your raw data files in this directory.

## Required Data File

The analysis pipeline expects a file named `database_final.xlsx` in this directory.

### Expected Data Structure

The Excel file should contain the following columns:

#### Patient Identifiers
- `patient`: Unique patient identifier

#### Clinical Variables
- `Pathology`: Pathology type (e.g., FCD1, FCD2plus, HS, GLIAL, NEGATIVE)
- `Age`: Patient age
- `Sex`: Patient sex (M/F)
- `Duration`: Disease duration
- `Temporal`: Temporal lobe involvement
- `Sz_type`: Seizure type
- `Sz_frequency`: Seizure frequency
- `MRI`: MRI findings
- `Outcome`: Surgical outcome
- `Resection Size`: Resection volume in cm³

#### Connectivity Features
Connectivity features should follow this naming pattern:
- `intra_<measure>__<frequency>`: Intra-resection connectivity during spike
- `intra_<measure>_silent__<frequency>`: Intra-resection connectivity during silent periods
- `out_<measure>__<frequency>`: Outside-resection connectivity

Where `<frequency>` is one of: `broadband`, `delta`, `theta`, `alpha`, `beta`, `gammalow`

## Data Privacy

**Important**: Do not commit patient data to the repository. The `.gitignore` file is configured to exclude Excel and CSV files from this directory.
