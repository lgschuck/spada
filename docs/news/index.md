# Changelog

## Spada 0.2.0 - Future Version

### 0.2.0 Milestone

[0.2.0 Version Milestone](https://github.com/lgschuck/spada/milestone/2)

## Spada 0.1.10

#### Improvements

1 - **Export and import parquet**: new .parquet format in explort and
import file modules (new dependencie nanoparquet)

2 - **Save Table** in VIF (linear model module) and Add to output is
conditional (needs the table)

##### Visuals

1 - New **spada_value_box** function

2 - Replace navset_card_pill for navset_card_underline

#### Bug fixes

1 - Test failure with haven 2.6.0: haven_meta attribute
([\#85](https://github.com/lgschuck/spada/issues/85))

## Spada 0.1.9

CRAN release: 2026-10-26

#### Bug fixes

1 - Test failure with upcoming gt 1.4.0: length() of gt_tbl object
changed ([\#83](https://github.com/lgschuck/spada/issues/83))

2 - Save gt table: button Save Table do not make any action: replaced
shinyWdigets::dropbownButton for bslib::popover
([\#86](https://github.com/lgschuck/spada/issues/86))

## Spada 0.1.8

CRAN release: 2026-08-23

#### Improvements

1 - **QQ Plot in linear model**: inserted QQ Plot for residuals
(Exploratory and Lm modules)

2 - New **missing module**: identify and replace missing values
([\#72](https://github.com/lgschuck/spada/issues/72))

3 - Now **double and integer** are treated differently (not just equally
as numeric)

##### Visuals

1 - New **waiter screen** in startup and close

2 - Better colors consistency through all the package

3 - Better CSS with rounded corners

#### Bug fixes

1 - Fixed time in Spada Output footer (HTML exported file)
([\#82](https://github.com/lgschuck/spada/issues/82))

## Spada 0.1.7

CRAN release: 2026-07-10

#### Improvements

1 - **utils**: better internal functions for register/import output
events (edit and delete buttons)

2 - **Output**: new footer in exported HTML output file

3 - New **One-sample t test** module:
([\#22](https://github.com/lgschuck/spada/issues/22))

4 - New **residuals plots** and **VIF** in Linear Model module

5 - New **ExtendedTask in Descriptive Stats** module

##### Visuals

1 - New **mini buttons** (new css) in sidebar and navbar df info

2 - Better layout in tests (z test, t test, etc) sidebar

#### Bug fixes

1 - Normality test: **KS test undefined values** in cards
([\#80](https://github.com/lgschuck/spada/issues/80))

2 - Error when **installing binaries from CRAN**
([\#81](https://github.com/lgschuck/spada/issues/81))

## Spada 0.1.6

CRAN release: 2026-06-11

#### Improvements

1 - New **duplicates** module: allows identify and drop duplicate cases
([\#20](https://github.com/lgschuck/spada/issues/20))

2 - New **xlsx** format (from **writexl** package) in **export_file**
module ([\#73](https://github.com/lgschuck/spada/issues/73))

3 - New **cor_matrix** module
([\#77](https://github.com/lgschuck/spada/issues/77))

4 - New **Frequencies** module: new Frequencies table inside Exploratory
module

5 - Change **updateSelectizeInput** for updateSelectInput when
erroneously used with selecInput

6 - **Save/import** with run_local = FALSE: now a modal warns that is
not possible to save/import (session and output)

7 - **Exit** with run_local = FALSE: when run_local = FALSE the app
closes witout saving (data, output and conf)

8 - **Restore sesison** with run_local = FALSE: now only restore
previous session if run_local = TRUE

9 - New **plot_tag** function: better control in how plots images are
inserted in the output

10 - **Table values** module: now uses collapse::qtab instead of
base::table for speed improvement

11 - **Removed sass** package as dependencie

12 - **gt tables x Output**: gt tables are inserted as raw_html for
speed improvement

13 - **dplyr**: removed as dependencie (only filter and pull functions
were used)

##### Visuals

1 - New switch for activate **Dark mode** (Sidebar module)

2 - **Messages** on waiter: new messages on startup and exit screens

3 - New **Output layout**: new header, links and table of contents in
exported HTML output file

4 - New Spada **favicon**

5 - New **style in modal header** and new icons in modal titles

6 - **Inputs**: new bottom border for inputs in spada theme
(selectInputs, textArea)

7 - **Large names in inputs**: new css breaking long names to a new line
in selectInputs

#### Bug fixes

1 - **Edit \> Convert**: convert even with no variable selected
([\#71](https://github.com/lgschuck/spada/issues/71))

2 - **Filter Rows**: filter with no variable selected
([\#74](https://github.com/lgschuck/spada/issues/74))

3 - **Calculate**: apply function even without select a variable
([\#75](https://github.com/lgschuck/spada/issues/75))

4 - **Exploratory module**: histogram with NA values
([\#69](https://github.com/lgschuck/spada/issues/69))

5 - **Nested data.table** in data.qs2 (saved session)
([\#78](https://github.com/lgschuck/spada/issues/78))

6 - **Change non active dataset name**: error in metadata names
([\#79](https://github.com/lgschuck/spada/issues/79))

## Spada 0.1.5

CRAN release: 2026-04-21

#### Fixes

1 - Now the dir paths are created with file.path instead of paste0

2 - Deleted LICENSE file (not needed for AGPL)

## Spada 0.1.4

### 2026.04.02

#### Improvements

1 - New **spada_save** function

2 - New **join module**
([\#39](https://github.com/lgschuck/spada/issues/39))

3 - **Tests**: new tests in input/messages across several modules, new
test for edit and delete output elements (**output_module**)

4 - **Output**: new edit output button and new format of output elements
to accommodate edit events
([\#66](https://github.com/lgschuck/spada/issues/66))

5 - **Running modal**: new modal to block screen when running changes in
active dataset

6 - **df_info x metadata**: removed fnunique and object.size from
df_info given the cost to evaluate for big datasets. In future versions
will be created a new funtion to run more metadata

7 - **shiny.maxRequestSize** option: now the value is restored when the
app is closed

8 - **Minor visuals**: dataset size (data highlights module) formatted
with big mark

9 - **Run local** arg: new argument to run locally

#### Bug fixes

1 - **Navbar menu do not open when zoomed**: change height for
min_height in navbar class
([\#70](https://github.com/lgschuck/spada/issues/70))

## Spada 0.1.3

### 2026.03.03

#### Improvements

1 - New **functions from collapse** for speed purposes

2 - **Filter rows module** copy dataset after validate inputs

3 - New req in **stats table module** (avoid recalculation when change
dataset and var1 is NULL)

4 - Now the insertion of output element is inside **insert_output
module** and the module has a **new input element_title**

5 - **Delete elements from Output**: new button to delete elements

6 - **Extended tasks**: mirai now is a dependencie, new extended tasks
in several modules

7 - New **table_values module** and new insert_output module call in
stats_table module

8 - **Exploratory module**: change renderUI foi updateSelectInput

9 - **Export file module**: change if else for switch in the file name
to export

10 - **is_spada_df function**: now test for ncol \> 0

11 - **Spada.R**: now uses is_spada_df in test for valid datasets and
improved tests

12 - **Filter rows module**: removed unnecessarily msg_erros

13 - **Output module**: new accordions, buttons to order output and
extended task

14 - **Spada exported functions**: exported functions are now internall
(maybe could put them in a separete package)

15 - **Waiter screen**: new css for waiter screen (startup and exit
screens)

#### Bug fixes

1 - **Filter rows module**: Filter rows module: zero rows left
([\#67](https://github.com/lgschuck/spada/issues/67))

2 - **Output module**: save output - error when do not have access
([\#68](https://github.com/lgschuck/spada/issues/68))

## Spada 0.1.2

### 2026.02.09

Release of 0.1.2 version.

### Highlights

Update **dependencies (2026-01-30)**, new **Group by and Summarise**
modules, **new startup and exit screens** (waiter package) and better
**Metadata (re)calculation** (collapse package)

#### Improvements

1 - **Filter Rows module**: internal improvements, improved tests and
now it’s possible to filter values from another dataset variable
([\#59](https://github.com/lgschuck/spada/issues/59))

2 - **New startup screen**: new startup and close screens (waiter is now
a dependencie, shinybusy removed)

3 - **SelectizeInputs**: new width 80% for better use of screen

4 - **Main sidebar**: now opens by default as its accordions (active
dataset and datasets) and better size for Preview datasets popover

5 - **Config nrows for plots**: now the value from the input is
multiplied by 1e3

6 - **Metadata calculation**: new functions from collapse package,
avoids some recalculation for better performance (new update_meta
function) and visual feel
([\#62](https://github.com/lgschuck/spada/issues/62))

7 - **IDate in metadata table**: now IDate class receives the calenda
icon ([\#58](https://github.com/lgschuck/spada/issues/58))

8 - **Data backup**: backup events from Edit page now in data_bkp module

9 - **Metadata tests**: better metadata tests in spada_server

10 - **Data module**: manage dataset events (copy, delete, etc) now in
data module

11 - **Calculate module**: check for allowed operations in function
apply

12 - **Sidebar module**: new input to change active dataset more
dynamically (also included a test in testthat), new button Save Session,
new mini button to Metadata and changed from renderUI to textOutput for
better visuals

13 - **Output save**: now saves with a CSS style

14 - **Restore Session module**: the code used to restore session is now
in a new module

15 - **Navbar df info module**: new mini button to Metadata

16 - **Test write access for session data**: now if there is no write
access for session files they are saved in tempdir with message in
console

#### New Features

1 - **New Summarise module**: distinct and count functions by choosed
variable (overwrite or create new dataset)
([\#60](https://github.com/lgschuck/spada/issues/60))

2 - **New Group by module**: now it’s possible to group by data in a new
(or overwriting the active) dataset
([\#60](https://github.com/lgschuck/spada/issues/60))

#### Bug Fixes

1 - **Import File module**: now apply make_valid_cols and make_var_names
when import file ([\#65](https://github.com/lgschuck/spada/issues/65))

2 - **Sidebar preview dataset**: now shows 5 or the NROW for smaller
than 5 rows datasets
([\#61](https://github.com/lgschuck/spada/issues/61))

3 - **Convert cols module**: error to preview when change tha active
dataset ([\#64](https://github.com/lgschuck/spada/issues/64))

#### Visuals

1 - **New restore session modal**

2 - **Change some icons**

3 - **Sharp corners** for buttons, inputs and popovers

4 - **Set font-family**: Segoe UI

5 - **Navbar color**: lighter blue color ‘#0A5A88’

6 - **Small CSS changes**

## Spada 0.1.1

### 2025.10.10

Release of 0.1.1 version.

**Highlights**: Improvements in **metadata calculation** and new **qs2**
format (for session data and as option in **Import and Export** modules)

#### Improvements

1 - **utils.R**: improved/new functions (**desc_stats, df_info,
is_spada_df, load_conf, spada_plot, test_output_format**) and
**make_valid_cols** now converts complex to char

2 - **qs2**: now the session data is saved in qs2 format for better
performance/compression

3 - **Import and export** modules: new option for qs2 format

4 - **Output**: the output structure was rewritten (better management
and future options for edit/delete) and new tab **Output meta** showing
the elements in a gt table

5 - **Metadata**: now the metadata is calculated only when the data
change, big improvement in speed
([\#55](https://github.com/lgschuck/spada/issues/55))

6 - **Sidebar and Navbar** modules: now the render only the metadata
(removed button) for better visual user experience

7 - **Config** module: new title color and plot limit (for plot samples)
options ([\#56](https://github.com/lgschuck/spada/issues/56)) and show
current conf ([\#54](https://github.com/lgschuck/spada/issues/54))

8 - **Visuals**: new default for fill color “#0099F8”

#### Bug Fixes

1 - **Imported data.frame with invalid names**: **import file** module
uses make-var_names in the inputed data
([\#53](https://github.com/lgschuck/spada/issues/53))
