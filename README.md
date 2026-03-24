# Pay Band Explorer

Interactive Shiny app for visualizing employee pay bands and editing level assignments.

## Features

- **Upload & Map**: CSV/XLSX import with auto-detected field mapping
- **Pay band chart**: Interactive plotly scatter with band ranges, tertile shading, and midpoint markers
- **Editable table**: Double-click to edit job title, level, or indicated level - plot updates live
- **Filters**: Job title, employee ID, level, career stream, indicated level, review
- **Crosstalk**: Lasso-select on the plot highlights rows in the table
- **Change tracking**: Edited rows are flagged; export includes a separate change log sheet
- **Excel export**: Two-sheet XLSX (current data + changes)

## Required fields

| Field | Description | Auto-match pattern |
|-------|-------------|-------------------|
| Employee ID | Unique identifier | `^(id\|emp\|employee)` |
| Job Title | Position name | `(title\|titel\|job.*title)` |
| Base Pay | Compensation amount | `(base.*pay\|^pay\|^sal\|^lon)` |
| Range Min/Mid/Max | Pay band boundaries | `(range\|band).*(min\|mid\|max)` |
| Career Stream | Job category | `(stream\|career\|family\|track\|category)` |
| Level | Structural grade | `(level\|grade\|band)` |
| FTE | Full-time equivalent | `^fte` |
| Job Family | Optional grouping | `(job.*fam\|family)` |
| Indicated Level | Suggested level | `(ind.*level\|indicated)` |
| Review | Flag for review | `^review` |

## Run locally

```r
shiny::runApp(".", port = 7776)
```

## Dependencies

shiny, shinydashboard, shinyjs, dplyr, plotly, DT, crosstalk, writexl, readxl
