# Workbook toc.xlsx: 0 sheet(s)

Each line is one row of a sheet: `<row>: <column>=<text> | ...`, the non-empty cells left to right. A merged cell is written once with its range (`A1:E1=`). Leading spaces are the cell's indent; `\n` is a line break inside a cell.


# Workbook shells.xlsx: 1 sheet(s)

Each line is one row of a sheet: `<row>: <column>=<text> | ...`, the non-empty cells left to right. A merged cell is written once with its range (`A1:E1=`). Leading spaces are the cell's indent; `\n` is a line break inside a cell.

## Sheet "General conventions"
1: A=TLF Shells
2: A=Example Pharma Co., Ltd.
3: A=Protocol Number: DMY-001
4: A=Protocol Title: A Randomised, Double-Blind, Placebo-Controlled, Three-Arm Phase 2 Study of Drug A (10 mg and 20 mg Once Daily) versus Placebo in Adults with Advanced Solid Tumours
5: A=Document Title: Tables, Figures and Listings (TLF) Shells for Study DMY-001
6: A=Document Version: 1.0 (Final)
7: A=Document Date: 14 July 2026
8: A=Related Documents: Statistical Analysis Plan Version 2.0; ADaM Specification for Study DMY-001
9: A=Approval
10: A=This document has been reviewed and approved by the undersigned. The shells in this document define the layout of the outputs that are described in the Statistical Analysis Plan (SAP); the statistical methods, the populations and the derivations are defined in the SAP and are not repeated here.
11: A=Role | B=Name | C=Signature | D=Date
12: A=Author, Lead Biostatistician | B=(name on file)
13: A=Reviewer, Lead Statistical Programmer | B=(name on file)
14: A=Approver, Head of Biostatistics | B=(name on file)
15: A=Version History
16: A=Version | B=Date | C=Author | D=Summary of Changes
17: A=0.1 (Draft) | B=2 February 2026 | C=Lead Biostatistician | D=First draft, prepared in parallel with SAP Version 1.0.
18: A=0.2 (Draft) | B=22 June 2026 | C=Lead Biostatistician | D=Updated following the revision of the SAP; added the shell for the shift table; general conventions rewritten.
19: A=1.0 (Final) | B=14 July 2026 | C=Lead Biostatistician | D=Finalised in line with SAP Version 2.0.
20: A=Table of Contents
21: A=[Table of contents to be generated automatically from the heading styles of the Word document.]
22: A=1. General Conventions
23: A=2. Abbreviations Used in the Shells
24: A=3. Shells for Tables, Figures and Listings (see the following sections of the document; not included in this extract)
25: A=1. General Conventions
26: A=1.1 Purpose and scope
27: A=This section defines the conventions that apply to every table, figure and listing for Study DMY-001, so that the individual shells in the later sections of this document do not need to repeat them. The conventions apply to the eight outputs that are listed in Appendix A of the SAP: Tables 14.1.1, 1...
28: A=1.2 Page layout and fonts
29: A=All outputs are produced in landscape orientation on A4 paper (29.7 cm by 21.0 cm) with margins of 2.0 cm at the top and the bottom and of 2.0 cm on the left and the right. The font is Courier New 8 point for tables and listings, so that the alignment of the numbers is retained, and the text of figu...
30: A=1.3 Title block
31: A=Each output has a title block of three lines, centred at the top of the page below the header:
32: A=- Line 1: the output number (for example, "Table 14.3.1.1");
33: A=- Line 2: the title as defined in the list of planned outputs (for example, "Treatment-Emergent Adverse Events by SOC and PT");
34: A=- Line 3: the analysis population in parentheses (for example, "Safety Analysis Set").
35: A=The title is identical to the title in the SAP and in the table of contents of the clinical study report.
36: A=1.4 Header and footer
37: A=The header of each page has two lines. The left side shows "Example Pharma Co., Ltd." and the study number "Protocol DMY-001"; the right side shows the page number in the form "Page X of Y". The footer of each page has the path and the file name of the program that created the output (left), the dat...
38: A=1.5 Treatment groups and the display of N in column headers
39: A=The treatment groups are displayed in the following order from left to right: "Placebo", "Drug A 10 mg", "Drug A 20 mg" and, where the SAP requires it, "All Drug A" (the pooled 10 mg and 20 mg groups). The labels are the values of TRT01P for the outputs on the Full Analysis Set and of TRT01A for the...
40: A=1.6 Decimal places
41: A=The decimal places that are used for the summary statistics follow Section 5.5 of the SAP and are repeated here for the convenience of the programmers.
42: A=Statistic | B=Decimal places
43: A=n (count of subjects or events) | B=0
44: A=Percentage (%) | B=1 decimal place; shown as "100.0" for 100%; for a zero count, only "0" is shown, without a percentage; "<0.1" for a nonzero percentage below 0.05
45: A=Mean | B=1 more than the original data
46: A=Median | B=1 more than the original data
47: A=SD | B=2 more than the original data
48: A=Minimum, maximum | B=Same as the original data
49: A=Median time to event and quartiles (months) | B=1
50: A=Hazard ratio and confidence limits | B=2
51: A=p-value | B=4 (shown as "<0.0001" if smaller)
52: A=The format of a count with its percentage is "n (xx.x)", with the number right-aligned so that the left parenthesis is aligned between the rows, and the percentage sign is not shown in the body of the table because the unit is indicated in the row label. A range is presented as "min, max" in a singl...
53: A=1.7 Dates and times
54: A=Dates are displayed in the format DDMMMYYYY (for example, "30JUN2026"), with the month in uppercase and the year in four digits. A partial date is displayed with the available components only and the missing components are replaced by hyphens (for example, "--JUN2026"). Date and time values are disp...
55: A=1.8 Missing values and non-estimable values
56: A=A missing character value is shown as a blank in the listings and as "Missing" as a category in the frequency tables if at least one subject has a missing value for the variable. A missing numeric value in a listing is shown as a blank. A summary statistic that cannot be calculated because of an ins...
57: A=1.9 Footnotes and programming notes
58: A=The footnotes are placed under the table, separated from the body by a line, and are written in the following order: first the footnote on the source (the dataset and the filter used), then the definitions that are needed to read the table, and then the notes on the methods. A footnote starts with a...
59: A=The shells in this document may contain programming notes. A programming note is placed in square brackets and in italics immediately below the shell, begins with "Programming note:" and is for the programmers only; it is never printed on the output. A programming note refers to the section of the S...
60: A=1.10 Figures
61: A=Figures are produced in the same page layout as the tables, with the title block, the header and the footer of Sections 1.3 and 1.4, and are inserted at a resolution of at least 300 dots per inch. The axis labels state the unit, and the legend is placed inside the plot area or below it, and does not...
62: A=1.11 Listings
63: A=Listings are sorted by treatment group, subject identifier and the chronological order of the date of the event, unless stated otherwise in the shell. The subject identifier is displayed in the form "DMY-001-SSSS-NNNN" (the site number and the subject number). The treatment group is displayed in the...
64: A=2. Abbreviations Used in the Shells
65: A=Abbreviation | B=Definition
66: A=AE | B=Adverse event
67: A=ADaM | B=Analysis Data Model
68: A=ALT | B=Alanine aminotransferase
69: A=AST | B=Aspartate aminotransferase
70: A=BILI | B=Total bilirubin
71: A=CI | B=Confidence interval
72: A=ECOG | B=Eastern Cooperative Oncology Group
73: A=FAS | B=Full Analysis Set
74: A=HGB | B=Haemoglobin
75: A=NE | B=Not estimable
76: A=NEUT | B=Neutrophils
77: A=PFS | B=Progression-free survival
78: A=PLAT | B=Platelets
79: A=PT | B=Preferred term
80: A=SAE | B=Serious adverse event
81: A=SAF | B=Safety Analysis Set
82: A=SAP | B=Statistical Analysis Plan
83: A=SD | B=Standard deviation
84: A=SOC | B=System organ class
85: A=TEAE | B=Treatment-emergent adverse event
86: A=TLF | B=Tables, listings and figures

