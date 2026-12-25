# Statistical Analysis Plan

Example Pharma Co., Ltd.

Protocol Number: DMY-001 Protocol Title: A Randomised, Double-Blind, Placebo-Controlled, Three-Arm Phase 2 Study of Drug A (10 mg and 20 mg Once Daily) versus Placebo in Adults with Advanced Solid Tumours Document Title: Statistical Analysis Plan for Study DMY-001 Document Version: 2.0 (Final) Document Date: 14 July 2026 Data Cut-off Date: 30 June 2026 Supersedes: Version 1.0 (Final), dated 3 February 2026

## Signature Page

This Statistical Analysis Plan has been reviewed and approved by the undersigned. By signing below, the signatories confirm that the analyses described in this document are consistent with the study protocol and are appropriate for the objectives of the study.

| Role | Name | Signature | Date |
| --- | --- | --- | --- |
| Author, Lead Biostatistician | (name on file) |  |  |
| Reviewer, Senior Statistical Programmer | (name on file) |  |  |
| Reviewer, Clinical Pharmacologist | (name on file) |  |  |
| Reviewer, Medical Monitor | (name on file) |  |  |
| Approver, Head of Biostatistics | (name on file) |  |  |
| Approver, Clinical Development Lead | (name on file) |  |  |

## Version History

| Version | Date | Author | Summary of Changes |
| --- | --- | --- | --- |
| 0.1 (Draft) | 10 November 2025 | Lead Biostatistician | Initial draft prepared from protocol Version 3.0. |
| 1.0 (Final) | 3 February 2026 | Lead Biostatistician | First approved version, finalised before database lock planning. |
| 1.1 (Draft) | 12 June 2026 | Lead Biostatistician | Draft revision following protocol Amendment 2 and review of blinded data listings. |
| 2.0 (Final) | 14 July 2026 | Lead Biostatistician | Clarified the definition of treatment-emergent adverse events (Section 9.1); added the shift table to the worst post-baseline category (Section 9.4); specified the precision conventions in Section 5.5; aligned the table of planned outputs (Appendix A) with the TLF Shells Version 1.0. |

## Table of Contents

Introduction

Study Objectives and Endpoints

Study Design

Sample Size Considerations

Analysis Populations and General Considerations

Subject Disposition

Demographics and Baseline Characteristics

Efficacy Analyses

Safety Analyses

Listings

Changes from the Protocol

References Appendix A. List of Planned Tables, Figures and Listings Appendix B. Abbreviations

## Abbreviations

| Abbreviation | Definition |
| --- | --- |
| AE | Adverse event |
| ADaM | Analysis Data Model |
| ALT | Alanine aminotransferase |
| ANRIND | Analysis reference range indicator |
| AST | Aspartate aminotransferase |
| BILI | Total bilirubin |
| BNRIND | Baseline reference range indicator |
| CI | Confidence interval |
| CNSR | Censoring indicator (0 = event, 1 = censored) |
| CR | Complete response |
| CSR | Clinical study report |
| DOR | Duration of response |
| ECOG | Eastern Cooperative Oncology Group |
| eCRF | Electronic case report form |
| FAS | Full Analysis Set |
| HGB | Haemoglobin |
| HR | Hazard ratio |
| IRT | Interactive response technology |
| ITT | Intent-to-Treat |
| NEUT | Neutrophils |
| OS | Overall survival |
| PFS | Progression-free survival |
| PLAT | Platelets |
| PR | Partial response |
| PT | Preferred term |
| RECIST | Response Evaluation Criteria in Solid Tumours |
| SAE | Serious adverse event |
| SAF | Safety Analysis Set |
| SAP | Statistical Analysis Plan |
| SD | Standard deviation |
| SOC | System organ class |
| TEAE | Treatment-emergent adverse event |
| TLF | Tables, listings and figures |
| ULN | Upper limit of normal |

## 1. Introduction

### 1.1 Purpose of this document

This Statistical Analysis Plan (SAP) describes, in detail, the statistical methods and the data presentations that will be used for the analysis of Study DMY-001, a randomised, double-blind, placebo-controlled, three-arm phase 2 study of Drug A administered orally once daily at 10 mg or 20 mg, compared with placebo, in adults with advanced solid tumours. The document is intended to be read together with the final study protocol (Version 3.0, including Amendments 1 and 2), the Case Report Form, the ADaM Specification for Study DMY-001 and the TLF Shells Version 1.0, which is the companion document that contains the layout of each planned output. Where this SAP and the protocol differ in the description of the statistical methods, this SAP takes precedence, and the differences are listed in Section 11.

### 1.2 Scope

This SAP covers the final analysis of the study, which will be performed on the clinical database as of the data cut-off date of 30 June 2026. The analyses described herein will support the clinical study report (CSR) and the regulatory documentation for the development programme of Drug A. Pharmacokinetic and biomarker analyses are described in separate documents and are not covered here.

### 1.3 Timing of finalisation

This SAP (Version 2.0) was finalised before the clinical database was locked and before the treatment codes were made available to the analysis team. Any change made after the finalisation of this document will be documented in an amendment, and any deviation from the analyses described here that is made after unblinding will be described in the CSR together with the reason for the deviation.

## 2. Study Objectives and Endpoints

### 2.1 Objectives

The primary objective of the study is to compare the efficacy of Drug A at each of the two dose levels with that of placebo, as measured by progression-free survival, in adults with advanced solid tumours. The secondary objectives are to compare overall survival and duration of response between each dose level of Drug A and placebo, and to characterise the safety and tolerability of Drug A at both dose levels.

### 2.2 Endpoints

| Type | Endpoint | Definition |
| --- | --- | --- |
| Primary | Progression-free survival (PFS) | Time from the date of randomisation to the date of the first documented disease progression according to RECIST 1.1, as assessed by the investigator, or to the date of death from any cause, whichever occurs first. |
| Secondary | Overall survival (OS) | Time from the date of randomisation to the date of death from any cause. |
| Secondary | Duration of response (DOR) | For subjects with a confirmed best overall response of complete response (CR) or partial response (PR), the time from the date of the first documented response to the date of the first documented progression or death from any cause, whichever occurs first. |
| Secondary | Safety | Adverse events (coded using the sponsor’s AE dictionary, version 1.0), clinical laboratory results (chemistry and haematology: ALT, AST, total bilirubin, haemoglobin, neutrophils and platelets) and vital signs. |

Time-to-event endpoints are derived in the ADTTE dataset with PARAMCD of PFS, OS and DOR; the analysis value (AVAL) is expressed in months, calculated as the number of days divided by 30.4375, and the censoring indicator (CNSR) takes the value 0 for an event and 1 for a censored observation. The additional parameter TTSKIN in ADTTE (time to first skin-related adverse event) is used only for an exploratory descriptive summary and is not part of the confirmatory analyses described in this document.

## 3. Study Design

### 3.1 Overall design

Study DMY-001 is a multicentre, randomised, double-blind, placebo-controlled, parallel-group, three-arm phase 2 study. Eligible subjects are randomised in a 2:1:1 ratio to placebo, Drug A 10 mg or Drug A 20 mg, each administered once daily. Randomisation is performed centrally through the interactive response technology (IRT) system and is stratified by baseline ECOG performance status (0 versus 1) and by region (Asia, Europe, North America). The stratification factors used in the analyses are those recorded in the IRT system at the time of randomisation.

### 3.2 Treatment cycles and visits

Treatment is administered in 21-day cycles. Study visits take place on Day 1 of each cycle, beginning with Cycle 2 Day 1 and continuing up to Cycle 29 Day 1; the screening visit and the Cycle 1 Day 1 visit (first dose) precede these. Tumour assessments are performed according to the schedule in the protocol (every 6 weeks for the first 12 months and every 9 weeks thereafter), irrespective of treatment interruption. Treatment continues until disease progression, unacceptable toxicity, withdrawal of consent or the sponsor’s termination of the study, whichever occurs first.

### 3.3 Subject numbers

As of the data cut-off date, approximately 200 subjects were screened, 160 subjects were randomised and 158 subjects received at least one dose of study treatment. The final numbers will be confirmed from the locked database and reported in the disposition tables.

## 4. Sample Size Considerations

The sample size of approximately 160 randomised subjects was chosen on the basis of the expected precision of the estimate of the hazard ratio for PFS rather than on a formal hypothesis-testing power calculation, which is consistent with the exploratory purpose of a phase 2 study. Assuming a median PFS of 3.0 months in the placebo arm and a true hazard ratio of 0.60 for each dose of Drug A versus placebo, approximately 110 PFS events across the three arms provide an approximately 80% probability that the upper bound of the two-sided 80% confidence interval for the hazard ratio of each dose level versus placebo lies below 1.0. No adjustment for multiplicity is applied to the comparisons of the two dose levels with placebo, because the study is not intended to provide confirmatory evidence; all p-values are therefore nominal and are interpreted descriptively. The full calculation is documented in Section 9.7 of the protocol.

## 5. Analysis Populations and General Considerations

### 5.1 Analysis populations

The analysis populations are defined by flag variables in the ADSL dataset. A subject’s membership of each population is determined before unblinding at the blinded data review meeting, and the decisions are documented in the minutes of that meeting.

| Population | ADSL flag | Definition |
| --- | --- | --- |
| Enrolled | ENRLFL | All subjects who signed the informed consent form and were registered in the study, including screening failures. |
| Intent-to-Treat (ITT) | ITTFL | All randomised subjects. |
| Full Analysis Set (FAS) | FASFL | All randomised subjects. The FAS is identical to the ITT population for this study, because the protocol does not allow the exclusion of any randomised subject from the efficacy analyses on the basis of treatment receipt or baseline assessment. |
| Safety Analysis Set (SAF) | SAFFL | All randomised subjects who received at least one dose of study treatment (Drug A or placebo). |
| Efficacy Evaluable (EFF) | EFFFL | All subjects in the FAS who received at least one dose of study treatment, had at least one adequate baseline tumour assessment according to RECIST 1.1 and had no major protocol deviation that is judged to affect the assessment of efficacy. |

Because the ITT population and the FAS are identical, tables will be labelled with the term “Full Analysis Set” and the ITT population will not be presented separately.

### 5.2 Population and treatment assignment used for each kind of analysis

The population and the treatment variable used for each category of analysis are specified in the following table. Efficacy analyses follow the intention-to-treat principle and subjects are analysed as randomised (planned treatment, TRT01P); safety analyses are based on the treatment actually received (actual treatment, TRT01A).

| Analysis | Population | Treatment variable |
| --- | --- | --- |
| Subject disposition | Enrolled (screening and randomisation), then FAS | TRT01P |
| Demographics and baseline characteristics (Table 14.1.2) | FAS | TRT01P |
| Demographics and baseline characteristics (Table 14.1.1) | SAF | TRT01A |
| PFS, OS and DOR (primary analyses, Figure 14.2.1) | FAS | TRT01P |
| Sensitivity analyses of PFS | EFF | TRT01P |
| Adverse events | SAF | TRT01A |
| Laboratory data | SAF | TRT01A |
| Vital signs | SAF | TRT01A |
| Listings of serious adverse events | SAF | TRT01A |

Treatment arms are labelled “Placebo”, “Drug A 10 mg” and “Drug A 20 mg” in all outputs, in this order. A column for “All Drug A” (the pooled 10 mg and 20 mg arms) is added to the adverse event summaries and to the demographic tables for the purpose of providing a combined description of the active treatment. If a subject received a treatment different from the randomised treatment throughout the treatment period, the subject is analysed in the actual treatment group for safety and in the randomised group for efficacy; the number of such subjects is expected to be zero or very small and will be listed in the CSR.

### 5.3 Baseline definition

Baseline is defined as the last non-missing assessment taken on or before the date and time of the first dose of study treatment. If the time of an assessment is not available, assessments on the date of the first dose are considered to be pre-dose. For subjects who were randomised but not dosed, the last non-missing assessment on or before the date of randomisation is used for the efficacy-related baseline characteristics only. The baseline record is identified in the ADLB and ADVS datasets by the baseline flag ABLFL = “Y”. Change from baseline is calculated as the post-baseline value minus the baseline value, and percentage change from baseline is not presented. Baseline ECOG status, as used in the analyses of the demographic characteristics, is taken from the eCRF assessment at screening; the stratification factors for the efficacy analyses are taken from the IRT system, and any discrepancy between the two sources is summarised in the CSR.

### 5.4 Visit windows and the assignment of assessments to visits

Visit-based summaries use the visit recorded in the AVISIT and AVISITN variables of the corresponding ADaM dataset. Scheduled assessments are assigned to the nominal visit at which they were collected, which is Day 1 of the relevant cycle (Cycle 2 Day 1 up to Cycle 29 Day 1). Because the visits are scheduled to occur on Day 1 of each 21-day cycle, an assessment that is taken within the window of plus or minus 3 days of the scheduled day is assigned to the scheduled visit. Where more than one assessment is available for the same subject in the same window, the assessment closest to the scheduled day is used; if two assessments are equally close, the earlier assessment is used. Unscheduled assessments are not assigned to a visit for the purpose of the summaries by visit, but they are included in the determination of the worst post-baseline value (Section 9.4) and in the listings. Summaries by visit are presented for visits at which at least 10 subjects in any treatment group have an evaluable value; the remaining visits are included in the listings only.

### 5.5 Conventions for numerical presentation

The following conventions apply to all summary tables.

Counts (n) are presented as integers.

Percentages are calculated as the number of subjects in the category divided by the number of subjects in the denominator population of the column, and are presented with one decimal place. A percentage of 100% is presented as “100.0”, and a zero count is presented as “0” without a percentage. A percentage that is greater than 0 but less than 0.05 is presented as “<0.1”.

The mean and the median are presented with one more decimal place than the precision of the original data, and the standard deviation (SD) is presented with two more decimal places than the precision of the original data. The minimum and the maximum are presented with the same precision as the original data. The precision of the original data for each laboratory parameter is the precision in which the value was reported by the central laboratory; for age, the original precision is whole years, and for weight and height, it is one decimal place.

Estimates of the median time to event, and of the associated confidence limits, are presented in months with one decimal place. Hazard ratios and their confidence limits are presented with two decimal places. The p-values are presented with four decimal places, and a p-value smaller than 0.0001 is presented as “<0.0001”.

Event-free probabilities from the Kaplan-Meier analysis are presented as percentages with one decimal place.

When the number of subjects with a non-missing value is smaller than 3, the SD is not calculated and is presented as a missing value.

### 5.6 Handling of missing data

No imputation is performed for missing laboratory or vital sign values; all summary statistics are based on the observed data at each visit. Missing or incomplete dates are handled as follows. For adverse events, a partial start date is imputed conservatively for the purpose of determining the treatment-emergent status: if the year and the month are available but the day is missing, the first day of the month is used, unless the month is the same as that of the first dose, in which case the date of the first dose is used; if only the year is available, 1 January of that year is used, unless the year is the same as that of the first dose, in which case the date of the first dose is used. A missing start date with the stop date on or after the first dose is regarded as treatment-emergent. A partial stop date is not imputed. For the time-to-event endpoints, subjects without an event are censored according to the rules specified in Section 8.2. A missing assessment of the stratification factors in the IRT system is not expected, and the actual values would be used if such a discrepancy occurred.

### 5.7 Data cut-off

The data cut-off date for the final analysis is 30 June 2026. All data collected up to and including this date are included in the analysis. Events and assessments occurring after the cut-off date are not used in the derivations, and the follow-up of subjects who are alive and without progression at the cut-off date is censored on the date of the last adequate assessment on or before the cut-off date. The cut-off date is displayed in the footnote of each output that depends on it.

### 5.8 Software and conventions

All analyses will be conducted using validated programs on the sponsor’s statistical computing environment. The analysis datasets conform to the CDISC ADaM standard, and the results are reproduced from the datasets without manual intervention. The significance level for the nominal tests is two-sided 0.05 and the confidence intervals are two-sided 95%, unless stated otherwise.

## 6. Subject Disposition

Subject disposition is summarised for all enrolled subjects by treatment group (planned treatment, with the screening failures presented in a separate “Not randomised” column). The summary includes the number of subjects screened, the number of screening failures with the primary reason, the number of subjects randomised, the number of subjects randomised but not dosed (with the reason), the number of subjects who received at least one dose, the number of subjects who completed treatment or discontinued treatment with the primary reason for discontinuation, and the number of subjects who remain in follow-up at the data cut-off date. The number of subjects in each analysis population (ITT, FAS, SAF and EFF) is presented in the same table. The percentages are based on the number of randomised subjects in the column.

Major protocol deviations are determined before unblinding, are categorised in the protocol deviation plan and are summarised by treatment group and by category on the FAS. A listing of the subjects with major protocol deviations is provided in the CSR appendix.

The exposure to study treatment is summarised on the SAF by actual treatment, and includes the duration of exposure in weeks, the number of cycles started, the cumulative dose and the relative dose intensity, with the number of subjects who had a dose interruption or a dose reduction.

## 7. Demographics and Baseline Characteristics

Demographic and baseline characteristics will be summarised on two populations: on the Safety Analysis Set by actual treatment (Table 14.1.1) and on the Full Analysis Set by planned treatment (Table 14.1.2). The two tables contain the same variables and differ only in the population, the treatment variable and the number of subjects shown in the column headers. Because only a small number of randomised subjects are expected to be missing from the SAF (2 subjects at the data cut-off), the two tables are expected to be similar.

The following variables are summarised in both tables.

Age (years), as a continuous variable, and by category (less than 65 years, 65 years or older).

Sex (male, female).

Race, and ethnicity as collected in the eCRF.

Region (Asia, Europe, North America), according to the randomisation.

Baseline ECOG performance status (0, 1), according to the randomisation.

Body weight (kg), height (cm) and body mass index (kg/m^2), summarised as continuous variables.

Primary tumour type, as recorded in the eCRF, and the time since the initial diagnosis (months).

The number of prior systemic anticancer regimens (0, 1, 2, 3 or more).

Categorical variables are summarised with the number and the percentage of subjects in each category. Continuous variables are summarised with the number of subjects with a non-missing value, the mean, the SD, the median, the minimum and the maximum. A category with no subject in any treatment group is not shown, except for the categories that are specified in the protocol (for example, the two ECOG levels). No statistical tests of the differences between treatment groups are performed.

## 8. Efficacy Analyses

### 8.1 General principles

All efficacy analyses are performed on the Full Analysis Set according to the treatment to which the subject was randomised (TRT01P). Each dose level of Drug A is compared with placebo; no comparison between the two dose levels is planned as part of the primary analysis, but an exploratory comparison of Drug A 20 mg with Drug A 10 mg is provided. The stratification factors in the stratified analyses are the baseline ECOG status (0 versus 1) and the region (Asia, Europe, North America), giving six strata. If a stratum contains fewer than two events in total, the stratum is pooled with the stratum of the same ECOG status in the nearest region (Europe and North America being pooled before Asia is pooled with either of them), which would be documented in the CSR.

### 8.2 Progression-free survival (primary endpoint)

#### 8.2.1 Definition and censoring rules

The PFS time is calculated in months as (date of the event or the censoring date minus the date of randomisation plus 1) divided by 30.4375. The event is the first documented progression according to RECIST 1.1 as assessed by the investigator, or death from any cause. The censoring rules are as follows.

| Situation | Date of event or censoring | Outcome |
| --- | --- | --- |
| Progression or death documented on or before the data cut-off | Date of progression or death, whichever is earlier | Event |
| No progression and no death at the data cut-off | Date of the last adequate tumour assessment on or before the cut-off date | Censored |
| No post-baseline tumour assessment and no death | Date of randomisation | Censored |
| Progression or death immediately after two or more consecutively missed scheduled tumour assessments | Date of the last adequate tumour assessment before the missed assessments | Censored |
| New anticancer therapy started before progression | Date of the last adequate tumour assessment on or before the start of the new therapy | Censored |

The rule for two or more missed assessments is applied in the primary analysis; the effect of its omission is assessed in a sensitivity analysis (Section 8.2.5). In ADTTE, the PFS records are those with PARAMCD = “PFS”, and CNSR = 0 identifies an event.

#### 8.2.2 Kaplan-Meier estimation

The PFS distribution of each treatment group will be estimated using the Kaplan-Meier method. For each treatment group, the following statistics will be presented: the number of subjects, the number of subjects with an event (progression and death presented separately), the number of censored subjects, the median PFS with its two-sided 95% confidence interval, the first and the third quartiles, and the Kaplan-Meier estimates of the probability of being progression-free at 3, 6, 9 and 12 months with their 95% confidence intervals. The confidence interval for the median (and for the quartiles) is calculated by the method of Brookmeyer and Crowley [1] using the log-log transformation of the survival function. The confidence intervals for the landmark probabilities are also based on the log-log transformation, and the variance of the Kaplan-Meier estimator is estimated with the Greenwood formula. If the median cannot be estimated because of insufficient events, it is presented as “NE” (not estimable), and the lower or upper limit that cannot be estimated is likewise presented as “NE”.

#### 8.2.3 Kaplan-Meier plot

The Kaplan-Meier curves of the three treatment groups are presented in a single figure (Figure 14.2.1) with the time in months on the horizontal axis (from 0 to 24 months, with tick marks every 3 months) and the probability of being progression-free (0 to 1) on the vertical axis. Censored observations are marked on the curves, and the number of subjects at risk in each treatment group is displayed beneath the horizontal axis at each tick mark. The curves are shown without the confidence bands, and the median PFS for each group and the stratified log-rank p-value of each comparison with placebo are shown in the footnote of the figure. Placebo is displayed in grey and the Drug A groups are displayed with solid lines of different line types, so that the figure remains interpretable when printed in black and white.

#### 8.2.4 Comparison between treatment groups

The primary comparison is the stratified log-rank test of each Drug A dose level versus placebo, with the stratification factors specified in Section 8.1. For each comparison, only the subjects of the two groups being compared are included. The two-sided nominal p-value is presented. In addition, the hazard ratio of each dose level of Drug A relative to placebo, with its two-sided 95% confidence interval, is estimated from a Cox proportional hazards regression model stratified by the same factors with treatment as the only covariate; ties are handled by the exact method [2]. A hazard ratio smaller than 1 indicates a lower risk of progression or death in the Drug A group. The proportional hazards assumption is assessed visually by the complementary log-log plot of the survival functions and by the inclusion of a treatment-by-log(time) interaction term, and the results are reported descriptively. An unstratified log-rank test and an unstratified Cox model are provided as supportive analyses.

#### 8.2.5 Sensitivity and subgroup analyses

The following sensitivity analyses of PFS are performed. First, the primary analysis is repeated on the Efficacy Evaluable population. Second, the analysis is repeated without applying the censoring rule for two or more missed assessments and without censoring at the start of new anticancer therapy, so that all progression and death events are counted as events. Third, the analysis is repeated using the stratification factors as recorded in the eCRF instead of the IRT. The subgroup analyses by baseline ECOG status, region, sex and age group (less than 65 years, 65 years or older) are descriptive; the hazard ratio and the 95% confidence interval for each subgroup are obtained from an unstratified Cox model and are presented in a forest plot in the CSR.

### 8.3 Overall survival (secondary endpoint)

The OS time is calculated in months from the date of randomisation to the date of death from any cause. Subjects who are alive at the data cut-off date are censored at the date they were last known to be alive, which is determined from all available sources including the survival follow-up form. The analysis follows the methods described for PFS: Kaplan-Meier estimates with the median, the quartiles and the 95% confidence intervals according to the Brookmeyer-Crowley method with the log-log transformation, the stratified log-rank test, and the stratified Cox model for the hazard ratio. A Kaplan-Meier plot is provided in the CSR. Because the number of deaths at the data cut-off is expected to be small, the OS results are regarded as immature, and no formal conclusions are drawn from them.

### 8.4 Duration of response (secondary endpoint)

The DOR is analysed for the subjects with a confirmed best overall response of CR or PR in the FAS. The DOR is calculated in months from the first documented response to the first documented progression or death from any cause, with censoring according to the PFS rules from the first response onward. Because the analysis is conditional on the response, no comparison between the treatment groups is made. The Kaplan-Meier estimate of the median DOR with the 95% confidence interval (Brookmeyer-Crowley, log-log transformation) is provided descriptively for each treatment group with at least five responders; for the groups with fewer responders, only the individual durations are listed. The objective response rate (the proportion of subjects whose best overall response is CR or PR) is presented with the exact (Clopper-Pearson) 95% confidence interval.

## 9. Safety Analyses

All safety analyses are performed on the Safety Analysis Set according to the actual treatment received (TRT01A). Safety data are summarised descriptively, and no hypothesis tests are performed.

### 9.1 Treatment-emergent adverse events

An adverse event is considered treatment-emergent (TEAE) if it started on or after the date and time of the first dose of study treatment and not later than 30 days after the date of the last dose of study treatment, or if it started before the first dose and worsened in severity or became serious on or after the first dose. An event that started after the 30-day period is not treatment-emergent but is included in the listings, and a serious adverse event with a start date more than 30 days after the last dose that the investigator considered related to the study treatment is described in the narrative section of the CSR. The treatment-emergent status is derived in the ADAE dataset and is identified by the flag TRTEMFL = “Y”. Adverse events are coded with the sponsor’s AE dictionary, version 1.0, and are summarised by system organ class (SOC) and preferred term (PT).

### 9.2 Summaries of adverse events by SOC and PT

Table 14.3.1.1 presents the TEAEs by SOC and PT. The table includes, in its upper part, an overview of the number and the percentage of subjects with at least one TEAE, with at least one TEAE related to the study treatment, with at least one TEAE of Grade 3 or higher, with at least one serious TEAE, with at least one TEAE leading to the discontinuation of study treatment, and with at least one TEAE leading to death. The remaining part of the table shows the number and the percentage of subjects with at least one TEAE in each SOC and, indented beneath it, in each PT.

A subject who experienced more than one event in the same SOC or the same PT is counted once in that SOC or PT, and a subject with several events in the same PT is counted once in the highest-severity category when severity is presented. The columns are Placebo, Drug A 10 mg, Drug A 20 mg and All Drug A, in this order, with the number of subjects in the Safety Population of each group as the denominator. The sort order is as follows: the SOCs are sorted in descending order of the number of subjects in the “All Drug A” column; within the same number, the SOCs are sorted alphabetically. Within each SOC, the PTs are sorted in descending order of the number of subjects in the “All Drug A” column and, when tied, alphabetically. Only the SOCs and PTs in which at least one subject experienced an event are shown.

Table 14.3.1.2 presents the serious TEAEs (TRTEMFL = “Y” and AESER = “Y”) by SOC and PT in the same layout and with the same sort order as Table 14.3.1.1. The TEAEs by maximum severity and by relationship to the study treatment are summarised in the supportive tables of the CSR.

### 9.3 Clinical laboratory evaluations: summary by visit

The laboratory parameters of haematology and chemistry (ALT, AST, total bilirubin, haemoglobin, neutrophils and platelets) are summarised in Table 14.3.4.1 on the SAF. For each parameter, the observed values and the changes from baseline are summarised by treatment group and by scheduled visit (Cycle 2, Day 1 up to Cycle 29, Day 1) using the number of subjects with a non-missing value, the mean, the SD, the median, the minimum and the maximum. The baseline row (ABLFL = “Y”) is presented for the subjects who contribute to the post-baseline visits, and only the post-baseline records collected on treatment (ONTRTFL = “Y”) are used. The parameters are presented in the order ALT, AST, total bilirubin, haemoglobin, neutrophils and platelets, with the unit of the measurement shown in the parameter label. The records are identified in ADLB by the PARAMCD values ALT, AST, BILI, HGB, NEUT and PLAT. The precision of the statistics follows Section 5.5, with the precision of the original data taken from the laboratory report of each parameter.

### 9.4 Shift tables to the worst post-baseline category

Table 14.3.4.2 presents, for each parameter, the shift from the baseline normal-range category to the worst post-baseline normal-range category. The baseline category is derived from the variable BNRIND and takes the values “Low”, “Normal” and “High”; subjects without a baseline value are shown in a “Missing” row. The post-baseline category is derived from ANRIND over all on-treatment records (ONTRTFL = “Y”), scheduled and unscheduled, and the worst category is the one furthest from the normal range: “High” if any value is above the upper limit of the normal range, otherwise “Low” if any value is below the lower limit, otherwise “Normal”. A subject with values both above and below the normal range is counted as “High”. The table shows, for each parameter and treatment group, the number and the percentage of subjects in each combination of the baseline category (rows) and the worst post-baseline category (columns); the percentage is calculated with the number of subjects with at least one post-baseline value for that parameter in the treatment group as the denominator, which is the Total row of the table. Subjects without any post-baseline value for a parameter are not included in the table for that parameter.

### 9.5 Vital signs

Vital signs (systolic and diastolic blood pressure, pulse rate, body temperature and body weight) are summarised on the SAF by visit with the observed values and the changes from baseline, using the same descriptive statistics and the same visit rules as the laboratory data. The summary of vital signs is provided in the CSR appendix and is not included in the main set of planned outputs of Appendix A.

### 9.6 Exposure and other safety assessments

The duration of exposure, the dose modifications and the concomitant medications are summarised as described in Section 6. Deaths, including the cause of death and the time of death in relation to the last dose, are listed and summarised by treatment group.

## 10. Listings

Listings are produced for the Safety Analysis Set and are sorted by the treatment group (Placebo, Drug A 10 mg, Drug A 20 mg), the subject identifier and the date of the event, unless stated otherwise. The listings that are included in the main set of planned outputs are the listing of serious adverse events (Listing 16.2.7.1), which contains all serious adverse events (treatment-emergent or not) of the SAF, including the subject identifier, age, sex, the verbatim term, the SOC and the PT, the start and stop dates (with the study day), the severity, the relationship to the study treatment, the action taken with the study treatment, and the outcome. The following listings are provided in the CSR appendix and are produced on the populations indicated: subject disposition (Enrolled), major protocol deviations (FAS), demographic data (FAS), all adverse events (SAF), adverse events leading to discontinuation (SAF), deaths (SAF), laboratory values outside the normal range (SAF) and the tumour assessments (FAS).

## 11. Changes from the Protocol

The following differences from the statistical sections of the protocol (Version 3.0) are introduced in this SAP.

The protocol describes the analysis of PFS by the log-rank test only. This SAP adds the stratified Cox model for the estimation of the hazard ratio and the confidence interval, and defines the censoring rules for missed assessments and new anticancer therapy.

The protocol states that the Efficacy Evaluable population is the main population for the efficacy analysis. After the protocol was written, it was decided, in line with the intention-to-treat principle, that the FAS is the main population and that the Efficacy Evaluable population is used for sensitivity analysis.

The protocol defines the safety reporting period as 28 days after the last dose. In line with the sponsor’s standard, the period used in this SAP is 30 days.

The summary “All Drug A” has been added to the adverse event tables and to the demographic tables.

These changes will be described in the CSR.

## 12. References

Brookmeyer R, Crowley J. A confidence interval for the median survival time. Biometrics. 1982;38:29-41.

Cox DR. Regression models and life-tables. Journal of the Royal Statistical Society, Series B. 1972;34:187-220.

Eisenhauer EA, Therasse P, Bogaerts J, et al. New response evaluation criteria in solid tumours: Revised RECIST guideline (version 1.1). European Journal of Cancer. 2009;45:228-247.

ICH Harmonised Tripartite Guideline E9: Statistical Principles for Clinical Trials. 1998.

ICH Harmonised Tripartite Guideline E3: Structure and Content of Clinical Study Reports. 1995.

Study DMY-001 Protocol, Version 3.0, including Amendments 1 and 2.

Study DMY-001 TLF Shells, Version 1.0.

## Appendix A. List of Planned Tables, Figures and Listings

| Number | Title | Population | Treatment variable |
| --- | --- | --- | --- |
| 14.1.1 | Demographic and Baseline Characteristics | Safety Analysis Set | TRT01A |
| 14.1.2 | Demographic and Baseline Characteristics | Full Analysis Set | TRT01P |
| 14.2.1 | Kaplan-Meier Plot of Progression-Free Survival | Full Analysis Set | TRT01P |
| 14.3.1.1 | Treatment-Emergent Adverse Events by SOC and PT | Safety Analysis Set | TRT01A |
| 14.3.1.2 | Serious Treatment-Emergent Adverse Events by SOC and PT | Safety Analysis Set | TRT01A |
| 14.3.4.1 | Summary of Laboratory Parameters and Change from Baseline by Visit | Safety Analysis Set | TRT01A |
| 14.3.4.2 | Shift from Baseline to Worst Post-Baseline Normal Range Category | Safety Analysis Set | TRT01A |
| 16.2.7.1 | Listing of Serious Adverse Events | Safety Analysis Set | TRT01A |

## Appendix B. Abbreviations

The abbreviations used in this document are listed on the page entitled “Abbreviations” before Section 1.
