# scraping (mocked) -------------------------------------------------------

test_that("latest_rtt_file returns expected ZIP file link", {
  # Create a mock version of obtain_links
  mock_obtain_links <- function(url) {
    if (
      url ==
        "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/"
    ) {
      return(c(
        `Skip to main content` = "#main-content",
        `read more about our cookies` = "https://www.england.nhs.uk/privacy-policy/",
        Home = "https://www.england.nhs.uk/",
        News = "https://www.england.nhs.uk/news/",
        Publications = "https://www.england.nhs.uk/publication/",
        Statistics = "https://www.england.nhs.uk/statistics/",
        Blogs = "https://www.england.nhs.uk/blogs/",
        Events = "https://www.england.nhs.uk/events/",
        `Contact us` = "https://www.england.nhs.uk/contact-us/",
        "https://www.england.nhs.uk/ourwork/",
        `About us` = "https://www.england.nhs.uk/about/",
        `Our work` = "https://www.england.nhs.uk/ourwork",
        Commissioning = "https://www.england.nhs.uk/commissioning/",
        `Get involved` = "https://www.england.nhs.uk/participation/",
        Statistics = "https://www.england.nhs.uk/statistics",
        `Statistical work areas` = "https://www.england.nhs.uk/statistics/statistical-work-areas/",
        `Acute provider table` = "https://www.england.nhs.uk/statistics/statistical-work-areas/acute-provider-table/",
        `2-hour Urgent Community Response` = "https://www.england.nhs.uk/statistics/statistical-work-areas/2-hour-urgent-community-response/",
        `A&E Attendances and Emergency Admissions` = "https://www.england.nhs.uk/statistics/statistical-work-areas/ae-waiting-times-and-activity/",
        `Ambulance Quality Indicators` = "https://www.england.nhs.uk/statistics/statistical-work-areas/ambulance-quality-indicators/",
        `Bed Availability and Occupancy` = "https://www.england.nhs.uk/statistics/statistical-work-areas/bed-availability-and-occupancy/",
        `Cancelled Elective Operations` = "https://www.england.nhs.uk/statistics/statistical-work-areas/cancelled-elective-operations/",
        `National Cancer Patient Experience Survey` = "https://www.england.nhs.uk/statistics/statistical-work-areas/cancer-patient-experience-survey/",
        `Under 16 Cancer Patient Experience Survey` = "https://www.england.nhs.uk/statistics/statistical-work-areas/under-16-cancer-patient-experience-survey/",
        `Cancer Waiting Times` = "https://www.england.nhs.uk/statistics/statistical-work-areas/cancer-waiting-times/",
        `Community health services waiting lists` = "https://www.england.nhs.uk/statistics/statistical-work-areas/community-health-services-waiting-lists/",
        `Continuing Healthcare and NHS-funded Nursing Care` = "https://www.england.nhs.uk/statistics/statistical-work-areas/nhs-chc-fnc/",
        `COVID-19 Hospital Activity` = "https://www.england.nhs.uk/statistics/statistical-work-areas/covid-19-hospital-activity/",
        `Critical Care Bed Capacity and Urgent Operations Cancelled` = "https://www.england.nhs.uk/statistics/statistical-work-areas/critical-care-capacity/",
        `Dental commissioning` = "https://www.england.nhs.uk/statistics/statistical-work-areas/dental-commissioning/",
        `Dental Workforce` = "https://www.england.nhs.uk/statistics/statistical-work-areas/dental-workforce/",
        `Diagnostic Imaging Dataset` = "https://www.england.nhs.uk/statistics/statistical-work-areas/diagnostic-imaging-dataset/",
        `Diagnostics Waiting Times and Activity` = "https://www.england.nhs.uk/statistics/statistical-work-areas/diagnostics-waiting-times-and-activity/",
        `Discharge Delays` = "https://www.england.nhs.uk/statistics/statistical-work-areas/discharge-delays/",
        `Friends and Family Test` = "https://www.england.nhs.uk/statistics/statistical-work-areas/friends-and-family-test/",
        `Genomic Testing activity` = "https://www.england.nhs.uk/statistics/statistical-work-areas/genomic-testing-activity/",
        `GP Patient Survey` = "https://www.england.nhs.uk/statistics/statistical-work-areas/gp-patient-survey/",
        `Health Visitors` = "https://www.england.nhs.uk/statistics/statistical-work-areas/health-visitors/",
        `Integrated Urgent Care` = "https://www.england.nhs.uk/statistics/statistical-work-areas/iucadc-new-from-april-2021/",
        `Intermediate Care` = "https://www.england.nhs.uk/statistics/statistical-work-areas/intermediate-care/",
        `Martha’s Rule` = "https://www.england.nhs.uk/statistics/statistical-work-areas/marthas-rule/",
        `Mental health: children and young people with an eating disorder waiting times` = "https://www.england.nhs.uk/statistics/statistical-work-areas/cyped-waiting-times/",
        `Mental health: physical health checks for people with severe mental illness` = "https://www.england.nhs.uk/statistics/statistical-work-areas/serious-mental-illness-smi/",
        `Mixed-sex accommodation` = "https://www.england.nhs.uk/statistics/statistical-work-areas/mixed-sex-accommodation/",
        `National Diabetes Experience Survey (NDES)` = "https://www.england.nhs.uk/statistics/statistical-work-areas/national-diabetes-experience-survey-ndes/",
        `National Patient and Staff Surveys` = "https://www.england.nhs.uk/statistics/statistical-work-areas/patient-surveys/",
        `NHS Staff Survey in England` = "https://www.england.nhs.uk/statistics/statistical-work-areas/nhs-staff-survey-in-england/",
        `Outpatient Recovery and Transformation` = "https://www.england.nhs.uk/statistics/statistical-work-areas/outpatient-transformation/",
        `Patient Reported Outcome Measures (PROMs)` = "https://www.england.nhs.uk/statistics/statistical-work-areas/proms/",
        `Patient safety data` = "https://www.england.nhs.uk/statistics/statistical-work-areas/patient-safety-data/",
        `Referral to Treatment (RTT) Waiting Times` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/",
        `Waiting List Minimum Data Set (WLMDS) Information` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/wlmds/",
        `Recovery of Elective Activity` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/recovery-of-elective_activity-mi/",
        `Consultant-led Referral to Treatment Waiting Times Data 2025-26` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2025-26/",
        `Consultant-led Referral to Treatment Waiting Times Rules and Guidance` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-guidance/",
        `Consultant-led Referral to Treatment Waiting Times Data 2024-25` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2024-25/",
        `Consultant-led Referral to Treatment Waiting Times Data 2023-24` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2023-24/",
        `Consultant-led Referral to Treatment Waiting Times Data 2022-23` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2022-23/",
        `Consultant-led Referral to Treatment Waiting Times Data 2021-22` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2021-22/",
        `Consultant-led Referral to Treatment Waiting Times Data 2020-21` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2020-21/",
        `Consultant-led Referral to Treatment Waiting Times Data 2019-20` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2019-20/",
        `Consultant-led Referral to Treatment Waiting Times Data 2018-19` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2018-19/",
        `Consultant-led Referral to Treatment Waiting Times Data 2017-18` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2017-18/",
        `Consultant-led Referral to Treatment Waiting Times Data 2016-17` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2016-17/",
        `Consultant-led Referral to Treatment Waiting Times Data 2015-16` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2015-16/",
        `Consultant-led Referral to Treatment Waiting Times Data 2014-15` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2014-15/",
        `Consultant-led Referral to Treatment Waiting Times Data 2013-14` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2013-14/",
        `Consultant-led Referral to Treatment Waiting Times Data 2012-13` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2012-13/",
        `Consultant-led Referral to Treatment Waiting Times Data 2011-12` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2011-12/",
        Screening = "https://www.england.nhs.uk/statistics/statistical-work-areas/screening/",
        `Urgent and Emergency Care Daily Situation Reports` = "https://www.england.nhs.uk/statistics/statistical-work-areas/uec-sitrep/",
        `Vaccinations: Child Immunisation` = "https://www.england.nhs.uk/statistics/statistical-work-areas/child-immunisation/",
        `Vaccinations: COVID-19` = "https://www.england.nhs.uk/statistics/statistical-work-areas/covid-19-vaccinations/",
        `Vaccinations: Flu` = "https://www.england.nhs.uk/statistics/statistical-work-areas/flu-vaccinations/",
        `Vaccinations: RSV` = "https://www.england.nhs.uk/statistics/statistical-work-areas/vaccinations-rsv/",
        `Vaccinations: Mpox` = "https://www.england.nhs.uk/statistics/statistical-work-areas/vaccinations-for-mpox/",
        `Vaccinations: Polio` = "https://www.england.nhs.uk/statistics/statistical-work-areas/polio-vaccinations-in-london-region/",
        `Venous thromboembolism (VTE) risk assessment` = "https://www.england.nhs.uk/statistics/statistical-work-areas/vte/",
        `Virtual Ward` = "https://www.england.nhs.uk/statistics/statistical-work-areas/virtual-ward/",
        `Wheelchair data collection` = "https://www.england.nhs.uk/statistics/statistical-work-areas/national-wheelchair/",
        `(Discontinued) Combined Performance Summary` = "https://www.england.nhs.uk/statistics/statistical-work-areas/combined-performance-summary/",
        `(Discontinued) COVID-19 Deaths` = "https://www.england.nhs.uk/statistics/statistical-work-areas/covid-19-deaths/",
        `(Discontinued) COVID-19 Post-Covid Assessment Service` = "https://www.england.nhs.uk/statistics/statistical-work-areas/covid-19-post-covid-assessment-service/",
        `(Discontinued) Delayed Transfers of Care` = "https://www.england.nhs.uk/statistics/statistical-work-areas/delayed-transfers-of-care/",
        `(Discontinued) Dementia Assessment and Referral` = "https://www.england.nhs.uk/statistics/statistical-work-areas/dementia/",
        `(Discontinued) Direct Access Audiology` = "https://www.england.nhs.uk/statistics/statistical-work-areas/direct-access-audiology/",
        `(Discontinued) Discharge delays (community)` = "https://www.england.nhs.uk/statistics/statistical-work-areas/discharge-delays-community-data/",
        `(Discontinued) Early Intervention in Psychosis Waiting Times` = "https://www.england.nhs.uk/statistics/statistical-work-areas/eip-waiting-times/",
        `(Discontinued) GP Extended Access` = "https://www.england.nhs.uk/statistics/statistical-work-areas/extended-access-general-practice/",
        `(Discontinued) Hospital Activity` = "https://www.england.nhs.uk/statistics/statistical-work-areas/hospital-activity/",
        `(Discontinued) Integrated Performance Measures Monitoring` = "https://www.england.nhs.uk/statistics/statistical-work-areas/integrated-performance-measures-monitoring/",
        `(Discontinued) Maternity and Breastfeeding` = "https://www.england.nhs.uk/statistics/statistical-work-areas/maternity-and-breastfeeding/",
        `(Discontinued) Mental Health Community Teams Activity` = "https://www.england.nhs.uk/statistics/statistical-work-areas/mental-health-community-teams-activity/",
        `(Discontinued) Patient Experience Scores Overall` = "https://www.england.nhs.uk/statistics/statistical-work-areas/pat-exp/",
        `(Discontinued) Referral for Outpatient` = "https://www.england.nhs.uk/statistics/statistical-work-areas/outpatient-referrals/",
        `(Discontinued) Winter Daily Situation Reports` = "https://www.england.nhs.uk/statistics/statistical-work-areas/winter-daily-sitreps/",
        `Supplementary information` = "https://www.england.nhs.uk/statistics/statistical-work-areas/supplementary-information/",
        `Critical care and General & Acute Beds – Urgent and Emergency Care Daily Situation Reports 2024-25` = "https://www.england.nhs.uk/statistics/critical-care-and-general-acute-beds-urgent-and-emergency-care-daily-situation-reports-2024-25/",
        `GP Patient Survey Dental Statistics, January to March 2025, England` = "https://www.england.nhs.uk/statistics/gp-patient-survey-dental-statistics-january-to-march-2025-england/",
        `12 months statistics calendar` = "https://www.england.nhs.uk/statistics/12-months-statistics-calendar/",
        `Collections timetable` = "https://www.england.nhs.uk/statistics/collections-timetable/",
        `COVID-19 and the production of statistics` = "https://www.england.nhs.uk/statistics/covid-19-and-the-production-of-statistics/",
        `General guidance for NHS England collections for data providers and commissioners` = "https://www.england.nhs.uk/statistics/guidance-prov-comms/",
        `Guidance on non-submission of mandatory returns` = "https://www.england.nhs.uk/statistics/guidance-non-submissions/",
        News = "https://www.england.nhs.uk/statistics/news/",
        `Statistics code of practice compliance` = "https://www.england.nhs.uk/statistics/code-compliance/",
        `Statistics contact us` = "https://www.england.nhs.uk/statistics/statistics-contact-us/",
        Home = "/",
        Statistics = "https://www.england.nhs.uk/statistics",
        `Statistical work areas` = "https://www.england.nhs.uk/statistics/statistical-work-areas/",
        "https://www.england.nhs.uk/statistics/wp-content/uploads/sites/2/2024/06/OfAcLogo-150x150.jpg",
        `2025-26 RTT waiting times data` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2025-26",
        `2024-25 RTT waiting times data` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2024-25",
        `2023-24 RTT waiting times data` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2023-24/",
        `2022-23 RTT waiting times data` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2022-23/",
        `2021-22 RTT waiting times data` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2021-22/",
        `2020-21 RTT waiting times data` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2020-21/",
        `2019-20 RTT waiting times data` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2019-20/",
        `2018-19 RTT waiting times data` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2018-19/",
        `2017-18 RTT waiting times data` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2017-18/",
        `2016-17 RTT waiting times data` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2016-17/",
        `2015-16 RTT waiting times data` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2015-16/",
        `2014-15 RTT waiting times data` = "https://www.england.nhs.uk/statistics/rtt-data-2014-15/",
        `2013-14 RTT waiting times data` = "https://www.england.nhs.uk/statistics/rtt-waiting-times/rtt-data-2013-14/",
        `2012-13 RTT waiting times data` = "https://www.england.nhs.uk/statistics/rtt-waiting-times/rtt-data-2012-13/",
        `2011-12 RTT waiting times data` = "https://www.england.nhs.uk/statistics/rtt-waiting-times/rtt-data-2011-12/",
        `Data prior to 2011-12 is currently still found here on the old RTT web page` = "http://webarchive.nationalarchives.gov.uk/20130107105354/http://www.dh.gov.uk/en/Publicationsandstatistics/Statistics/Performancedataandstatistics/ReferraltoTreatmentstatistics/index.htm",
        `Pre-release access list (PDF, 91K)` = "https://www.england.nhs.uk/statistics/wp-content/uploads/sites/2/2025/09/20250911-Pre-release-access-list-PDF-91K.pdf",
        `Download 2019_20 Annual Report (PDF, 734K)` = "https://www.england.nhs.uk/statistics/wp-content/uploads/sites/2/2020/11/RTT-Annual-Report-2019-20-2.pdf",
        `2019-20 Annual Report – spreadsheet (XLS 99K)` = "https://www.england.nhs.uk/statistics/wp-content/uploads/sites/2/2020/11/Annual-Report-2019-20-timeseries-including-missing-data-ests-XLS-62K.xls",
        `Download 2018_19 RTT Annual Report (PDF, 1336K)` = "https://www.england.nhs.uk/statistics/wp-content/uploads/sites/2/2019/06/RTT-Annual-Report-2018-19-v0.5.pdf",
        `2018_19 Annual Report – spreadsheet (XLS, 51K)` = "https://www.england.nhs.uk/statistics/wp-content/uploads/sites/2/2019/06/2018_19-Annual-Report-spreadsheet-XLS-51K.xls",
        `Download 2017_18 RTT Annual Report (PDF, 1295K)` = "https://www.england.nhs.uk/statistics/wp-content/uploads/sites/2/2018/06/RTT-Annual-Report-2017-18-PDF-1295K.pdf",
        `2017_18 Annual Report – spreadsheet (XLS, 51K)` = "https://www.england.nhs.uk/statistics/wp-content/uploads/sites/2/2018/06/2017_18-Annual-Report-spreadsheet-XLS-51K.xls",
        `Download 2016_17 RTT Annual Report (PDF, 1484K)` = "https://www.england.nhs.uk/statistics/wp-content/uploads/sites/2/2017/06/RTT-Annual-Report-2016-17-v0.9-final.pdf",
        `2016_17 Annual Report – spreadsheet (XLS, 48K)` = "https://www.england.nhs.uk/statistics/wp-content/uploads/sites/2/2017/06/2016_17-Annual-Report-spreadsheet-XLS-48K.xls",
        `Download 2015_16 RTT Annual Report v2 (PDF, 564K)` = "https://www.england.nhs.uk/statistics/wp-content/uploads/sites/2/2013/04/RTT-Annual-Report-2015-16-v3_final.pdf",
        `2015_16 Annual Report – spreadsheet (XLS, 46K)` = "https://www.england.nhs.uk/statistics/wp-content/uploads/sites/2/2013/04/2015_16-Annual-Report-spreadsheet-XLS-46K.xls",
        `Download 2014 Annual Report (PDF, 2985K)` = "https://www.england.nhs.uk/statistics/wp-content/uploads/sites/2/2013/04/RTT-Annual-Report-2014.pdf",
        `2014 Annual Report – spreadsheet (XLS, 46K)` = "https://www.england.nhs.uk/statistics/wp-content/uploads/sites/2/2013/04/RTT-Overview-Timeseries-to-Dec-2014-with-estimates-for-missing-data-v2.xls",
        `Download 2013 Annual Report (PDF, 1749K)` = "https://www.england.nhs.uk/statistics/wp-content/uploads/sites/2/2014/02/RTT-Annual-Report-2013-final.pdf",
        `Download 2012 Annual Report (PDF, 152K)` = "https://www.england.nhs.uk/statistics/wp-content/uploads/sites/2/2013/04/RTT-Annual-Report-2012.pdf",
        `Download 2011 Annual Report (PDF, 155K)` = "http://webarchive.nationalarchives.gov.uk/20130107105354/http://www.dh.gov.uk/prod_consum_dh/groups/dh_digitalassets/@dh/@en/@ps/@sta/@perf/documents/digitalasset/dh_132679.pdf",
        `Download 2010 Annual Report (PDF, 362K)` = "http://webarchive.nationalarchives.gov.uk/20130107105354/http://www.dh.gov.uk/prod_consum_dh/groups/dh_digitalassets/@dh/@en/@ps/@sta/@perf/documents/digitalasset/dh_124415.pdf",
        `Download 2009 Annual Report (PDF, 283K)` = "http://webarchive.nationalarchives.gov.uk/20130107105354/http://www.dh.gov.uk/prod_consum_dh/groups/dh_digitalassets/@dh/@en/@ps/@sta/@perf/documents/digitalasset/dh_112663.pdf",
        `Recovery of Elective Activity` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/recovery-of-elective_activity-mi/",
        `RTT WLMDS summary information` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/wlmds/",
        `RTT waiting times clock rules and FAQ` = "https://www.england.nhs.uk/statistics/rtt-waiting-times/rtt-guidance/",
        `Guide to waiting times for patients` = "https://www.nhs.uk/nhs-services/hospitals/guide-to-nhs-waiting-times-in-england/",
        `NHS website` = "http://www.nhs.uk",
        Statistics = "https://www.england.nhs.uk/statistics",
        `Statistical work areas` = "https://www.england.nhs.uk/statistics/statistical-work-areas/",
        `Acute provider table` = "https://www.england.nhs.uk/statistics/statistical-work-areas/acute-provider-table/",
        `2-hour Urgent Community Response` = "https://www.england.nhs.uk/statistics/statistical-work-areas/2-hour-urgent-community-response/",
        `A&E Attendances and Emergency Admissions` = "https://www.england.nhs.uk/statistics/statistical-work-areas/ae-waiting-times-and-activity/",
        `Ambulance Quality Indicators` = "https://www.england.nhs.uk/statistics/statistical-work-areas/ambulance-quality-indicators/",
        `Bed Availability and Occupancy` = "https://www.england.nhs.uk/statistics/statistical-work-areas/bed-availability-and-occupancy/",
        `Cancelled Elective Operations` = "https://www.england.nhs.uk/statistics/statistical-work-areas/cancelled-elective-operations/",
        `National Cancer Patient Experience Survey` = "https://www.england.nhs.uk/statistics/statistical-work-areas/cancer-patient-experience-survey/",
        `Under 16 Cancer Patient Experience Survey` = "https://www.england.nhs.uk/statistics/statistical-work-areas/under-16-cancer-patient-experience-survey/",
        `Cancer Waiting Times` = "https://www.england.nhs.uk/statistics/statistical-work-areas/cancer-waiting-times/",
        `Community health services waiting lists` = "https://www.england.nhs.uk/statistics/statistical-work-areas/community-health-services-waiting-lists/",
        `Continuing Healthcare and NHS-funded Nursing Care` = "https://www.england.nhs.uk/statistics/statistical-work-areas/nhs-chc-fnc/",
        `COVID-19 Hospital Activity` = "https://www.england.nhs.uk/statistics/statistical-work-areas/covid-19-hospital-activity/",
        `Critical Care Bed Capacity and Urgent Operations Cancelled` = "https://www.england.nhs.uk/statistics/statistical-work-areas/critical-care-capacity/",
        `Dental commissioning` = "https://www.england.nhs.uk/statistics/statistical-work-areas/dental-commissioning/",
        `Dental Workforce` = "https://www.england.nhs.uk/statistics/statistical-work-areas/dental-workforce/",
        `Diagnostic Imaging Dataset` = "https://www.england.nhs.uk/statistics/statistical-work-areas/diagnostic-imaging-dataset/",
        `Diagnostics Waiting Times and Activity` = "https://www.england.nhs.uk/statistics/statistical-work-areas/diagnostics-waiting-times-and-activity/",
        `Discharge Delays` = "https://www.england.nhs.uk/statistics/statistical-work-areas/discharge-delays/",
        `Friends and Family Test` = "https://www.england.nhs.uk/statistics/statistical-work-areas/friends-and-family-test/",
        `Genomic Testing activity` = "https://www.england.nhs.uk/statistics/statistical-work-areas/genomic-testing-activity/",
        `GP Patient Survey` = "https://www.england.nhs.uk/statistics/statistical-work-areas/gp-patient-survey/",
        `Health Visitors` = "https://www.england.nhs.uk/statistics/statistical-work-areas/health-visitors/",
        `Integrated Urgent Care` = "https://www.england.nhs.uk/statistics/statistical-work-areas/iucadc-new-from-april-2021/",
        `Intermediate Care` = "https://www.england.nhs.uk/statistics/statistical-work-areas/intermediate-care/",
        `Martha’s Rule` = "https://www.england.nhs.uk/statistics/statistical-work-areas/marthas-rule/",
        `Mental health: children and young people with an eating disorder waiting times` = "https://www.england.nhs.uk/statistics/statistical-work-areas/cyped-waiting-times/",
        `Mental health: physical health checks for people with severe mental illness` = "https://www.england.nhs.uk/statistics/statistical-work-areas/serious-mental-illness-smi/",
        `Mixed-sex accommodation` = "https://www.england.nhs.uk/statistics/statistical-work-areas/mixed-sex-accommodation/",
        `National Diabetes Experience Survey (NDES)` = "https://www.england.nhs.uk/statistics/statistical-work-areas/national-diabetes-experience-survey-ndes/",
        `National Patient and Staff Surveys` = "https://www.england.nhs.uk/statistics/statistical-work-areas/patient-surveys/",
        `NHS Staff Survey in England` = "https://www.england.nhs.uk/statistics/statistical-work-areas/nhs-staff-survey-in-england/",
        `Outpatient Recovery and Transformation` = "https://www.england.nhs.uk/statistics/statistical-work-areas/outpatient-transformation/",
        `Patient Reported Outcome Measures (PROMs)` = "https://www.england.nhs.uk/statistics/statistical-work-areas/proms/",
        `Patient safety data` = "https://www.england.nhs.uk/statistics/statistical-work-areas/patient-safety-data/",
        `Referral to Treatment (RTT) Waiting Times` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/",
        `Waiting List Minimum Data Set (WLMDS) Information` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/wlmds/",
        `Recovery of Elective Activity` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/recovery-of-elective_activity-mi/",
        `Consultant-led Referral to Treatment Waiting Times Data 2025-26` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2025-26/",
        `Consultant-led Referral to Treatment Waiting Times Rules and Guidance` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-guidance/",
        `Consultant-led Referral to Treatment Waiting Times Data 2024-25` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2024-25/",
        `Consultant-led Referral to Treatment Waiting Times Data 2023-24` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2023-24/",
        `Consultant-led Referral to Treatment Waiting Times Data 2022-23` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2022-23/",
        `Consultant-led Referral to Treatment Waiting Times Data 2021-22` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2021-22/",
        `Consultant-led Referral to Treatment Waiting Times Data 2020-21` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2020-21/",
        `Consultant-led Referral to Treatment Waiting Times Data 2019-20` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2019-20/",
        `Consultant-led Referral to Treatment Waiting Times Data 2018-19` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2018-19/",
        `Consultant-led Referral to Treatment Waiting Times Data 2017-18` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2017-18/",
        `Consultant-led Referral to Treatment Waiting Times Data 2016-17` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2016-17/",
        `Consultant-led Referral to Treatment Waiting Times Data 2015-16` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2015-16/",
        `Consultant-led Referral to Treatment Waiting Times Data 2014-15` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2014-15/",
        `Consultant-led Referral to Treatment Waiting Times Data 2013-14` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2013-14/",
        `Consultant-led Referral to Treatment Waiting Times Data 2012-13` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2012-13/",
        `Consultant-led Referral to Treatment Waiting Times Data 2011-12` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2011-12/",
        Screening = "https://www.england.nhs.uk/statistics/statistical-work-areas/screening/",
        `Urgent and Emergency Care Daily Situation Reports` = "https://www.england.nhs.uk/statistics/statistical-work-areas/uec-sitrep/",
        `Vaccinations: Child Immunisation` = "https://www.england.nhs.uk/statistics/statistical-work-areas/child-immunisation/",
        `Vaccinations: COVID-19` = "https://www.england.nhs.uk/statistics/statistical-work-areas/covid-19-vaccinations/",
        `Vaccinations: Flu` = "https://www.england.nhs.uk/statistics/statistical-work-areas/flu-vaccinations/",
        `Vaccinations: RSV` = "https://www.england.nhs.uk/statistics/statistical-work-areas/vaccinations-rsv/",
        `Vaccinations: Mpox` = "https://www.england.nhs.uk/statistics/statistical-work-areas/vaccinations-for-mpox/",
        `Vaccinations: Polio` = "https://www.england.nhs.uk/statistics/statistical-work-areas/polio-vaccinations-in-london-region/",
        `Venous thromboembolism (VTE) risk assessment` = "https://www.england.nhs.uk/statistics/statistical-work-areas/vte/",
        `Virtual Ward` = "https://www.england.nhs.uk/statistics/statistical-work-areas/virtual-ward/",
        `Wheelchair data collection` = "https://www.england.nhs.uk/statistics/statistical-work-areas/national-wheelchair/",
        `(Discontinued) Combined Performance Summary` = "https://www.england.nhs.uk/statistics/statistical-work-areas/combined-performance-summary/",
        `(Discontinued) COVID-19 Deaths` = "https://www.england.nhs.uk/statistics/statistical-work-areas/covid-19-deaths/",
        `(Discontinued) COVID-19 Post-Covid Assessment Service` = "https://www.england.nhs.uk/statistics/statistical-work-areas/covid-19-post-covid-assessment-service/",
        `(Discontinued) Delayed Transfers of Care` = "https://www.england.nhs.uk/statistics/statistical-work-areas/delayed-transfers-of-care/",
        `(Discontinued) Dementia Assessment and Referral` = "https://www.england.nhs.uk/statistics/statistical-work-areas/dementia/",
        `(Discontinued) Direct Access Audiology` = "https://www.england.nhs.uk/statistics/statistical-work-areas/direct-access-audiology/",
        `(Discontinued) Discharge delays (community)` = "https://www.england.nhs.uk/statistics/statistical-work-areas/discharge-delays-community-data/",
        `(Discontinued) Early Intervention in Psychosis Waiting Times` = "https://www.england.nhs.uk/statistics/statistical-work-areas/eip-waiting-times/",
        `(Discontinued) GP Extended Access` = "https://www.england.nhs.uk/statistics/statistical-work-areas/extended-access-general-practice/",
        `(Discontinued) Hospital Activity` = "https://www.england.nhs.uk/statistics/statistical-work-areas/hospital-activity/",
        `(Discontinued) Integrated Performance Measures Monitoring` = "https://www.england.nhs.uk/statistics/statistical-work-areas/integrated-performance-measures-monitoring/",
        `(Discontinued) Maternity and Breastfeeding` = "https://www.england.nhs.uk/statistics/statistical-work-areas/maternity-and-breastfeeding/",
        `(Discontinued) Mental Health Community Teams Activity` = "https://www.england.nhs.uk/statistics/statistical-work-areas/mental-health-community-teams-activity/",
        `(Discontinued) Patient Experience Scores Overall` = "https://www.england.nhs.uk/statistics/statistical-work-areas/pat-exp/",
        `(Discontinued) Referral for Outpatient` = "https://www.england.nhs.uk/statistics/statistical-work-areas/outpatient-referrals/",
        `(Discontinued) Winter Daily Situation Reports` = "https://www.england.nhs.uk/statistics/statistical-work-areas/winter-daily-sitreps/",
        `Supplementary information` = "https://www.england.nhs.uk/statistics/statistical-work-areas/supplementary-information/",
        `Critical care and General & Acute Beds – Urgent and Emergency Care Daily Situation Reports 2024-25` = "https://www.england.nhs.uk/statistics/critical-care-and-general-acute-beds-urgent-and-emergency-care-daily-situation-reports-2024-25/",
        `GP Patient Survey Dental Statistics, January to March 2025, England` = "https://www.england.nhs.uk/statistics/gp-patient-survey-dental-statistics-january-to-march-2025-england/",
        `12 months statistics calendar` = "https://www.england.nhs.uk/statistics/12-months-statistics-calendar/",
        `Collections timetable` = "https://www.england.nhs.uk/statistics/collections-timetable/",
        `COVID-19 and the production of statistics` = "https://www.england.nhs.uk/statistics/covid-19-and-the-production-of-statistics/",
        `General guidance for NHS England collections for data providers and commissioners` = "https://www.england.nhs.uk/statistics/guidance-prov-comms/",
        `Guidance on non-submission of mandatory returns` = "https://www.england.nhs.uk/statistics/guidance-non-submissions/",
        News = "https://www.england.nhs.uk/statistics/news/",
        `Statistics code of practice compliance` = "https://www.england.nhs.uk/statistics/code-compliance/",
        `Statistics contact us` = "https://www.england.nhs.uk/statistics/statistics-contact-us/",
        `Terms and conditions` = "https://www.england.nhs.uk/terms-and-conditions/",
        `Privacy and cookies` = "https://www.england.nhs.uk/privacy-policy/",
        `Social media and comment moderation` = "https://www.england.nhs.uk/comment-policy/",
        `How could this website work better for you?` = "https://www.england.nhs.uk/contact-us/feedback/",
        `Accessibility statement` = "https://www.england.nhs.uk/accessibility/",
        `Open Government Licence v3.0` = "https://www.nationalarchives.gov.uk/doc/open-government-licence/version/3/",
        `Follow us on Twitter` = "http://www.twitter.com/NHSEngland",
        `Visit us on LinkedIn` = "https://www.linkedin.com/company/nhsengland",
        `Watch videos on YouTube` = "http://www.youtube.com/thenhsengland",
        `View photos on Flickr` = "http://www.flickr.com/photos/nhsengland",
        `All RSS` = "http://feeds.feedburner.com/NHSCBoard",
        "https://www.nhs.uk/"
      ))
    } else if (
      url ==
        "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2025-26"
    ) {
      return(c(
        `Skip to main content` = "#main-content",
        `read more about our cookies` = "https://www.england.nhs.uk/privacy-policy/",
        Home = "https://www.england.nhs.uk/",
        News = "https://www.england.nhs.uk/news/",
        Publications = "https://www.england.nhs.uk/publication/",
        Statistics = "https://www.england.nhs.uk/statistics/",
        Blogs = "https://www.england.nhs.uk/blogs/",
        Events = "https://www.england.nhs.uk/events/",
        `Contact us` = "https://www.england.nhs.uk/contact-us/",
        "https://www.england.nhs.uk/ourwork/",
        `About us` = "https://www.england.nhs.uk/about/",
        `Our work` = "https://www.england.nhs.uk/ourwork",
        Commissioning = "https://www.england.nhs.uk/commissioning/",
        `Get involved` = "https://www.england.nhs.uk/participation/",
        Statistics = "https://www.england.nhs.uk/statistics",
        `Statistical work areas` = "https://www.england.nhs.uk/statistics/statistical-work-areas/",
        `Acute provider table` = "https://www.england.nhs.uk/statistics/statistical-work-areas/acute-provider-table/",
        `2-hour Urgent Community Response` = "https://www.england.nhs.uk/statistics/statistical-work-areas/2-hour-urgent-community-response/",
        `A&E Attendances and Emergency Admissions` = "https://www.england.nhs.uk/statistics/statistical-work-areas/ae-waiting-times-and-activity/",
        `Ambulance Quality Indicators` = "https://www.england.nhs.uk/statistics/statistical-work-areas/ambulance-quality-indicators/",
        `Bed Availability and Occupancy` = "https://www.england.nhs.uk/statistics/statistical-work-areas/bed-availability-and-occupancy/",
        `Cancelled Elective Operations` = "https://www.england.nhs.uk/statistics/statistical-work-areas/cancelled-elective-operations/",
        `National Cancer Patient Experience Survey` = "https://www.england.nhs.uk/statistics/statistical-work-areas/cancer-patient-experience-survey/",
        `Under 16 Cancer Patient Experience Survey` = "https://www.england.nhs.uk/statistics/statistical-work-areas/under-16-cancer-patient-experience-survey/",
        `Cancer Waiting Times` = "https://www.england.nhs.uk/statistics/statistical-work-areas/cancer-waiting-times/",
        `Community health services waiting lists` = "https://www.england.nhs.uk/statistics/statistical-work-areas/community-health-services-waiting-lists/",
        `Continuing Healthcare and NHS-funded Nursing Care` = "https://www.england.nhs.uk/statistics/statistical-work-areas/nhs-chc-fnc/",
        `COVID-19 Hospital Activity` = "https://www.england.nhs.uk/statistics/statistical-work-areas/covid-19-hospital-activity/",
        `Critical Care Bed Capacity and Urgent Operations Cancelled` = "https://www.england.nhs.uk/statistics/statistical-work-areas/critical-care-capacity/",
        `Dental commissioning` = "https://www.england.nhs.uk/statistics/statistical-work-areas/dental-commissioning/",
        `Dental Workforce` = "https://www.england.nhs.uk/statistics/statistical-work-areas/dental-workforce/",
        `Diagnostic Imaging Dataset` = "https://www.england.nhs.uk/statistics/statistical-work-areas/diagnostic-imaging-dataset/",
        `Diagnostics Waiting Times and Activity` = "https://www.england.nhs.uk/statistics/statistical-work-areas/diagnostics-waiting-times-and-activity/",
        `Discharge Delays` = "https://www.england.nhs.uk/statistics/statistical-work-areas/discharge-delays/",
        `Friends and Family Test` = "https://www.england.nhs.uk/statistics/statistical-work-areas/friends-and-family-test/",
        `Genomic Testing activity` = "https://www.england.nhs.uk/statistics/statistical-work-areas/genomic-testing-activity/",
        `GP Patient Survey` = "https://www.england.nhs.uk/statistics/statistical-work-areas/gp-patient-survey/",
        `Health Visitors` = "https://www.england.nhs.uk/statistics/statistical-work-areas/health-visitors/",
        `Integrated Urgent Care` = "https://www.england.nhs.uk/statistics/statistical-work-areas/iucadc-new-from-april-2021/",
        `Intermediate Care` = "https://www.england.nhs.uk/statistics/statistical-work-areas/intermediate-care/",
        `Martha’s Rule` = "https://www.england.nhs.uk/statistics/statistical-work-areas/marthas-rule/",
        `Mental health: children and young people with an eating disorder waiting times` = "https://www.england.nhs.uk/statistics/statistical-work-areas/cyped-waiting-times/",
        `Mental health: physical health checks for people with severe mental illness` = "https://www.england.nhs.uk/statistics/statistical-work-areas/serious-mental-illness-smi/",
        `Mixed-sex accommodation` = "https://www.england.nhs.uk/statistics/statistical-work-areas/mixed-sex-accommodation/",
        `National Diabetes Experience Survey (NDES)` = "https://www.england.nhs.uk/statistics/statistical-work-areas/national-diabetes-experience-survey-ndes/",
        `National Patient and Staff Surveys` = "https://www.england.nhs.uk/statistics/statistical-work-areas/patient-surveys/",
        `NHS Staff Survey in England` = "https://www.england.nhs.uk/statistics/statistical-work-areas/nhs-staff-survey-in-england/",
        `Outpatient Recovery and Transformation` = "https://www.england.nhs.uk/statistics/statistical-work-areas/outpatient-transformation/",
        `Patient Reported Outcome Measures (PROMs)` = "https://www.england.nhs.uk/statistics/statistical-work-areas/proms/",
        `Patient safety data` = "https://www.england.nhs.uk/statistics/statistical-work-areas/patient-safety-data/",
        `Referral to Treatment (RTT) Waiting Times` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/",
        `Waiting List Minimum Data Set (WLMDS) Information` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/wlmds/",
        `Recovery of Elective Activity` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/recovery-of-elective_activity-mi/",
        `Consultant-led Referral to Treatment Waiting Times Data 2025-26` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2025-26/",
        `Consultant-led Referral to Treatment Waiting Times Rules and Guidance` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-guidance/",
        `Consultant-led Referral to Treatment Waiting Times Data 2024-25` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2024-25/",
        `Consultant-led Referral to Treatment Waiting Times Data 2023-24` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2023-24/",
        `Consultant-led Referral to Treatment Waiting Times Data 2022-23` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2022-23/",
        `Consultant-led Referral to Treatment Waiting Times Data 2021-22` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2021-22/",
        `Consultant-led Referral to Treatment Waiting Times Data 2020-21` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2020-21/",
        `Consultant-led Referral to Treatment Waiting Times Data 2019-20` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2019-20/",
        `Consultant-led Referral to Treatment Waiting Times Data 2018-19` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2018-19/",
        `Consultant-led Referral to Treatment Waiting Times Data 2017-18` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2017-18/",
        `Consultant-led Referral to Treatment Waiting Times Data 2016-17` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2016-17/",
        `Consultant-led Referral to Treatment Waiting Times Data 2015-16` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2015-16/",
        `Consultant-led Referral to Treatment Waiting Times Data 2014-15` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2014-15/",
        `Consultant-led Referral to Treatment Waiting Times Data 2013-14` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2013-14/",
        `Consultant-led Referral to Treatment Waiting Times Data 2012-13` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2012-13/",
        `Consultant-led Referral to Treatment Waiting Times Data 2011-12` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2011-12/",
        Screening = "https://www.england.nhs.uk/statistics/statistical-work-areas/screening/",
        `Urgent and Emergency Care Daily Situation Reports` = "https://www.england.nhs.uk/statistics/statistical-work-areas/uec-sitrep/",
        `Vaccinations: Child Immunisation` = "https://www.england.nhs.uk/statistics/statistical-work-areas/child-immunisation/",
        `Vaccinations: COVID-19` = "https://www.england.nhs.uk/statistics/statistical-work-areas/covid-19-vaccinations/",
        `Vaccinations: Flu` = "https://www.england.nhs.uk/statistics/statistical-work-areas/flu-vaccinations/",
        `Vaccinations: RSV` = "https://www.england.nhs.uk/statistics/statistical-work-areas/vaccinations-rsv/",
        `Vaccinations: Mpox` = "https://www.england.nhs.uk/statistics/statistical-work-areas/vaccinations-for-mpox/",
        `Vaccinations: Polio` = "https://www.england.nhs.uk/statistics/statistical-work-areas/polio-vaccinations-in-london-region/",
        `Venous thromboembolism (VTE) risk assessment` = "https://www.england.nhs.uk/statistics/statistical-work-areas/vte/",
        `Virtual Ward` = "https://www.england.nhs.uk/statistics/statistical-work-areas/virtual-ward/",
        `Wheelchair data collection` = "https://www.england.nhs.uk/statistics/statistical-work-areas/national-wheelchair/",
        `(Discontinued) Combined Performance Summary` = "https://www.england.nhs.uk/statistics/statistical-work-areas/combined-performance-summary/",
        `(Discontinued) COVID-19 Deaths` = "https://www.england.nhs.uk/statistics/statistical-work-areas/covid-19-deaths/",
        `(Discontinued) COVID-19 Post-Covid Assessment Service` = "https://www.england.nhs.uk/statistics/statistical-work-areas/covid-19-post-covid-assessment-service/",
        `(Discontinued) Delayed Transfers of Care` = "https://www.england.nhs.uk/statistics/statistical-work-areas/delayed-transfers-of-care/",
        `(Discontinued) Dementia Assessment and Referral` = "https://www.england.nhs.uk/statistics/statistical-work-areas/dementia/",
        `(Discontinued) Direct Access Audiology` = "https://www.england.nhs.uk/statistics/statistical-work-areas/direct-access-audiology/",
        `(Discontinued) Discharge delays (community)` = "https://www.england.nhs.uk/statistics/statistical-work-areas/discharge-delays-community-data/",
        `(Discontinued) Early Intervention in Psychosis Waiting Times` = "https://www.england.nhs.uk/statistics/statistical-work-areas/eip-waiting-times/",
        `(Discontinued) GP Extended Access` = "https://www.england.nhs.uk/statistics/statistical-work-areas/extended-access-general-practice/",
        `(Discontinued) Hospital Activity` = "https://www.england.nhs.uk/statistics/statistical-work-areas/hospital-activity/",
        `(Discontinued) Integrated Performance Measures Monitoring` = "https://www.england.nhs.uk/statistics/statistical-work-areas/integrated-performance-measures-monitoring/",
        `(Discontinued) Maternity and Breastfeeding` = "https://www.england.nhs.uk/statistics/statistical-work-areas/maternity-and-breastfeeding/",
        `(Discontinued) Mental Health Community Teams Activity` = "https://www.england.nhs.uk/statistics/statistical-work-areas/mental-health-community-teams-activity/",
        `(Discontinued) Patient Experience Scores Overall` = "https://www.england.nhs.uk/statistics/statistical-work-areas/pat-exp/",
        `(Discontinued) Referral for Outpatient` = "https://www.england.nhs.uk/statistics/statistical-work-areas/outpatient-referrals/",
        `(Discontinued) Winter Daily Situation Reports` = "https://www.england.nhs.uk/statistics/statistical-work-areas/winter-daily-sitreps/",
        `Supplementary information` = "https://www.england.nhs.uk/statistics/statistical-work-areas/supplementary-information/",
        Home = "/",
        Statistics = "https://www.england.nhs.uk/statistics",
        `Statistical work areas` = "https://www.england.nhs.uk/statistics/statistical-work-areas/",
        `Referral to Treatment (RTT) Waiting Times` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/",
        `Click here to return to main RTT page` = "https://www.england.nhs.uk/statistics/rtt-waiting-times/",
        `revisions policy.` = "https://www.england.nhs.uk/statistics/code-compliance/#Unifypolicy",
        Apr25 = "#Apr25",
        May25 = "#May25",
        Jun25 = "#Jun25",
        Jul25 = "#Jul25",
        `RTT Overview Timeseries Including Estimates for Missing Trusts Jul25 (XLS, 114K)` = "https://www.england.nhs.uk/statistics/wp-content/uploads/sites/2/2025/09/RTT-Overview-Timeseries-Including-Estimates-for-Missing-Trusts-Jul25-XLS-114K-92707.xlsx",
        `Download Waiting Times by Hospital Trust Jul25 (XLS, 10M)` = "https://www.england.nhs.uk/statistics/wp-content/uploads/sites/2/2025/09/Download-Waiting-Times-by-Hospital-Trust-Jul25-XLS-10M-92707.xls",
        `RTT statistical press notice Jul25 (PDF, 466K)` = "https://www.england.nhs.uk/statistics/wp-content/uploads/sites/2/2025/09/Jul25-RTT-SPN-Publication-PDF-466K-92707.pdf",
        `Full CSV data file Jul25 (ZIP, 4M)` = "https://www.england.nhs.uk/statistics/wp-content/uploads/sites/2/2025/09/Full-CSV-data-file-Jul25-ZIP-4M-92707.zip",
        NA,
        `Incomplete Commissioner Jul25 (XLSX, 4M)` = "https://www.england.nhs.uk/statistics/wp-content/uploads/sites/2/2025/09/Incomplete-Commissioner-Jul25-XLSX-4M-92707.xlsx",
        `Incomplete Provider Jul25 (XLSX, 9M)` = "https://www.england.nhs.uk/statistics/wp-content/uploads/sites/2/2025/09/Incomplete-Provider-Jul25-XLSX-9M-92707.xlsx",
        `Admitted Commissioner Jul25 (XLSX, 2M)` = "https://www.england.nhs.uk/statistics/wp-content/uploads/sites/2/2025/09/Admitted-Commissioner-Jul25-XLSX-2M-92707.xlsx",
        `NonAdmitted Commissioner Jul25 (XLSX, 2M)` = "https://www.england.nhs.uk/statistics/wp-content/uploads/sites/2/2025/09/NonAdmitted-Commissioner-Jul25-XLSX-2M-92707.xlsx",
        `New Periods Commissioner Jul25 (XLSX, 157K)` = "https://www.england.nhs.uk/statistics/wp-content/uploads/sites/2/2025/09/New-Periods-Commissioner-Jul25-XLSX-157K-92707.xlsx",
        `Admitted Provider Jul25 (XLSX, 4M)` = "https://www.england.nhs.uk/statistics/wp-content/uploads/sites/2/2025/09/Admitted-Provider-Jul25-XLSX-4M-92707.xlsx",
        `NonAdmitted Provider Jul25 (XLSX, 4M)` = "https://www.england.nhs.uk/statistics/wp-content/uploads/sites/2/2025/09/NonAdmitted-Provider-Jul25-XLSX-4M-92707.xlsx",
        `New Periods Provider Jul25 (XLSX, 352K)` = "https://www.england.nhs.uk/statistics/wp-content/uploads/sites/2/2025/09/New-Periods-Provider-Jul25-XLSX-352K-92707.xlsx",
        `Full CSV data file Jul25 (ZIP, 4M)` = "https://www.england.nhs.uk/statistics/wp-content/uploads/sites/2/2025/09/Full-CSV-data-file-Jul25-ZIP-4M-92707.zip",
        NA,
        `Incomplete Commissioner Jun25 (XLSX, 4M)` = "https://www.england.nhs.uk/statistics/wp-content/uploads/sites/2/2025/08/Incomplete-Commissioner-Jun25-XLSX-4M-94367.xlsx",
        `Incomplete Provider Jun25 (XLSX, 9M)` = "https://www.england.nhs.uk/statistics/wp-content/uploads/sites/2/2025/08/Incomplete-Provider-Jun25-XLSX-9M-94367.xlsx",
        `Admitted Commissioner Jun25 (XLSX, 2M)` = "https://www.england.nhs.uk/statistics/wp-content/uploads/sites/2/2025/08/Admitted-Commissioner-Jun25-XLSX-2M-94367.xlsx",
        `NonAdmitted Commissioner Jun25 (XLSX, 2M)` = "https://www.england.nhs.uk/statistics/wp-content/uploads/sites/2/2025/08/NonAdmitted-Commissioner-Jun25-XLSX-2M-94367.xlsx",
        `New Periods Commissioner Jun25 (XLSX, 157K)` = "https://www.england.nhs.uk/statistics/wp-content/uploads/sites/2/2025/08/New-Periods-Commissioner-Jun25-XLSX-157K-94367.xlsx",
        `Admitted Provider Jun25 (XLSX, 4M)` = "https://www.england.nhs.uk/statistics/wp-content/uploads/sites/2/2025/08/Admitted-Provider-Jun25-XLSX-4M-94367.xlsx",
        `NonAdmitted Provider Jun25 (XLSX, 4M)` = "https://www.england.nhs.uk/statistics/wp-content/uploads/sites/2/2025/08/NonAdmitted-Provider-Jun25-XLSX-4M-94367.xlsx",
        `New Periods Provider Jun25 (XLSX, 351K)` = "https://www.england.nhs.uk/statistics/wp-content/uploads/sites/2/2025/08/New-Periods-Provider-Jun25-XLSX-351K-94367.xlsx",
        `Full CSV data file Jun25 (ZIP, 4M)` = "https://www.england.nhs.uk/statistics/wp-content/uploads/sites/2/2025/08/Full-CSV-data-file-Jun25-ZIP-4M-94367.zip",
        NA,
        `Incomplete Commissioner May25 (XLSX, 4M)` = "https://www.england.nhs.uk/statistics/wp-content/uploads/sites/2/2025/07/Incomplete-Commissioner-May25-XLSX-4M-32711.xlsx",
        `Incomplete Provider May25 (XLSX, 9M)` = "https://www.england.nhs.uk/statistics/wp-content/uploads/sites/2/2025/07/Incomplete-Provider-May25-XLSX-9M-32711.xlsx",
        `Admitted Commissioner May25 (XLSX, 2M)` = "https://www.england.nhs.uk/statistics/wp-content/uploads/sites/2/2025/07/Admitted-Commissioner-May25-XLSX-2M-32711.xlsx",
        `NonAdmitted Commissioner May25 (XLSX, 2M)` = "https://www.england.nhs.uk/statistics/wp-content/uploads/sites/2/2025/07/NonAdmitted-Commissioner-May25-XLSX-2M-32711.xlsx",
        `New Periods Commissioner May25 (XLSX, 157K)` = "https://www.england.nhs.uk/statistics/wp-content/uploads/sites/2/2025/07/New-Periods-Commissioner-May25-XLSX-157K-32711.xlsx",
        `Admitted Provider May25 (XLSX, 4M)` = "https://www.england.nhs.uk/statistics/wp-content/uploads/sites/2/2025/07/Admitted-Provider-May25-XLSX-4M-32711.xlsx",
        `NonAdmitted Provider May25 (XLSX, 4M)` = "https://www.england.nhs.uk/statistics/wp-content/uploads/sites/2/2025/07/NonAdmitted-Provider-May25-XLSX-4M-32711.xlsx",
        `New Periods Provider May25 (XLSX, 349K)` = "https://www.england.nhs.uk/statistics/wp-content/uploads/sites/2/2025/07/New-Periods-Provider-May25-XLSX-349K-32711.xlsx",
        `Full CSV data file May25 (ZIP, 4M)` = "https://www.england.nhs.uk/statistics/wp-content/uploads/sites/2/2025/07/Full-CSV-data-file-May25-ZIP-4M-32711.zip",
        NA,
        `Incomplete Commissioner Apr25 (XLSX, 4M)` = "https://www.england.nhs.uk/statistics/wp-content/uploads/sites/2/2025/06/Incomplete-Commissioner-Apr25-XLSX-4M-77252.xlsx",
        `Incomplete Provider Apr25 (XLSX, 9M)` = "https://www.england.nhs.uk/statistics/wp-content/uploads/sites/2/2025/06/Incomplete-Provider-Apr25-XLSX-9M-77252.xlsx",
        `Admitted Commissioner Apr25 (XLSX, 2M)` = "https://www.england.nhs.uk/statistics/wp-content/uploads/sites/2/2025/06/Admitted-Commissioner-Apr25-XLSX-2M-77252.xlsx",
        `NonAdmitted Commissioner Apr25 (XLSX, 2M)` = "https://www.england.nhs.uk/statistics/wp-content/uploads/sites/2/2025/06/NonAdmitted-Commissioner-Apr25-XLSX-2M-77252.xlsx",
        `New Periods Commissioner Apr25 (XLSX, 157K)` = "https://www.england.nhs.uk/statistics/wp-content/uploads/sites/2/2025/06/New-Periods-Commissioner-Apr25-XLSX-157K-77252.xlsx",
        `Admitted Provider Apr25 (XLSX, 4M)` = "https://www.england.nhs.uk/statistics/wp-content/uploads/sites/2/2025/06/Admitted-Provider-Apr25-XLSX-4M-77252.xlsx",
        `NonAdmitted Provider Apr25 (XLSX, 4M)` = "https://www.england.nhs.uk/statistics/wp-content/uploads/sites/2/2025/06/NonAdmitted-Provider-Apr25-XLSX-4M-77252.xlsx",
        `New Periods Provider Apr25 (XLSX, 349K)` = "https://www.england.nhs.uk/statistics/wp-content/uploads/sites/2/2025/06/New-Periods-Provider-Apr25-XLSX-349K-77252.xlsx",
        `Full CSV data file Apr25 (ZIP, 4M)` = "https://www.england.nhs.uk/statistics/wp-content/uploads/sites/2/2025/06/Full-CSV-data-file-Apr25-ZIP-4M-77252.zip",
        Statistics = "https://www.england.nhs.uk/statistics",
        `Statistical work areas` = "https://www.england.nhs.uk/statistics/statistical-work-areas/",
        `Acute provider table` = "https://www.england.nhs.uk/statistics/statistical-work-areas/acute-provider-table/",
        `2-hour Urgent Community Response` = "https://www.england.nhs.uk/statistics/statistical-work-areas/2-hour-urgent-community-response/",
        `A&E Attendances and Emergency Admissions` = "https://www.england.nhs.uk/statistics/statistical-work-areas/ae-waiting-times-and-activity/",
        `Ambulance Quality Indicators` = "https://www.england.nhs.uk/statistics/statistical-work-areas/ambulance-quality-indicators/",
        `Bed Availability and Occupancy` = "https://www.england.nhs.uk/statistics/statistical-work-areas/bed-availability-and-occupancy/",
        `Cancelled Elective Operations` = "https://www.england.nhs.uk/statistics/statistical-work-areas/cancelled-elective-operations/",
        `National Cancer Patient Experience Survey` = "https://www.england.nhs.uk/statistics/statistical-work-areas/cancer-patient-experience-survey/",
        `Under 16 Cancer Patient Experience Survey` = "https://www.england.nhs.uk/statistics/statistical-work-areas/under-16-cancer-patient-experience-survey/",
        `Cancer Waiting Times` = "https://www.england.nhs.uk/statistics/statistical-work-areas/cancer-waiting-times/",
        `Community health services waiting lists` = "https://www.england.nhs.uk/statistics/statistical-work-areas/community-health-services-waiting-lists/",
        `Continuing Healthcare and NHS-funded Nursing Care` = "https://www.england.nhs.uk/statistics/statistical-work-areas/nhs-chc-fnc/",
        `COVID-19 Hospital Activity` = "https://www.england.nhs.uk/statistics/statistical-work-areas/covid-19-hospital-activity/",
        `Critical Care Bed Capacity and Urgent Operations Cancelled` = "https://www.england.nhs.uk/statistics/statistical-work-areas/critical-care-capacity/",
        `Dental commissioning` = "https://www.england.nhs.uk/statistics/statistical-work-areas/dental-commissioning/",
        `Dental Workforce` = "https://www.england.nhs.uk/statistics/statistical-work-areas/dental-workforce/",
        `Diagnostic Imaging Dataset` = "https://www.england.nhs.uk/statistics/statistical-work-areas/diagnostic-imaging-dataset/",
        `Diagnostics Waiting Times and Activity` = "https://www.england.nhs.uk/statistics/statistical-work-areas/diagnostics-waiting-times-and-activity/",
        `Discharge Delays` = "https://www.england.nhs.uk/statistics/statistical-work-areas/discharge-delays/",
        `Friends and Family Test` = "https://www.england.nhs.uk/statistics/statistical-work-areas/friends-and-family-test/",
        `Genomic Testing activity` = "https://www.england.nhs.uk/statistics/statistical-work-areas/genomic-testing-activity/",
        `GP Patient Survey` = "https://www.england.nhs.uk/statistics/statistical-work-areas/gp-patient-survey/",
        `Health Visitors` = "https://www.england.nhs.uk/statistics/statistical-work-areas/health-visitors/",
        `Integrated Urgent Care` = "https://www.england.nhs.uk/statistics/statistical-work-areas/iucadc-new-from-april-2021/",
        `Intermediate Care` = "https://www.england.nhs.uk/statistics/statistical-work-areas/intermediate-care/",
        `Martha’s Rule` = "https://www.england.nhs.uk/statistics/statistical-work-areas/marthas-rule/",
        `Mental health: children and young people with an eating disorder waiting times` = "https://www.england.nhs.uk/statistics/statistical-work-areas/cyped-waiting-times/",
        `Mental health: physical health checks for people with severe mental illness` = "https://www.england.nhs.uk/statistics/statistical-work-areas/serious-mental-illness-smi/",
        `Mixed-sex accommodation` = "https://www.england.nhs.uk/statistics/statistical-work-areas/mixed-sex-accommodation/",
        `National Diabetes Experience Survey (NDES)` = "https://www.england.nhs.uk/statistics/statistical-work-areas/national-diabetes-experience-survey-ndes/",
        `National Patient and Staff Surveys` = "https://www.england.nhs.uk/statistics/statistical-work-areas/patient-surveys/",
        `NHS Staff Survey in England` = "https://www.england.nhs.uk/statistics/statistical-work-areas/nhs-staff-survey-in-england/",
        `Outpatient Recovery and Transformation` = "https://www.england.nhs.uk/statistics/statistical-work-areas/outpatient-transformation/",
        `Patient Reported Outcome Measures (PROMs)` = "https://www.england.nhs.uk/statistics/statistical-work-areas/proms/",
        `Patient safety data` = "https://www.england.nhs.uk/statistics/statistical-work-areas/patient-safety-data/",
        `Referral to Treatment (RTT) Waiting Times` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/",
        `Waiting List Minimum Data Set (WLMDS) Information` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/wlmds/",
        `Recovery of Elective Activity` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/recovery-of-elective_activity-mi/",
        `Consultant-led Referral to Treatment Waiting Times Data 2025-26` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2025-26/",
        `Consultant-led Referral to Treatment Waiting Times Rules and Guidance` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-guidance/",
        `Consultant-led Referral to Treatment Waiting Times Data 2024-25` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2024-25/",
        `Consultant-led Referral to Treatment Waiting Times Data 2023-24` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2023-24/",
        `Consultant-led Referral to Treatment Waiting Times Data 2022-23` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2022-23/",
        `Consultant-led Referral to Treatment Waiting Times Data 2021-22` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2021-22/",
        `Consultant-led Referral to Treatment Waiting Times Data 2020-21` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2020-21/",
        `Consultant-led Referral to Treatment Waiting Times Data 2019-20` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2019-20/",
        `Consultant-led Referral to Treatment Waiting Times Data 2018-19` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2018-19/",
        `Consultant-led Referral to Treatment Waiting Times Data 2017-18` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2017-18/",
        `Consultant-led Referral to Treatment Waiting Times Data 2016-17` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2016-17/",
        `Consultant-led Referral to Treatment Waiting Times Data 2015-16` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2015-16/",
        `Consultant-led Referral to Treatment Waiting Times Data 2014-15` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2014-15/",
        `Consultant-led Referral to Treatment Waiting Times Data 2013-14` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2013-14/",
        `Consultant-led Referral to Treatment Waiting Times Data 2012-13` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2012-13/",
        `Consultant-led Referral to Treatment Waiting Times Data 2011-12` = "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/rtt-data-2011-12/",
        Screening = "https://www.england.nhs.uk/statistics/statistical-work-areas/screening/",
        `Urgent and Emergency Care Daily Situation Reports` = "https://www.england.nhs.uk/statistics/statistical-work-areas/uec-sitrep/",
        `Vaccinations: Child Immunisation` = "https://www.england.nhs.uk/statistics/statistical-work-areas/child-immunisation/",
        `Vaccinations: COVID-19` = "https://www.england.nhs.uk/statistics/statistical-work-areas/covid-19-vaccinations/",
        `Vaccinations: Flu` = "https://www.england.nhs.uk/statistics/statistical-work-areas/flu-vaccinations/",
        `Vaccinations: RSV` = "https://www.england.nhs.uk/statistics/statistical-work-areas/vaccinations-rsv/",
        `Vaccinations: Mpox` = "https://www.england.nhs.uk/statistics/statistical-work-areas/vaccinations-for-mpox/",
        `Vaccinations: Polio` = "https://www.england.nhs.uk/statistics/statistical-work-areas/polio-vaccinations-in-london-region/",
        `Venous thromboembolism (VTE) risk assessment` = "https://www.england.nhs.uk/statistics/statistical-work-areas/vte/",
        `Virtual Ward` = "https://www.england.nhs.uk/statistics/statistical-work-areas/virtual-ward/",
        `Wheelchair data collection` = "https://www.england.nhs.uk/statistics/statistical-work-areas/national-wheelchair/",
        `(Discontinued) Combined Performance Summary` = "https://www.england.nhs.uk/statistics/statistical-work-areas/combined-performance-summary/",
        `(Discontinued) COVID-19 Deaths` = "https://www.england.nhs.uk/statistics/statistical-work-areas/covid-19-deaths/",
        `(Discontinued) COVID-19 Post-Covid Assessment Service` = "https://www.england.nhs.uk/statistics/statistical-work-areas/covid-19-post-covid-assessment-service/",
        `(Discontinued) Delayed Transfers of Care` = "https://www.england.nhs.uk/statistics/statistical-work-areas/delayed-transfers-of-care/",
        `(Discontinued) Dementia Assessment and Referral` = "https://www.england.nhs.uk/statistics/statistical-work-areas/dementia/",
        `(Discontinued) Direct Access Audiology` = "https://www.england.nhs.uk/statistics/statistical-work-areas/direct-access-audiology/",
        `(Discontinued) Discharge delays (community)` = "https://www.england.nhs.uk/statistics/statistical-work-areas/discharge-delays-community-data/",
        `(Discontinued) Early Intervention in Psychosis Waiting Times` = "https://www.england.nhs.uk/statistics/statistical-work-areas/eip-waiting-times/",
        `(Discontinued) GP Extended Access` = "https://www.england.nhs.uk/statistics/statistical-work-areas/extended-access-general-practice/",
        `(Discontinued) Hospital Activity` = "https://www.england.nhs.uk/statistics/statistical-work-areas/hospital-activity/",
        `(Discontinued) Integrated Performance Measures Monitoring` = "https://www.england.nhs.uk/statistics/statistical-work-areas/integrated-performance-measures-monitoring/",
        `(Discontinued) Maternity and Breastfeeding` = "https://www.england.nhs.uk/statistics/statistical-work-areas/maternity-and-breastfeeding/",
        `(Discontinued) Mental Health Community Teams Activity` = "https://www.england.nhs.uk/statistics/statistical-work-areas/mental-health-community-teams-activity/",
        `(Discontinued) Patient Experience Scores Overall` = "https://www.england.nhs.uk/statistics/statistical-work-areas/pat-exp/",
        `(Discontinued) Referral for Outpatient` = "https://www.england.nhs.uk/statistics/statistical-work-areas/outpatient-referrals/",
        `(Discontinued) Winter Daily Situation Reports` = "https://www.england.nhs.uk/statistics/statistical-work-areas/winter-daily-sitreps/",
        `Supplementary information` = "https://www.england.nhs.uk/statistics/statistical-work-areas/supplementary-information/",
        `Terms and conditions` = "https://www.england.nhs.uk/terms-and-conditions/",
        `Privacy and cookies` = "https://www.england.nhs.uk/privacy-policy/",
        `Social media and comment moderation` = "https://www.england.nhs.uk/comment-policy/",
        `How could this website work better for you?` = "https://www.england.nhs.uk/contact-us/feedback/",
        `Accessibility statement` = "https://www.england.nhs.uk/accessibility/",
        `Open Government Licence v3.0` = "https://www.nationalarchives.gov.uk/doc/open-government-licence/version/3/",
        `Follow us on Twitter` = "http://www.twitter.com/NHSEngland",
        `Visit us on LinkedIn` = "https://www.linkedin.com/company/nhsengland",
        `Watch videos on YouTube` = "http://www.youtube.com/thenhsengland",
        `View photos on Flickr` = "http://www.flickr.com/photos/nhsengland",
        `All RSS` = "http://feeds.feedburner.com/NHSCBoard",
        "https://www.nhs.uk/"
      ))
    } else {
      return(character(0))
    }
  }

  mock_download_unzip_files <- function(url) {
    return(test_sheet("20241130-RTT-November-2024-RBD.csv"))
  }

  # Use local_mocked_bindings to temporarily override obtain_links
  local_mocked_bindings(
    obtain_links = mock_obtain_links,
    download_unzip_files = mock_download_unzip_files
  )

  result <- latest_rtt_file(
    "https://www.england.nhs.uk/statistics/statistical-work-areas/rtt-waiting-times/"
  )

  expected <- c(
    "Full CSV data file Jul25 (ZIP, 4M)" = "https://www.england.nhs.uk/statistics/wp-content/uploads/sites/2/2025/09/Full-CSV-data-file-Jul25-ZIP-4M-92707.zip"
  )

  expect_equal(result, expected)

  # latest_rtt_date
  latest_date <- latest_rtt_date()
  expect_equal(
    latest_date,
    lubridate::ymd("2025-07-31")
  )

  orgs <- latest_orgs()

  expect_equal(
    names(orgs),
    c(
      "Provider Parent Org Code",
      "Provider Parent Name",
      "Provider Org Code",
      "Provider Org Name",
      "Commissioner Parent Org Code",
      "Commissioner Parent Name",
      "Commissioner Org Code",
      "Commissioner Org Name",
      "NHS Region Code",
      "NHS Region Name"
    ),
    info = "expected names in org lookup"
  )
})

test_that("obtain_links returns link urls named by their text", {
  httr2::local_mocked_responses(function(req) {
    httr2::response(
      status_code = 200,
      headers = "Content-Type: text/html",
      body = charToRaw(
        '<html><body>
          <a href="https://example.com/a.zip"> File A </a>
          <a href="https://example.com/b.zip">File B</a>
        </body></html>'
      )
    )
  })

  expect_identical(
    obtain_links("https://example.com/"),
    c(`File A` = "https://example.com/a.zip", `File B` = "https://example.com/b.zip")
  )
})

test_that("read_nhs_page treats the HTTP 202 bot challenge as a failure", {
  httr2::local_mocked_responses(function(req) {
    httr2::response(
      status_code = 202,
      headers = "Content-Type: text/html",
      body = charToRaw("<html><body>Challenge</body></html>")
    )
  })

  expect_error(
    read_nhs_page("https://example.com/"),
    "HTTP 202",
    class = "nhsrtt_scrape_failed"
  )
})

test_that("scrape_rtt_zip_links fails when there are no financial year links", {
  local_mocked_bindings(
    obtain_links = function(url) c(Home = "https://www.england.nhs.uk/")
  )

  expect_error(
    scrape_rtt_zip_links(rtt_landing_url, NULL, NULL),
    class = "nhsrtt_scrape_failed"
  )
})


# financial years ---------------------------------------------------------

test_that("select_financial_years selects years within the range", {
  financial_years <- c("2025-26 RTT data", "2024-25 RTT data", "2023-24 RTT data")

  expect_identical(
    select_financial_years(financial_years, year_start = 2024, year_end = 26),
    c(TRUE, TRUE, FALSE)
  )
  expect_identical(
    select_financial_years(financial_years, year_start = 2023, year_end = 24),
    c(FALSE, FALSE, TRUE)
  )
})

test_that("select_financial_years selects the latest year when no range is given", {
  expect_identical(
    select_financial_years(c("2024-25", "2025-26", "2023-24"), NULL, NULL),
    c(FALSE, TRUE, FALSE)
  )
})

test_that("monyr_to_date converts mmmyy within a string to a date", {
  expect_identical(
    monyr_to_date(c("Full CSV data file Jul25 (ZIP, 4M)", "Full-CSV-data-file-Oct21-revised-ZIP-3787K.zip")),
    as.Date(c("2025-07-01", "2021-10-01"))
  )
})


# WordPress API (mocked) --------------------------------------------------

test_that("wp_get combines every page of results", {
  httr2::local_mocked_responses(function(req) {
    page <- httr2::url_parse(req$url)$query$page
    page <- if (is.null(page)) 1 else as.numeric(page)

    httr2::response_json(
      headers = list(`X-WP-TotalPages` = "2"),
      body = list(list(id = page))
    )
  })

  result <- wp_get("media", parent = 1)

  expect_identical(purrr::map_int(result, "id"), c(1L, 2L))
})

test_that("wp_rtt_annual_pages finds the financial year pages below the landing page", {
  httr2::local_mocked_responses(function(req) {
    query <- httr2::url_parse(req$url)$query

    body <- if (!is.null(query$slug)) {
      list(
        list(id = 1, link = "https://example.com/other/rtt-waiting-times/"),
        list(id = 39788, link = rtt_landing_url)
      )
    } else if (identical(query$parent, "39788")) {
      list(
        list(id = 117980, slug = "rtt-data-2026-27"),
        list(id = 111296, slug = "rtt-data-2025-26"),
        list(id = 118873, slug = "rtt-statistics-user-guidance")
      )
    }

    httr2::response_json(headers = list(`X-WP-TotalPages` = "1"), body = body)
  })

  expect_identical(
    wp_rtt_annual_pages(rtt_landing_url),
    dplyr::tibble(
      id = c(117980, 111296),
      slug = c("rtt-data-2026-27", "rtt-data-2025-26"),
      financial_year = c("2026-27", "2025-26")
    )
  )
})

test_that("wp_zip_media returns an empty tibble when there are no files", {
  httr2::local_mocked_responses(function(req) {
    httr2::response_json(headers = list(`X-WP-TotalPages` = "0"), body = list())
  })

  result <- wp_zip_media(parent = 1)

  expect_identical(nrow(result), 0L)
  expect_identical(names(result), c("date", "title", "source_url"))
})

test_that("wp_rtt_zip_links keeps the latest upload of each month's full csv file", {
  uploads <- "https://www.england.nhs.uk/statistics/wp-content/uploads/sites/2/"
  media_file <- function(date, file) {
    dplyr::tibble(
      date = date,
      title = gsub("-", " ", sub("\\.zip$", "", file)),
      source_url = paste0(uploads, file)
    )
  }

  local_mocked_bindings(
    wp_rtt_annual_pages = function(url) {
      dplyr::tibble(
        id = c(2, 1),
        slug = c("rtt-data-2022-23", "rtt-data-2021-22"),
        financial_year = c("2022-23", "2021-22")
      )
    },
    wp_zip_media = function(parent) {
      switch(
        as.character(parent),
        # 2021-22 page
        "1" = dplyr::bind_rows(
          media_file("2021-12-09T09:00:00", "Full-CSV-data-file-Oct21-ZIP-3282K.zip"),
          media_file("2022-01-13T09:00:00", "Full-CSV-data-file-Nov21-ZIP-3826K.zip"),
          media_file("2022-01-13T09:00:01", "20211130-RTT-Nov-2021-full-extract.zip")
        ),
        # 2022-23 page, which also has a file for a month outside the range
        "2" = dplyr::bind_rows(
          media_file("2022-06-09T09:00:00", "Full-CSV-data-file-Apr22-ZIP-3M.zip"),
          media_file("2023-06-09T09:00:00", "Full-CSV-data-file-Apr23-ZIP-3M.zip")
        ),
        # unattached revision
        "0" = media_file("2023-03-09T07:38:14", "Full-CSV-data-file-Oct21-revised-ZIP-3787K.zip")
      )
    }
  )

  result <- wp_rtt_zip_links(rtt_landing_url, year_start = 2021, year_end = 23)

  expect_identical(
    basename(result),
    c(
      "Full-CSV-data-file-Apr22-ZIP-3M.zip",
      "Full-CSV-data-file-Nov21-ZIP-3826K.zip",
      "Full-CSV-data-file-Oct21-revised-ZIP-3787K.zip"
    ),
    info = "latest month first, revision preferred, other zips and months dropped"
  )
  expect_identical(extract_monyr(names(result)), c("Apr22", "Nov21", "Oct21"))
})


# fallback ----------------------------------------------------------------

test_that("rtt_zip_links falls back to the WordPress API when scraping is blocked", {
  api_links <- c(`Full CSV data file Sep26` = "https://example.com/Sep26.zip")

  httr2::local_mocked_responses(function(req) {
    httr2::response(status_code = 202, body = charToRaw("<html></html>"))
  })
  local_mocked_bindings(
    wp_rtt_zip_links = function(url, year_start, year_end) api_links
  )

  expect_message(
    result <- rtt_zip_links(rtt_landing_url),
    "HTTP 202.*WordPress API"
  )
  expect_identical(result, api_links)
})

test_that("rtt_zip_links falls back to the WordPress API on HTTP errors", {
  api_links <- c(`Full CSV data file Sep26` = "https://example.com/Sep26.zip")

  httr2::local_mocked_responses(function(req) httr2::response(status_code = 404))
  local_mocked_bindings(
    wp_rtt_zip_links = function(url, year_start, year_end) api_links
  )

  expect_message(
    result <- rtt_zip_links(rtt_landing_url),
    "WordPress API"
  )
  expect_identical(result, api_links)
})

test_that("rtt_zip_links doesn't fall back when only scraping is requested", {
  httr2::local_mocked_responses(function(req) {
    httr2::response(status_code = 202, body = charToRaw("<html></html>"))
  })

  expect_error(
    rtt_zip_links(rtt_landing_url, method = "scrape"),
    class = "nhsrtt_scrape_failed"
  )
})


# WordPress API (live) ----------------------------------------------------

test_that("the WordPress API finds one file for each month of a financial year", {
  skip_on_cran()
  skip_if_offline()

  result <- rtt_zip_links(year_start = 2023, year_end = 24, method = "api")

  expect_identical(
    sort(monyr_to_date(names(result))),
    seq(as.Date("2023-04-01"), as.Date("2024-03-01"), by = "month")
  )
  expect_true(all(grepl("\\.zip$", result)))
})
