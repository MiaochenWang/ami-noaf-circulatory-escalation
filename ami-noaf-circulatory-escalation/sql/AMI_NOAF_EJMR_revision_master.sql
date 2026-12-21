-- AMI-NOAF EJMR revision: Q0 metadata audit (PostgreSQL 17 / Navicat)
-- Q0A/Q0B completed; select only the matching Q1 block below for each database.
-- Q1 is an audit of saved derived tables, NOT a recreation of the upstream SQL.
-- Read-only catalog queries. No CREATE, DROP, UPDATE, patient-level export,
-- and no full scan of chartevents, inputevents or infusiondrug.
-- Table names from history are clues only; don't assume they still exist.

-- Q0A: discover research objects. n_est and n_live_est are estimates, not verified counts.
WITH target AS (
 SELECT c.oid, n.nspname AS schema_name, c.relname AS object_name, c.relkind,
        c.reltuples, s.n_live_tup
 FROM pg_catalog.pg_class c
 JOIN pg_catalog.pg_namespace n ON n.oid = c.relnamespace
 LEFT JOIN pg_catalog.pg_stat_user_tables s ON s.relid = c.oid
 WHERE c.relkind IN ('r','p','v','m','f')
   AND n.nspname NOT IN ('pg_catalog','information_schema')
   AND n.nspname NOT LIKE 'pg_%'
   AND (
       n.nspname ILIKE '%noaf%'
       OR c.relname ILIKE '%noaf%'
       OR c.relname ILIKE '%ami%af%'
       OR c.relname ILIKE '%af%ami%'
       OR (c.relname ILIKE '%ami%' AND c.relname ILIKE '%escalat%')
       OR EXISTS (SELECT 1 FROM pg_catalog.pg_attribute a
                  WHERE a.attrelid=c.oid AND a.attnum>0 AND NOT a.attisdropped
                  AND a.attname IN ('outcome_escalation_24h','hours_from_icu_to_noaf'))
   )
)
SELECT current_database() AS database_name, schema_name, object_name,
       CASE relkind WHEN 'r' THEN 'table' WHEN 'p' THEN 'partitioned table'
           WHEN 'v' THEN 'view' WHEN 'm' THEN 'materialized view' ELSE 'foreign table' END AS object_type,
       CASE WHEN reltuples>=0 THEN reltuples::bigint END AS n_est,
       n_live_tup AS n_live_est
FROM target ORDER BY schema_name, object_name;

-- Q0B: discover every column in the target objects (names/types only).
WITH target AS (
 SELECT c.oid, n.nspname AS schema_name, c.relname AS object_name
 FROM pg_catalog.pg_class c JOIN pg_catalog.pg_namespace n ON n.oid=c.relnamespace
 WHERE c.relkind IN ('r','p','v','m','f')
   AND n.nspname NOT IN ('pg_catalog','information_schema') AND n.nspname NOT LIKE 'pg_%'
   AND (n.nspname ILIKE '%noaf%' OR c.relname ILIKE '%noaf%'
        OR c.relname ILIKE '%ami%af%' OR c.relname ILIKE '%af%ami%'
        OR (c.relname ILIKE '%ami%' AND c.relname ILIKE '%escalat%')
        OR EXISTS (SELECT 1 FROM pg_catalog.pg_attribute a
                   WHERE a.attrelid=c.oid AND a.attnum>0 AND NOT a.attisdropped
                   AND a.attname IN ('outcome_escalation_24h','hours_from_icu_to_noaf')))
)
SELECT t.schema_name,t.object_name,a.attnum AS ordinal_position,
       a.attname AS column_name,pg_catalog.format_type(a.atttypid,a.atttypmod) AS data_type
FROM target t JOIN pg_catalog.pg_attribute a ON a.attrelid=t.oid
WHERE a.attnum>0 AND NOT a.attisdropped
ORDER BY t.schema_name,t.object_name,a.attnum;


-- BEGIN Q1_MIMIC: RUN THIS ONE QUERY ON MIMIC-IV ONLY.
-- One aggregate result grid: section, population, metric, n, expected_n.
-- expected_n=NULL = descriptive or competing reconstruction, not a pass/fail test.
-- All counts refer to stays/rows, not necessarily unique individuals.
-- The "included" status uses actual membership in the frozen model cohort.
-- No patient-level output, permanent table, write, or large clinical-table scan.
WITH
o AS (SELECT * FROM work_noaf_ami.noaf_outcome_v3),
m AS (SELECT * FROM work_noaf_ami.model_cohort_v1),
c AS (SELECT * FROM work_noaf_ami.noaf_candidates),
x AS (SELECT * FROM work_noaf_ami.export_mimic_core_model),
d AS (SELECT * FROM work_noaf_ami.model_dataset_for_r_v1),
dose_check AS (
 SELECT o.stay_id, z.*
 FROM o
 CROSS JOIN LATERAL (
  SELECT count(*) FILTER (WHERE pre > 0) AS num_pre,
         count(*) FILTER (WHERE post > 0) AS num_post,
         coalesce(bool_or(pre > 0 AND post >= 1.2::double precision * pre), false) AS dose_ge20,
         coalesce(bool_or(pre > 0 AND post > 1.2::double precision * pre), false) AS dose_gt20,
         coalesce(bool_or(coalesce(pre,0) <= 0 AND post > 0), false) AS has_new_class,
         count(*) FILTER (WHERE pre < 0 OR post < 0) AS negative_dose_classes,
         count(*) FILTER (WHERE pre IS NULL) AS null_pre_classes
  FROM (VALUES
     (o.dopamine_pre6_max, o.dopamine_post24_max),
     (o.epinephrine_pre6_max, o.epinephrine_post24_max),
     (o.norepinephrine_pre6_max, o.norepinephrine_post24_max),
     (o.phenylephrine_pre6_max, o.phenylephrine_post24_max),
     (o.vasopressin_pre6_max, o.vasopressin_post24_max),
     (o.dobutamine_pre6_max, o.dobutamine_post24_max),
     (o.milrinone_pre6_max, o.milrinone_post24_max)
  ) AS v(pre,post)
 ) z
),
a AS (
 SELECT o.*,
  EXISTS (SELECT 1 FROM m WHERE m.stay_id=o.stay_id) AS included,
  (coalesce(o.new_vaso_after_noaf_24h,0)=1 OR coalesce(o.existing_vaso_dose_increase_20pct,0)=1 OR coalesce(o.additional_vaso_agent_24h,0)=1) AS treatment_or,
  (coalesce(o.new_vaso_after_noaf_24h,0)=1 OR coalesce(o.existing_vaso_dose_increase_20pct,0)=1 OR coalesce(o.additional_vaso_agent_24h,0)=1 OR coalesce(o.death_within_24h_after_noaf,0)=1) AS all_or,
  extract(epoch FROM (o.noaf_time-o.intime))/3600.0 AS index_h_calc,
  extract(epoch FROM (o.outtime-o.noaf_time))/3600.0 AS remain_h_calc,
  coalesce(o.deathtime>=o.noaf_time AND o.deathtime<=o.noaf_time+interval '24 hours',false) AS death_proxy
 FROM o
),
scoped AS (
 SELECT a.*, p.population
 FROM a CROSS JOIN LATERAL (VALUES ('all_candidates', true),('included',included),('excluded',NOT included)) p(population, keep)
 WHERE p.keep
),
counts(section,population,metric,n,expected_n) AS (
 SELECT '01_counts','all','ami_icu_base: rows',count(*),7635::bigint FROM work_noaf_ami.ami_icu_base
 UNION ALL
 SELECT '01_counts','all','ami_icu_base: distinct stay_id',count(DISTINCT stay_id),7635::bigint FROM work_noaf_ami.ami_icu_base
 UNION ALL
 SELECT '01_counts','all','ami_icu_no_prior_af: rows',count(*),6871::bigint FROM work_noaf_ami.ami_icu_no_prior_af
 UNION ALL
 SELECT '01_counts','all','ami_icu_no_prior_af: distinct stay_id',count(DISTINCT stay_id),6871::bigint FROM work_noaf_ami.ami_icu_no_prior_af
 UNION ALL
 SELECT '01_counts','all','noaf_candidates: rows',count(*),893::bigint FROM c
 UNION ALL
 SELECT '01_counts','all','noaf_candidates: distinct stay_id',count(DISTINCT stay_id),893::bigint FROM c
 UNION ALL
 SELECT '01_counts','all','noaf_outcome_v3: rows',count(*),893::bigint FROM o
 UNION ALL
 SELECT '01_counts','all','noaf_outcome_v3: distinct stay_id',count(DISTINCT stay_id),893::bigint FROM o
 UNION ALL
 SELECT '01_counts','all','model_cohort_v1: rows',count(*),739::bigint FROM m
 UNION ALL
 SELECT '01_counts','all','model_cohort_v1: distinct stay_id',count(DISTINCT stay_id),739::bigint FROM m
 UNION ALL
 SELECT '01_counts','all','model_dataset_for_r_v1: rows',count(*),739::bigint FROM d
 UNION ALL
 SELECT '01_counts','all','model_dataset_for_r_v1: distinct stay_id',count(DISTINCT stay_id),739::bigint FROM d
 UNION ALL
 SELECT '01_counts','all','export_mimic_core_model: rows',count(*),739::bigint FROM x
 UNION ALL
 SELECT '01_counts','all','export_mimic_core_model: distinct record_id',count(DISTINCT record_id),739::bigint FROM x
 UNION ALL
 SELECT '01_counts','included','model outcome events',count(*) FILTER(WHERE circulatory_treatment_escalation_24h=1),243::bigint FROM m
 UNION ALL
 SELECT '01_counts','included','export outcome events',count(*) FILTER(WHERE outcome_escalation_24h=1),243::bigint FROM x
 UNION ALL
 SELECT '02_membership','all','candidate absent from prior-AF-excluded base',count(*) FILTER(WHERE NOT EXISTS(SELECT 1 FROM work_noaf_ami.ami_icu_no_prior_af b WHERE b.stay_id=c.stay_id)),0::bigint FROM c
 UNION ALL
 SELECT '02_membership','all','candidate missing from outcome',count(*) FILTER(WHERE NOT EXISTS(SELECT 1 FROM o WHERE o.stay_id=c.stay_id)),0::bigint FROM c
 UNION ALL
 SELECT '02_membership','all','outcome missing from candidate',count(*) FILTER(WHERE NOT EXISTS(SELECT 1 FROM c WHERE c.stay_id=o.stay_id)),0::bigint FROM o
 UNION ALL
 SELECT '02_membership','all','candidate vs saved outcome index mismatch',count(*) FILTER(WHERE NOT EXISTS(SELECT 1 FROM o WHERE o.stay_id=c.stay_id AND o.noaf_time IS NOT DISTINCT FROM c.noaf_time)),0::bigint FROM c
 UNION ALL
 SELECT '02_membership','included','model absent from outcome or index/label differs',count(*) FILTER(WHERE NOT EXISTS(SELECT 1 FROM o WHERE o.stay_id=m.stay_id AND o.noaf_time IS NOT DISTINCT FROM m.noaf_time AND o.circulatory_treatment_escalation_24h IS NOT DISTINCT FROM m.circulatory_treatment_escalation_24h)),0::bigint FROM m
 UNION ALL
 SELECT '02_membership','included','dataset absent from model or label differs',count(*) FILTER(WHERE NOT EXISTS(SELECT 1 FROM m WHERE m.stay_id=d.stay_id AND m.circulatory_treatment_escalation_24h IS NOT DISTINCT FROM d.outcome_escalation_24h)),0::bigint FROM d
 UNION ALL
 SELECT '02_membership','included','export absent from model or label differs',count(*) FILTER(WHERE NOT EXISTS(SELECT 1 FROM m WHERE m.stay_id::text=x.record_id AND m.circulatory_treatment_escalation_24h IS NOT DISTINCT FROM x.outcome_escalation_24h)),0::bigint FROM x
 UNION ALL
 SELECT '02_membership','included','model absent from export',count(*) FILTER(WHERE NOT EXISTS(SELECT 1 FROM x WHERE x.record_id=m.stay_id::text)),0::bigint FROM m
 UNION ALL
 SELECT '02_membership','included','model absent from lab feature table',count(*) FILTER(WHERE NOT EXISTS(SELECT 1 FROM work_noaf_ami.features_labs_pre24 t WHERE t.stay_id=m.stay_id)),NULL::bigint FROM m
 UNION ALL
 SELECT '02_membership','included','model absent from vital feature table',count(*) FILTER(WHERE NOT EXISTS(SELECT 1 FROM work_noaf_ami.features_vitals_pre6 t WHERE t.stay_id=m.stay_id)),NULL::bigint FROM m
 UNION ALL
 SELECT '02_membership','included','distinct subjects',count(DISTINCT subject_id),NULL::bigint FROM m
 UNION ALL
 SELECT '02_membership','included','distinct hospital stays',count(DISTINCT hadm_id),NULL::bigint FROM m
 UNION ALL
 SELECT '02_membership','included','export subject/hospital identifier mismatch',count(*) FILTER(WHERE NOT EXISTS(SELECT 1 FROM m WHERE m.stay_id::text=x.record_id AND m.subject_id::text=x.patient_id AND m.hadm_id::text=x.hospital_stay_id)),0::bigint FROM x
),
clinical_checks AS (
 SELECT v.section, population, v.metric, count(*) FILTER(WHERE v.hit) AS n, v.expected_n
 FROM scoped CROSS JOIN LATERAL (VALUES
  ('03_time','index missing',(noaf_time IS NULL),0::bigint),
  ('03_time','elapsed index time missing',(index_h_calc IS NULL),0::bigint),
  ('03_time','index elapsed <6 h',(index_h_calc<6),0::bigint),
  ('03_time','index elapsed <12 h',(index_h_calc<12),NULL::bigint),
  ('03_time','index elapsed <24 h',(index_h_calc<24),NULL::bigint),
  ('03_time','index at or after ICU discharge',(remain_h_calc<=0),0::bigint),
  ('03_time','remaining ICU time missing',(remain_h_calc IS NULL),0::bigint),
  ('03_time','stored index hours differ >0.02 h',(abs(hours_from_icu_to_noaf-index_h_calc)>0.02 OR (hours_from_icu_to_noaf IS NULL)<>(index_h_calc IS NULL)),0::bigint),
  ('03_time','stored remaining hours differ >0.02 h',(abs(hours_from_noaf_to_icu_out-remain_h_calc)>0.02 OR (hours_from_noaf_to_icu_out IS NULL)<>(remain_h_calc IS NULL)),0::bigint),
  ('03_time','prior AF flag nonzero or missing',(prior_af IS DISTINCT FROM 0),0::bigint),
  ('03_time','remaining ICU time <24h',(remain_h_calc<24),NULL::bigint),
  ('03_time','remaining ICU time >=24h',(remain_h_calc>=24),NULL::bigint),
  ('04_observable','population rows',(true),NULL::bigint),
  ('04_observable','observable=1',(observable_24h=1),NULL::bigint),
  ('04_observable','observable=0',(observable_24h=0),NULL::bigint),
  ('04_observable','observable missing or not binary',(observable_24h IS NULL OR observable_24h NOT IN (0,1)),0::bigint),
  ('04_observable','membership differs from observable=1',(included IS DISTINCT FROM coalesce(observable_24h=1,false)),0::bigint),
  ('04_observable','observable differs from ICU remaining >=24h',((observable_24h=1) IS DISTINCT FROM coalesce(remain_h_calc>=24,false)),NULL::bigint),
  ('04_observable','observable differs from ICU remaining >=24h OR recorded death',((observable_24h=1) IS DISTINCT FROM (coalesce(remain_h_calc>=24,false) OR coalesce(death_within_24h_after_noaf=1,false))),NULL::bigint),
  ('04_observable','recorded death within 24h with ICU remaining <24h',(death_within_24h_after_noaf=1 AND remain_h_calc<24),NULL::bigint),
  ('04_observable','recorded death within 24h not included',(death_within_24h_after_noaf=1 AND NOT included),NULL::bigint),
  ('04_observable','ICU remaining >=24h not included',(remain_h_calc>=24 AND NOT included),NULL::bigint),
  ('04_observable','ICU remaining <24h and no recorded death included',(remain_h_calc<24 AND death_within_24h_after_noaf=0 AND included),NULL::bigint),
  ('05_outcome','stored composite positive',(circulatory_treatment_escalation_24h=1),NULL::bigint),
  ('05_outcome','new start',(new_vaso_after_noaf_24h=1),NULL::bigint),
  ('05_outcome','recorded dose increase',(existing_vaso_dose_increase_20pct=1),NULL::bigint),
  ('05_outcome','additional agent',(additional_vaso_agent_24h=1),NULL::bigint),
  ('05_outcome','recorded death',(death_within_24h_after_noaf=1),NULL::bigint),
  ('05_outcome','treatment escalation OR (excludes death alone)',(treatment_or),NULL::bigint),
  ('05_outcome','death without recorded treatment escalation',(death_within_24h_after_noaf=1 AND NOT treatment_or),NULL::bigint),
  ('05_outcome','death with recorded treatment escalation',(death_within_24h_after_noaf=1 AND treatment_or),NULL::bigint),
  ('05_outcome','any of four components positive',(all_or),NULL::bigint),
  ('05_outcome','stored composite differs from four-component OR',((circulatory_treatment_escalation_24h=1) IS DISTINCT FROM all_or),NULL::bigint),
  ('05_outcome','stored composite differs from treatment-only OR',((circulatory_treatment_escalation_24h=1) IS DISTINCT FROM treatment_or),NULL::bigint),
  ('05_outcome','death flag differs from timestamp-based 0-24h death',((death_within_24h_after_noaf=1) IS DISTINCT FROM death_proxy),NULL::bigint),
  ('05_outcome','component/composite missing or not binary',(new_vaso_after_noaf_24h IS NULL OR new_vaso_after_noaf_24h NOT IN (0,1) OR existing_vaso_dose_increase_20pct IS NULL OR existing_vaso_dose_increase_20pct NOT IN (0,1) OR additional_vaso_agent_24h IS NULL OR additional_vaso_agent_24h NOT IN (0,1) OR death_within_24h_after_noaf IS NULL OR death_within_24h_after_noaf NOT IN (0,1) OR circulatory_treatment_escalation_24h IS NULL OR circulatory_treatment_escalation_24h NOT IN (0,1)),0::bigint),
  ('05_outcome','pre/post support flags missing or not binary',(vaso_pre6_any IS NULL OR vaso_post24_any IS NULL OR vaso_pre6_any NOT IN (0,1) OR vaso_post24_any NOT IN (0,1)),0::bigint),
  ('05_outcome','no pre support with positive composite',(vaso_pre6_any=0 AND circulatory_treatment_escalation_24h=1),NULL::bigint),
  ('05_outcome','no pre support total',(vaso_pre6_any=0),NULL::bigint),
  ('05_outcome','pre support with positive composite',(vaso_pre6_any=1 AND circulatory_treatment_escalation_24h=1),NULL::bigint),
  ('05_outcome','pre support total',(vaso_pre6_any=1),NULL::bigint),
  ('05_outcome','new start flag differs from no pre + post support',((new_vaso_after_noaf_24h=1) IS DISTINCT FROM (vaso_pre6_any=0 AND vaso_post24_any=1)),NULL::bigint),
  ('03_time','known death timestamp before index',(deathtime<noaf_time),0::bigint),
  ('05_outcome','hospital expired with null actual death timestamp',(hospital_expire_flag=1 AND deathtime IS NULL),NULL::bigint)
 ) v(section,metric,hit,expected_n)
 GROUP BY v.section,population,v.metric,v.expected_n
),
patterns AS (
 SELECT '06_overlap'::text AS section, population,
  concat('new=',coalesce(new_vaso_after_noaf_24h::text,'NA'),
         ' dose=',coalesce(existing_vaso_dose_increase_20pct::text,'NA'),
         ' additional=',coalesce(additional_vaso_agent_24h::text,'NA'),
         ' death=',coalesce(death_within_24h_after_noaf::text,'NA'),
         ' composite=',coalesce(circulatory_treatment_escalation_24h::text,'NA')) AS metric,
  count(*) AS n,NULL::bigint AS expected_n
 FROM scoped GROUP BY population,metric
),
dose_checks AS (
 SELECT '07_drug_reconstruction' AS section,a.population,v.metric,count(*) FILTER(WHERE v.hit) AS n,NULL::bigint AS expected_n
 FROM scoped a
 JOIN dose_check dc USING (stay_id)
 CROSS JOIN LATERAL (VALUES
 ('positive dose/classes before index',(dc.num_pre>0)),
 ('positive dose/classes after index',(dc.num_post>0)),
 ('stored pre flag differs from positive dose/class',((a.vaso_pre6_any=1) IS DISTINCT FROM (dc.num_pre>0))),
 ('stored post flag differs from positive dose/class',((a.vaso_post24_any=1) IS DISTINCT FROM (dc.num_post>0))),
 ('new start differs from dose/classes 0 to >0',((a.new_vaso_after_noaf_24h=1) IS DISTINCT FROM (dc.num_pre=0 AND dc.num_post>0))),
 ('additional differs from any new class in supported stay',((a.additional_vaso_agent_24h=1) IS DISTINCT FROM (dc.num_pre>0 AND dc.has_new_class))),
 ('additional differs from increasing class count in supported stay',((a.additional_vaso_agent_24h=1) IS DISTINCT FROM (dc.num_pre>0 AND dc.num_post>dc.num_pre))),
 ('new class while on support (regardless of net count change)',(dc.num_pre>0 AND dc.has_new_class)),
 ('new class while on support without net class-count increase',(dc.num_pre>0 AND dc.has_new_class AND dc.num_post<=dc.num_pre)),
 ('dose flag differs from same-agent max >=1.20 x pre max',((a.existing_vaso_dose_increase_20pct=1) IS DISTINCT FROM dc.dose_ge20)),
 ('dose flag differs from same-agent max >1.20 x pre max',((a.existing_vaso_dose_increase_20pct=1) IS DISTINCT FROM dc.dose_gt20)),
 ('at least one negative dose class',(dc.negative_dose_classes>0)),
 ('at least one NULL pre max class',(dc.null_pre_classes>0)),
 ('included model predictor count differs from positive pre max classes',(a.included AND NOT EXISTS(SELECT 1 FROM d WHERE d.stay_id=a.stay_id AND d.vaso_agent_count_pre6 IS NOT DISTINCT FROM dc.num_pre)))
 ) v(metric,hit)
 WHERE a.population IN ('all_candidates','included')
 GROUP BY a.population,v.metric
),
extras AS (
 SELECT '08_source' AS section,'all' AS population,concat('rhythm itemid: ',itemid,' ',label) AS metric,count(*) n,NULL::bigint expected_n
 FROM work_noaf_ami.rhythm_itemids GROUP BY itemid,label
 UNION ALL
 SELECT '08_source','all','fast candidate rows',count(*),893::bigint FROM work_noaf_ami.noaf_candidates_fast
 UNION ALL
 SELECT '08_source','all','fast vs final candidate index mismatch',count(*) FILTER(WHERE NOT EXISTS(SELECT 1 FROM work_noaf_ami.noaf_candidates_fast f WHERE f.stay_id=c.stay_id AND f.noaf_time IS NOT DISTINCT FROM c.noaf_time)),0::bigint FROM c
 UNION ALL
 SELECT '08_source','all','dose reconstruction rows',count(*),893::bigint FROM dose_check
 UNION ALL
 SELECT '08_source','included','minimum K available',count(*) FILTER(WHERE potassium_min_pre24 IS NOT NULL),NULL::bigint FROM d
 UNION ALL
 SELECT '08_source','included','STEMI flag positive',count(*) FILTER(WHERE possible_stemi_flag=1),NULL::bigint FROM d
 UNION ALL
 SELECT '08_source','included','NSTEMI flag positive',count(*) FILTER(WHERE possible_nstemi_flag=1),NULL::bigint FROM d
 UNION ALL
 SELECT '08_source','included','both STEMI and NSTEMI flags positive',count(*) FILTER(WHERE possible_stemi_flag=1 AND possible_nstemi_flag=1),NULL::bigint FROM d
),
label_checks AS (
 SELECT '09_model_alignment' AS section,'included' AS population,v.metric,count(*) FILTER(WHERE v.hit) AS n,0::bigint AS expected_n
 FROM d
 CROSS JOIN LATERAL (VALUES
 ('component flags differ from saved outcome table',NOT EXISTS(
   SELECT 1 FROM o WHERE o.stay_id=d.stay_id
    AND o.new_vaso_after_noaf_24h IS NOT DISTINCT FROM d.new_vaso_after_noaf_24h
    AND o.existing_vaso_dose_increase_20pct IS NOT DISTINCT FROM d.existing_vaso_dose_increase_20pct
    AND o.additional_vaso_agent_24h IS NOT DISTINCT FROM d.additional_vaso_agent_24h
    AND o.death_within_24h_after_noaf IS NOT DISTINCT FROM d.death_within_24h_after_noaf)),
 ('export vaso pre flag/count differ from analysis data',NOT EXISTS(
   SELECT 1 FROM x WHERE x.record_id=d.stay_id::text
    AND x.vaso_pre6_any IS NOT DISTINCT FROM d.vaso_pre6_any
    AND x.vaso_agent_count_pre6 IS NOT DISTINCT FROM d.vaso_agent_count_pre6))
 ) v(metric,hit)
 GROUP BY v.metric
)
SELECT * FROM counts
UNION ALL SELECT * FROM clinical_checks
UNION ALL SELECT * FROM patterns
UNION ALL SELECT * FROM dose_checks
UNION ALL SELECT * FROM extras
UNION ALL SELECT * FROM label_checks
ORDER BY section,population,metric;
-- END Q1_MIMIC

-- BEGIN Q1_EICU: RUN THIS ONE QUERY ON eICU ONLY.
-- One aggregate result grid: section, population, metric, n, expected_n.
-- expected_n=NULL = descriptive or competing reconstruction, not a pass/fail test.
-- All counts refer to stays/rows, not necessarily unique individuals.
-- The "included" status uses actual membership in the frozen model cohort.
-- No patient-level output, permanent table, write, or large clinical-table scan.
WITH
o AS (SELECT * FROM work_noaf_ami_eicu.noaf_outcome_dx_v2),
m AS (SELECT * FROM work_noaf_ami_eicu.model_cohort_dx_v2),
c AS (SELECT * FROM work_noaf_ami_eicu.noaf_candidates_dx),
x AS (SELECT * FROM work_noaf_ami_eicu.export_eicu_core_model),
d AS (SELECT * FROM work_noaf_ami_eicu.model_dataset_dx_v2),
dx AS (
 SELECT c.patientunitstayid,
   min(a.af_offset) AS min_any_dx,
   min(a.af_offset) FILTER(WHERE a.af_offset>=360) AS min_dx_ge6h,
   count(*) FILTER(WHERE a.af_offset=c.noaf_offset) AS index_dx_n,
   coalesce(bool_or(a.diagnosisstring ILIKE '%atrial fibrillation%') FILTER(WHERE a.af_offset=c.noaf_offset),false) AS index_af_text,
   coalesce(bool_or(a.diagnosisstring ILIKE '%atrial flutter%') FILTER(WHERE a.af_offset=c.noaf_offset),false) AS index_afl_text,
   count(*) FILTER(WHERE a.af_offset<c.noaf_offset) AS dx_before_index_n
 FROM c LEFT JOIN work_noaf_ami_eicu.af_dx_events a ON c.patientunitstayid=a.patientunitstayid
 GROUP BY c.patientunitstayid
),
dose_check AS (
 SELECT w.patientunitstayid, z.*
 FROM work_noaf_ami_eicu.vaso_window_dx w
 CROSS JOIN LATERAL (
  SELECT count(*) FILTER (WHERE pre=1) AS num_pre,
         count(*) FILTER (WHERE post=1) AS num_post,
         coalesce(bool_or(coalesce(pre,0)=0 AND post=1),false) AS has_new_class,
         count(*) FILTER (WHERE pre IS NULL OR post IS NULL OR pre NOT IN (0,1) OR post NOT IN (0,1)) AS invalid_class_flags
  FROM (VALUES
     (w.dopamine_pre6, w.dopamine_post24),
     (w.epinephrine_pre6, w.epinephrine_post24),
     (w.norepinephrine_pre6, w.norepinephrine_post24),
     (w.phenylephrine_pre6, w.phenylephrine_post24),
     (w.vasopressin_pre6, w.vasopressin_post24),
     (w.dobutamine_pre6, w.dobutamine_post24),
     (w.milrinone_pre6, w.milrinone_post24)
  ) AS v(pre,post)
 ) z
),
a AS (
 SELECT o.*,
  EXISTS (SELECT 1 FROM m WHERE m.patientunitstayid=o.patientunitstayid) AS included,
  (coalesce(o.new_vaso_after_noaf_24h,0)=1 OR coalesce(o.existing_vaso_dose_increase_20pct_eicu,0)=1 OR coalesce(o.additional_vaso_agent_24h,0)=1) AS treatment_or,
  (coalesce(o.new_vaso_after_noaf_24h,0)=1 OR coalesce(o.existing_vaso_dose_increase_20pct_eicu,0)=1 OR coalesce(o.additional_vaso_agent_24h,0)=1 OR coalesce(o.death_within_24h_after_noaf,0)=1) AS all_or,
  (o.noaf_offset::numeric-o.unitadmitoffset::numeric)/60.0 AS index_h_calc,
  (o.unitdischargeoffset::numeric-o.noaf_offset::numeric)/60.0 AS remain_h_calc,
  coalesce(lower(trim(o.unitdischargestatus))='expired' AND o.unitdischargeoffset>=o.noaf_offset AND o.unitdischargeoffset<=o.noaf_offset+1440,false) AS death_proxy,
  coalesce(lower(trim(o.hospitaldischargestatus))='expired' AND o.hospitaldischargeoffset>=o.noaf_offset AND o.hospitaldischargeoffset<=o.noaf_offset+1440,false) AS hosp_death_proxy
 FROM o
),
scoped AS (
 SELECT a.*, p.population
 FROM a CROSS JOIN LATERAL (VALUES ('all_candidates', true),('included',included),('excluded',NOT included)) p(population, keep)
 WHERE p.keep
),
counts(section,population,metric,n,expected_n) AS (
 SELECT '01_counts','all','ami_icu_base_strict: rows',count(*),9282::bigint FROM work_noaf_ami_eicu.ami_icu_base_strict
 UNION ALL
 SELECT '01_counts','all','ami_icu_base_strict: distinct patientunitstayid',count(DISTINCT patientunitstayid),9282::bigint FROM work_noaf_ami_eicu.ami_icu_base_strict
 UNION ALL
 SELECT '01_counts','all','ami_icu_no_preexisting_af: rows',count(*),8319::bigint FROM work_noaf_ami_eicu.ami_icu_no_preexisting_af
 UNION ALL
 SELECT '01_counts','all','ami_icu_no_preexisting_af: distinct patientunitstayid',count(DISTINCT patientunitstayid),8319::bigint FROM work_noaf_ami_eicu.ami_icu_no_preexisting_af
 UNION ALL
 SELECT '01_counts','all','noaf_candidates_dx: rows',count(*),246::bigint FROM c
 UNION ALL
 SELECT '01_counts','all','noaf_candidates_dx: distinct patientunitstayid',count(DISTINCT patientunitstayid),246::bigint FROM c
 UNION ALL
 SELECT '01_counts','all','noaf_outcome_dx_v2: rows',count(*),246::bigint FROM o
 UNION ALL
 SELECT '01_counts','all','noaf_outcome_dx_v2: distinct patientunitstayid',count(DISTINCT patientunitstayid),246::bigint FROM o
 UNION ALL
 SELECT '01_counts','all','model_cohort_dx_v2: rows',count(*),215::bigint FROM m
 UNION ALL
 SELECT '01_counts','all','model_cohort_dx_v2: distinct patientunitstayid',count(DISTINCT patientunitstayid),215::bigint FROM m
 UNION ALL
 SELECT '01_counts','all','model_dataset_dx_v2: rows',count(*),215::bigint FROM d
 UNION ALL
 SELECT '01_counts','all','model_dataset_dx_v2: distinct patientunitstayid',count(DISTINCT patientunitstayid),215::bigint FROM d
 UNION ALL
 SELECT '01_counts','all','export_eicu_core_model: rows',count(*),215::bigint FROM x
 UNION ALL
 SELECT '01_counts','all','export_eicu_core_model: distinct record_id',count(DISTINCT record_id),215::bigint FROM x
 UNION ALL
 SELECT '01_counts','included','model outcome events',count(*) FILTER(WHERE circulatory_treatment_escalation_24h_v2=1),40::bigint FROM m
 UNION ALL
 SELECT '01_counts','included','export outcome events',count(*) FILTER(WHERE outcome_escalation_24h=1),40::bigint FROM x
 UNION ALL
 SELECT '02_membership','all','candidate absent from prior-AF-excluded base',count(*) FILTER(WHERE NOT EXISTS(SELECT 1 FROM work_noaf_ami_eicu.ami_icu_no_preexisting_af b WHERE b.patientunitstayid=c.patientunitstayid)),0::bigint FROM c
 UNION ALL
 SELECT '02_membership','all','candidate missing from outcome',count(*) FILTER(WHERE NOT EXISTS(SELECT 1 FROM o WHERE o.patientunitstayid=c.patientunitstayid)),0::bigint FROM c
 UNION ALL
 SELECT '02_membership','all','outcome missing from candidate',count(*) FILTER(WHERE NOT EXISTS(SELECT 1 FROM c WHERE c.patientunitstayid=o.patientunitstayid)),0::bigint FROM o
 UNION ALL
 SELECT '02_membership','all','candidate vs saved outcome index mismatch',count(*) FILTER(WHERE NOT EXISTS(SELECT 1 FROM o WHERE o.patientunitstayid=c.patientunitstayid AND o.noaf_offset IS NOT DISTINCT FROM c.noaf_offset)),0::bigint FROM c
 UNION ALL
 SELECT '02_membership','included','model absent from outcome or index/label differs',count(*) FILTER(WHERE NOT EXISTS(SELECT 1 FROM o WHERE o.patientunitstayid=m.patientunitstayid AND o.noaf_offset IS NOT DISTINCT FROM m.noaf_offset AND o.circulatory_treatment_escalation_24h_v2 IS NOT DISTINCT FROM m.circulatory_treatment_escalation_24h_v2)),0::bigint FROM m
 UNION ALL
 SELECT '02_membership','included','dataset absent from model or label differs',count(*) FILTER(WHERE NOT EXISTS(SELECT 1 FROM m WHERE m.patientunitstayid=d.patientunitstayid AND m.circulatory_treatment_escalation_24h_v2 IS NOT DISTINCT FROM d.outcome_escalation_24h)),0::bigint FROM d
 UNION ALL
 SELECT '02_membership','included','export absent from model or label differs',count(*) FILTER(WHERE NOT EXISTS(SELECT 1 FROM m WHERE m.patientunitstayid::text=x.record_id AND m.circulatory_treatment_escalation_24h_v2 IS NOT DISTINCT FROM x.outcome_escalation_24h)),0::bigint FROM x
 UNION ALL
 SELECT '02_membership','included','model absent from export',count(*) FILTER(WHERE NOT EXISTS(SELECT 1 FROM x WHERE x.record_id=m.patientunitstayid::text)),0::bigint FROM m
 UNION ALL
 SELECT '02_membership','included','model absent from lab feature table',count(*) FILTER(WHERE NOT EXISTS(SELECT 1 FROM work_noaf_ami_eicu.features_labs_pre24_dx t WHERE t.patientunitstayid=m.patientunitstayid)),NULL::bigint FROM m
 UNION ALL
 SELECT '02_membership','included','model absent from vital feature table',count(*) FILTER(WHERE NOT EXISTS(SELECT 1 FROM work_noaf_ami_eicu.features_vitals_pre6_dx t WHERE t.patientunitstayid=m.patientunitstayid)),NULL::bigint FROM m
 UNION ALL
 SELECT '02_membership','included','distinct health-system stays (not patient persons)',count(DISTINCT patienthealthsystemstayid),NULL::bigint FROM m
 UNION ALL
 SELECT '02_membership','included','missing health-system stay ID',count(*) FILTER(WHERE patienthealthsystemstayid IS NULL),NULL::bigint FROM m
 UNION ALL
 SELECT '02_membership','included','export patient_id matches health-system stay ID',count(*) FILTER(WHERE EXISTS(SELECT 1 FROM m WHERE m.patientunitstayid::text=x.record_id AND m.patienthealthsystemstayid::text=x.patient_id)),NULL::bigint FROM x
 UNION ALL
 SELECT '02_membership','included','export patient_id matches unit-stay ID',count(*) FILTER(WHERE patient_id=record_id),NULL::bigint FROM x
 UNION ALL
 SELECT '02_membership','included','export hospital_stay_id missing',count(*) FILTER(WHERE hospital_stay_id IS NULL OR trim(hospital_stay_id)=''),NULL::bigint FROM x
),
clinical_checks AS (
 SELECT v.section, population, v.metric, count(*) FILTER(WHERE v.hit) AS n, v.expected_n
 FROM scoped CROSS JOIN LATERAL (VALUES
  ('03_time','index missing',(noaf_offset IS NULL),0::bigint),
  ('03_time','elapsed index time missing',(index_h_calc IS NULL),0::bigint),
  ('03_time','index elapsed <6 h',(index_h_calc<6),0::bigint),
  ('03_time','index elapsed <12 h',(index_h_calc<12),NULL::bigint),
  ('03_time','index elapsed <24 h',(index_h_calc<24),NULL::bigint),
  ('03_time','index at or after ICU discharge',(remain_h_calc<=0),0::bigint),
  ('03_time','remaining ICU time missing',(remain_h_calc IS NULL),0::bigint),
  ('03_time','stored index hours differ >0.02 h',(abs(hours_from_icu_to_noaf-index_h_calc)>0.02 OR (hours_from_icu_to_noaf IS NULL)<>(index_h_calc IS NULL)),0::bigint),
  ('03_time','stored remaining hours differ >0.02 h',(abs(hours_from_noaf_to_icu_out-remain_h_calc)>0.02 OR (hours_from_noaf_to_icu_out IS NULL)<>(remain_h_calc IS NULL)),0::bigint),
  ('03_time','prior AF flag nonzero or missing',(preexisting_af IS DISTINCT FROM 0),0::bigint),
  ('03_time','remaining ICU time <24h',(remain_h_calc<24),NULL::bigint),
  ('03_time','remaining ICU time >=24h',(remain_h_calc>=24),NULL::bigint),
  ('04_observable','population rows',(true),NULL::bigint),
  ('04_observable','observable=1',(observable_24h=1),NULL::bigint),
  ('04_observable','observable=0',(observable_24h=0),NULL::bigint),
  ('04_observable','observable missing or not binary',(observable_24h IS NULL OR observable_24h NOT IN (0,1)),0::bigint),
  ('04_observable','membership differs from observable=1',(included IS DISTINCT FROM coalesce(observable_24h=1,false)),0::bigint),
  ('04_observable','observable differs from ICU remaining >=24h',((observable_24h=1) IS DISTINCT FROM coalesce(remain_h_calc>=24,false)),NULL::bigint),
  ('04_observable','observable differs from ICU remaining >=24h OR recorded death',((observable_24h=1) IS DISTINCT FROM (coalesce(remain_h_calc>=24,false) OR coalesce(death_within_24h_after_noaf=1,false))),NULL::bigint),
  ('04_observable','recorded death within 24h with ICU remaining <24h',(death_within_24h_after_noaf=1 AND remain_h_calc<24),NULL::bigint),
  ('04_observable','recorded death within 24h not included',(death_within_24h_after_noaf=1 AND NOT included),NULL::bigint),
  ('04_observable','ICU remaining >=24h not included',(remain_h_calc>=24 AND NOT included),NULL::bigint),
  ('04_observable','ICU remaining <24h and no recorded death included',(remain_h_calc<24 AND death_within_24h_after_noaf=0 AND included),NULL::bigint),
  ('05_outcome','stored composite positive',(circulatory_treatment_escalation_24h_v2=1),NULL::bigint),
  ('05_outcome','new start',(new_vaso_after_noaf_24h=1),NULL::bigint),
  ('05_outcome','recorded dose increase',(existing_vaso_dose_increase_20pct_eicu=1),NULL::bigint),
  ('05_outcome','additional agent',(additional_vaso_agent_24h=1),NULL::bigint),
  ('05_outcome','recorded death',(death_within_24h_after_noaf=1),NULL::bigint),
  ('05_outcome','treatment escalation OR (excludes death alone)',(treatment_or),NULL::bigint),
  ('05_outcome','death without recorded treatment escalation',(death_within_24h_after_noaf=1 AND NOT treatment_or),NULL::bigint),
  ('05_outcome','death with recorded treatment escalation',(death_within_24h_after_noaf=1 AND treatment_or),NULL::bigint),
  ('05_outcome','any of four components positive',(all_or),NULL::bigint),
  ('05_outcome','stored composite differs from four-component OR',((circulatory_treatment_escalation_24h_v2=1) IS DISTINCT FROM all_or),NULL::bigint),
  ('05_outcome','stored composite differs from treatment-only OR',((circulatory_treatment_escalation_24h_v2=1) IS DISTINCT FROM treatment_or),NULL::bigint),
  ('05_outcome','death flag differs from expired ICU-discharge time proxy',((death_within_24h_after_noaf=1) IS DISTINCT FROM death_proxy),NULL::bigint),
  ('05_outcome','component/composite missing or not binary',(new_vaso_after_noaf_24h IS NULL OR new_vaso_after_noaf_24h NOT IN (0,1) OR existing_vaso_dose_increase_20pct_eicu IS NULL OR existing_vaso_dose_increase_20pct_eicu NOT IN (0,1) OR additional_vaso_agent_24h IS NULL OR additional_vaso_agent_24h NOT IN (0,1) OR death_within_24h_after_noaf IS NULL OR death_within_24h_after_noaf NOT IN (0,1) OR circulatory_treatment_escalation_24h_v2 IS NULL OR circulatory_treatment_escalation_24h_v2 NOT IN (0,1)),0::bigint),
  ('05_outcome','pre/post support flags missing or not binary',(vaso_pre6_any IS NULL OR vaso_post24_any IS NULL OR vaso_pre6_any NOT IN (0,1) OR vaso_post24_any NOT IN (0,1)),0::bigint),
  ('05_outcome','no pre support with positive composite',(vaso_pre6_any=0 AND circulatory_treatment_escalation_24h_v2=1),NULL::bigint),
  ('05_outcome','no pre support total',(vaso_pre6_any=0),NULL::bigint),
  ('05_outcome','pre support with positive composite',(vaso_pre6_any=1 AND circulatory_treatment_escalation_24h_v2=1),NULL::bigint),
  ('05_outcome','pre support total',(vaso_pre6_any=1),NULL::bigint),
  ('05_outcome','new start flag differs from no pre + post support',((new_vaso_after_noaf_24h=1) IS DISTINCT FROM (vaso_pre6_any=0 AND vaso_post24_any=1)),NULL::bigint),
  ('03_time','unitadmitoffset nonzero or missing',(unitadmitoffset IS DISTINCT FROM 0),NULL::bigint),
  ('05_outcome','death flag differs from expired hospital-discharge proxy',((death_within_24h_after_noaf=1) IS DISTINCT FROM hosp_death_proxy),NULL::bigint)
 ) v(section,metric,hit,expected_n)
 GROUP BY v.section,population,v.metric,v.expected_n
),
patterns AS (
 SELECT '06_overlap'::text AS section, population,
  concat('new=',coalesce(new_vaso_after_noaf_24h::text,'NA'),
         ' dose=',coalesce(existing_vaso_dose_increase_20pct_eicu::text,'NA'),
         ' additional=',coalesce(additional_vaso_agent_24h::text,'NA'),
         ' death=',coalesce(death_within_24h_after_noaf::text,'NA'),
         ' composite=',coalesce(circulatory_treatment_escalation_24h_v2::text,'NA')) AS metric,
  count(*) AS n,NULL::bigint AS expected_n
 FROM scoped GROUP BY population,metric
),
dose_checks AS (
 SELECT '07_drug_reconstruction' AS section,a.population,v.metric,count(*) FILTER(WHERE v.hit) AS n,NULL::bigint AS expected_n
 FROM scoped a
 JOIN dose_check dc USING (patientunitstayid)
 CROSS JOIN LATERAL (VALUES
 ('positive dose/classes before index',(dc.num_pre>0)),
 ('positive dose/classes after index',(dc.num_post>0)),
 ('stored pre flag differs from positive dose/class',((a.vaso_pre6_any=1) IS DISTINCT FROM (dc.num_pre>0))),
 ('stored post flag differs from positive dose/class',((a.vaso_post24_any=1) IS DISTINCT FROM (dc.num_post>0))),
 ('new start differs from dose/classes 0 to >0',((a.new_vaso_after_noaf_24h=1) IS DISTINCT FROM (dc.num_pre=0 AND dc.num_post>0))),
 ('additional differs from any new class in supported stay',((a.additional_vaso_agent_24h=1) IS DISTINCT FROM (dc.num_pre>0 AND dc.has_new_class))),
 ('additional differs from increasing class count in supported stay',((a.additional_vaso_agent_24h=1) IS DISTINCT FROM (dc.num_pre>0 AND dc.num_post>dc.num_pre))),
 ('new class while on support (regardless of net count change)',(dc.num_pre>0 AND dc.has_new_class)),
 ('new class while on support without net class-count increase',(dc.num_pre>0 AND dc.has_new_class AND dc.num_post<=dc.num_pre)),
 ('stored pre class count differs from reconstructed count',(a.vaso_agent_count_pre6 IS DISTINCT FROM dc.num_pre)),
 ('stored post class count differs from reconstructed count',(a.vaso_agent_count_post24 IS DISTINCT FROM dc.num_post)),
 ('dose flag differs from saved positive class-unit count',((a.existing_vaso_dose_increase_20pct_eicu=1) IS DISTINCT FROM (coalesce(a.dose_increased_class_unit_count,0)>0))),
 ('dose flag missing or disagrees with dose table',(NOT EXISTS (SELECT 1 FROM work_noaf_ami_eicu.vaso_dose_window_dx t WHERE t.patientunitstayid=a.patientunitstayid AND t.existing_vaso_dose_increase_20pct_eicu IS NOT DISTINCT FROM a.existing_vaso_dose_increase_20pct_eicu AND t.dose_increased_class_unit_count IS NOT DISTINCT FROM a.dose_increased_class_unit_count))),
 ('at least one invalid pre/post drug class flag',(dc.invalid_class_flags>0))
 ) v(metric,hit)
 WHERE a.population IN ('all_candidates','included')
 GROUP BY a.population,v.metric
),
extras AS (
 SELECT '08_source' AS section,'all' AS population,'AF rhythm event rows' AS metric,count(*) AS n,0::bigint AS expected_n FROM work_noaf_ami_eicu.af_rhythm_events
 UNION ALL
 SELECT '08_source','all','AF diagnosis event rows',count(*),1279::bigint FROM work_noaf_ami_eicu.af_dx_events
 UNION ALL
 SELECT '08_source','all','dose reconstruction rows',count(*),246::bigint FROM dose_check
 UNION ALL
 SELECT '08_source','included','minimum K available',count(*) FILTER(WHERE potassium_min_pre24 IS NOT NULL),NULL::bigint FROM d
 UNION ALL
 SELECT '08_source',a.population,v.metric,count(*) FILTER(WHERE v.hit),NULL::bigint
 FROM scoped a JOIN dx USING (patientunitstayid)
 CROSS JOIN LATERAL (VALUES
  ('index has matching diagnosis row',dx.index_dx_n>0),
  ('index differs from earliest recorded diagnosis',a.noaf_offset IS DISTINCT FROM dx.min_any_dx),
  ('index differs from earliest diagnosis >=360 min',a.noaf_offset IS DISTINCT FROM dx.min_dx_ge6h),
  ('diagnosis before chosen index',dx.dx_before_index_n>0),
  ('index AF text only',dx.index_af_text AND NOT dx.index_afl_text),
  ('index AFL text only',dx.index_afl_text AND NOT dx.index_af_text),
  ('index both AF and AFL text',dx.index_af_text AND dx.index_afl_text),
  ('index no AF/AFL explicit text or no row',NOT dx.index_af_text AND NOT dx.index_afl_text)
 ) v(metric,hit)
 WHERE a.population IN ('all_candidates','included')
 GROUP BY a.population,v.metric
),
label_checks AS (
 SELECT '09_model_alignment' AS section,'included' AS population,v.metric,count(*) FILTER(WHERE v.hit) AS n,0::bigint AS expected_n
 FROM d
 CROSS JOIN LATERAL (VALUES
 ('component flags differ from saved outcome table',NOT EXISTS(
   SELECT 1 FROM o WHERE o.patientunitstayid=d.patientunitstayid
    AND o.new_vaso_after_noaf_24h IS NOT DISTINCT FROM d.new_vaso_after_noaf_24h
    AND o.existing_vaso_dose_increase_20pct_eicu IS NOT DISTINCT FROM d.existing_vaso_dose_increase_20pct_eicu
    AND o.additional_vaso_agent_24h IS NOT DISTINCT FROM d.additional_vaso_agent_24h
    AND o.death_within_24h_after_noaf IS NOT DISTINCT FROM d.death_within_24h_after_noaf)),
 ('export vaso pre flag/count differ from analysis data',NOT EXISTS(
   SELECT 1 FROM x WHERE x.record_id=d.patientunitstayid::text
    AND x.vaso_pre6_any IS NOT DISTINCT FROM d.vaso_pre6_any
    AND x.vaso_agent_count_pre6 IS NOT DISTINCT FROM d.vaso_agent_count_pre6))
 ) v(metric,hit)
 GROUP BY v.metric
)
SELECT * FROM counts
UNION ALL SELECT * FROM clinical_checks
UNION ALL SELECT * FROM patterns
UNION ALL SELECT * FROM dose_checks
UNION ALL SELECT * FROM extras
UNION ALL SELECT * FROM label_checks
ORDER BY section,population,metric;
-- END Q1_EICU


-- BEGIN Q2_MIMIC: run this block only in the corresponding database.
-- Metadata + targeted anomaly audit. No raw clinical table scan, DDL or patient IDs exported.
-- Do not infer true onset or treatment order from stored summary flags.
-- Columns: section, population, metric, n (count or catalog estimate), detail.
WITH
a AS (
 SELECT o.*,
        CASE WHEN EXISTS (SELECT 1 FROM work_noaf_ami.model_cohort_v1 m WHERE m.stay_id=o.stay_id)
             THEN 'included' ELSE 'excluded' END AS pop,
        (o.new_vaso_after_noaf_24h=1 OR o.existing_vaso_dose_increase_20pct=1 OR o.additional_vaso_agent_24h=1) AS treat,
        o.circulatory_treatment_escalation_24h AS y
 FROM work_noaf_ami.noaf_outcome_v3 o
),
rawrels AS (
 SELECT c.oid, n.nspname schema_name,c.relname object_name,c.relkind,c.reltuples
 FROM pg_catalog.pg_class c
 JOIN pg_catalog.pg_namespace n ON n.oid=c.relnamespace
 WHERE c.relkind IN ('r','p','v','m','f')
  AND n.nspname NOT IN ('pg_catalog','information_schema')
  AND n.nspname NOT LIKE 'pg_%'
  AND n.nspname NOT IN ('work_noaf_ami','work_noaf_ami_eicu')
  AND lower(c.relname) IN ('chartevents', 'inputevents', 'labevents', 'd_items', 'd_labitems', 'diagnoses_icd', 'patients', 'admissions', 'icustays', 'procedureevents', 'emar', 'emar_detail', 'prescriptions', 'norepinephrine', 'epinephrine', 'dopamine', 'dobutamine', 'phenylephrine', 'vasopressin', 'milrinone', 'vasoactive_agent', 'vitalsign', 'bg', 'sofa', 'sapsii', 'oasis', 'apsiii')
),
catalog AS (
 SELECT '03_source_metadata'::text AS section, 'catalog'::text AS population,
        concat(r.schema_name,'.',r.object_name,': columns') AS metric,
        CASE WHEN r.reltuples>=0 THEN r.reltuples::bigint END AS n,
        concat('kind=',r.relkind,'; ',
          (SELECT string_agg(concat(at.attname,':',pg_catalog.format_type(at.atttypid,at.atttypmod)), ', ' ORDER BY at.attnum)
           FROM pg_catalog.pg_attribute at WHERE at.attrelid=r.oid AND at.attnum>0 AND NOT at.attisdropped)) AS detail
 FROM rawrels r
 UNION ALL
 SELECT '03_source_metadata','catalog',
        concat(r.schema_name,'.',r.object_name,': index ',ic.relname),
        NULL::bigint,
        pg_catalog.pg_get_indexdef(i.indexrelid)
 FROM rawrels r JOIN pg_catalog.pg_index i ON i.indrelid=r.oid
 JOIN pg_catalog.pg_class ic ON ic.oid=i.indexrelid
),
early AS (
 SELECT '02_early_exit'::text AS section, pop AS population,
   concat('remaining ICU time=',CASE WHEN hours_from_noaf_to_icu_out IS NULL THEN 'missing'
    WHEN hours_from_noaf_to_icu_out<6 THEN '<6h'
    WHEN hours_from_noaf_to_icu_out<12 THEN '6-<12h'
    WHEN hours_from_noaf_to_icu_out<24 THEN '12-<24h' ELSE '>=24h' END,
    '; treatment=',treat::integer,'; death=',death_within_24h_after_noaf,'; composite=',y) AS metric,
   count(*) AS n,
   'Observed component flags; early exit without an event does not establish 24h event-free survival.'::text AS detail
 FROM a WHERE hours_from_noaf_to_icu_out<24 OR pop='excluded'
 GROUP BY pop,metric
),

anomaly AS (
 SELECT '01_chronology'::text AS section,pop AS population,
   concat('death-before-index; interval=',
     CASE WHEN noaf_time-deathtime<interval '1 hour' THEN '<1h'
          WHEN noaf_time-deathtime<interval '6 hours' THEN '1-<6h'
          WHEN noaf_time-deathtime<interval '24 hours' THEN '6-<24h' ELSE '>=24h' END,
     '; pre-ICU=',(deathtime<intime)::integer,
     '; same date as index=',(deathtime::date=noaf_time::date)::integer,
     '; midnight=',(deathtime::time=time '00:00:00')::integer,
     '; death-before-hospital-admit=',(deathtime<admittime)::integer,
     '; death-after-hospital-discharge=',(deathtime>dischtime)::integer,
     '; hospital_expire=',hospital_expire_flag,
     '; treatment=',treat::integer,'; composite=',y,'; death24=',death_within_24h_after_noaf) AS metric,
   count(*) AS n,
   'Investigate timestamp inconsistency; neither impute death time nor relabel from this aggregate.'::text AS detail
 FROM a WHERE deathtime<noaf_time
 GROUP BY pop,metric
 UNION ALL
 SELECT '01_chronology',pop,
        'recorded24h deaths with death after ICU outtime',
        count(*) FILTER (WHERE death_within_24h_after_noaf=1 AND deathtime>outtime),
        'Hospital death can occur after ICU discharge; compare actual source and available treatment time.'
 FROM a GROUP BY pop
 UNION ALL
 SELECT '01_chronology',pop,
        'recorded24h death and treatment escalation',
        count(*) FILTER (WHERE death_within_24h_after_noaf=1 AND treat),
        'Requires event-time reconstruction to determine order.'
 FROM a GROUP BY pop
),

feature_coverage AS (
 SELECT '05_coverage'::text AS section,'included'::text AS population,v.metric,
    count(*) FILTER (WHERE v.available) AS n,
    'Non-NULL in saved pre-index analysis table; source timestamp not yet verified.'::text AS detail
 FROM work_noaf_ami.model_dataset_for_r_v1 d
 CROSS JOIN LATERAL (VALUES
   ('minimum potassium',d.potassium_min_pre24 IS NOT NULL),
   ('maximum potassium',d.potassium_max_pre24 IS NOT NULL),
   ('minimum magnesium',d.magnesium_min_pre24 IS NOT NULL),
   ('maximum lactate',d.lactate_max_pre24 IS NOT NULL),
   ('minimum pH',d.ph_min_pre24 IS NOT NULL)
 ) v(metric,available)
 GROUP BY v.metric
)
SELECT * FROM anomaly
UNION ALL SELECT * FROM early
UNION ALL SELECT * FROM catalog
UNION ALL SELECT * FROM feature_coverage
ORDER BY section,population,metric;
-- END Q2_MIMIC


-- BEGIN Q2_EICU: run this block only in the corresponding database.
-- Metadata + targeted anomaly audit. No raw clinical table scan, DDL or patient IDs exported.
-- Do not infer true onset or treatment order from stored summary flags.
-- Columns: section, population, metric, n (count or catalog estimate), detail.
WITH
a AS (
 SELECT o.*,
        CASE WHEN EXISTS (SELECT 1 FROM work_noaf_ami_eicu.model_cohort_dx_v2 m WHERE m.patientunitstayid=o.patientunitstayid)
             THEN 'included' ELSE 'excluded' END AS pop,
        (o.new_vaso_after_noaf_24h=1 OR o.existing_vaso_dose_increase_20pct_eicu=1 OR o.additional_vaso_agent_24h=1) AS treat,
        o.circulatory_treatment_escalation_24h_v2 AS y
 FROM work_noaf_ami_eicu.noaf_outcome_dx_v2 o
),
rawrels AS (
 SELECT c.oid, n.nspname schema_name,c.relname object_name,c.relkind,c.reltuples
 FROM pg_catalog.pg_class c
 JOIN pg_catalog.pg_namespace n ON n.oid=c.relnamespace
 WHERE c.relkind IN ('r','p','v','m','f')
  AND n.nspname NOT IN ('pg_catalog','information_schema')
  AND n.nspname NOT LIKE 'pg_%'
  AND n.nspname NOT IN ('work_noaf_ami','work_noaf_ami_eicu')
  AND lower(c.relname) IN ('patient', 'diagnosis', 'infusiondrug', 'lab', 'vitalperiodic', 'vitalaperiodic', 'nursecharting', 'medication', 'treatment', 'admissiondrug', 'pasthistory', 'apacheapsvar', 'apachepredvar', 'apachepatientresult')
),
catalog AS (
 SELECT '03_source_metadata'::text AS section, 'catalog'::text AS population,
        concat(r.schema_name,'.',r.object_name,': columns') AS metric,
        CASE WHEN r.reltuples>=0 THEN r.reltuples::bigint END AS n,
        concat('kind=',r.relkind,'; ',
          (SELECT string_agg(concat(at.attname,':',pg_catalog.format_type(at.atttypid,at.atttypmod)), ', ' ORDER BY at.attnum)
           FROM pg_catalog.pg_attribute at WHERE at.attrelid=r.oid AND at.attnum>0 AND NOT at.attisdropped)) AS detail
 FROM rawrels r
 UNION ALL
 SELECT '03_source_metadata','catalog',
        concat(r.schema_name,'.',r.object_name,': index ',ic.relname),
        NULL::bigint,
        pg_catalog.pg_get_indexdef(i.indexrelid)
 FROM rawrels r JOIN pg_catalog.pg_index i ON i.indrelid=r.oid
 JOIN pg_catalog.pg_class ic ON ic.oid=i.indexrelid
),
early AS (
 SELECT '02_early_exit'::text AS section, pop AS population,
   concat('remaining ICU time=',CASE WHEN hours_from_noaf_to_icu_out IS NULL THEN 'missing'
    WHEN hours_from_noaf_to_icu_out<6 THEN '<6h'
    WHEN hours_from_noaf_to_icu_out<12 THEN '6-<12h'
    WHEN hours_from_noaf_to_icu_out<24 THEN '12-<24h' ELSE '>=24h' END,
    '; treatment=',treat::integer,'; death=',death_within_24h_after_noaf,'; composite=',y) AS metric,
   count(*) AS n,
   'Observed component flags; early exit without an event does not establish 24h event-free survival.'::text AS detail
 FROM a WHERE hours_from_noaf_to_icu_out<24 OR pop='excluded'
 GROUP BY pop,metric
),

death_proxy AS (
 SELECT a.*,
  coalesce(lower(trim(unitdischargestatus))='expired' AND unitdischargeoffset>=noaf_offset AND unitdischargeoffset<=noaf_offset+1440,false) AS icu_proxy,
  coalesce(lower(trim(hospitaldischargestatus))='expired' AND hospitaldischargeoffset>=noaf_offset AND hospitaldischargeoffset<=noaf_offset+1440,false) AS hospital_proxy
 FROM a
),
anomaly AS (
 SELECT '01_chronology'::text AS section,pop AS population,
  concat('recorded24h=',death_within_24h_after_noaf,
   '; ICU-death-proxy=',icu_proxy::integer,'; hospital-death-proxy=',hospital_proxy::integer,
   '; ICU-discharge-status=',coalesce(unitdischargestatus,'missing'),
   '; hospital-discharge-status=',coalesce(hospitaldischargestatus,'missing'),
   '; hospital-discharge-after-ICU=',(hospitaldischargeoffset>unitdischargeoffset)::integer,
   '; treatment=',treat::integer,'; composite=',y) AS metric,
  count(*) AS n,
  'Discharge status with offset is a death-time proxy; exact time is not independently documented here.'::text AS detail
 FROM death_proxy WHERE death_within_24h_after_noaf=1 OR icu_proxy OR hospital_proxy
 GROUP BY pop,metric
 UNION ALL
 SELECT '01_chronology',pop,'hospital discharge offset earlier than ICU discharge',
        count(*) FILTER(WHERE hospitaldischargeoffset<unitdischargeoffset),
        'Checks consistency of saved relative time coordinates.'
 FROM a GROUP BY pop
),
index_rhythm AS (
 SELECT a.patientunitstayid,
  coalesce(bool_or(d.diagnosisstring ILIKE '%atrial fibrillation%'),false) af_text,
  coalesce(bool_or(d.diagnosisstring ILIKE '%atrial flutter%'),false) afl_text
 FROM a LEFT JOIN work_noaf_ami_eicu.af_dx_events d ON d.patientunitstayid=a.patientunitstayid AND d.af_offset=a.noaf_offset
 GROUP BY a.patientunitstayid
),
rhythm_rows AS (
 SELECT a.*,
    CASE WHEN r.af_text AND NOT r.afl_text THEN 'AF text only'
         WHEN r.afl_text AND NOT r.af_text THEN 'AFL text only'
         WHEN r.af_text AND r.afl_text THEN 'both text labels'
         ELSE 'unclear/no matching text' END AS rhythm
 FROM a JOIN index_rhythm r USING (patientunitstayid)
),
rhythm_summary AS (
 SELECT '04_subtype'::text AS section, pop AS population,
   concat(rhythm,': ',v.metric) AS metric,
   count(*) FILTER(WHERE v.hit) AS n,
   'Classification from exact-index diagnosis text, not ECG-confirmed rhythm.'::text AS detail
 FROM rhythm_rows CROSS JOIN LATERAL (VALUES
   ('stays',true),('composite events',y=1),('treatment events',treat),('deaths',death_within_24h_after_noaf=1)
 ) v(metric,hit)
 GROUP BY pop,rhythm,v.metric
),

feature_coverage AS (
 SELECT '05_coverage'::text AS section,'included'::text AS population,v.metric,
    count(*) FILTER (WHERE v.available) AS n,
    'Non-NULL in saved pre-index analysis table; source timestamp not yet verified.'::text AS detail
 FROM work_noaf_ami_eicu.model_dataset_dx_v2 d
 CROSS JOIN LATERAL (VALUES
   ('minimum potassium',d.potassium_min_pre24 IS NOT NULL),
   ('maximum potassium',d.potassium_max_pre24 IS NOT NULL),
   ('minimum magnesium',d.magnesium_min_pre24 IS NOT NULL),
   ('maximum lactate',d.lactate_max_pre24 IS NOT NULL),
   ('minimum pH',d.ph_min_pre24 IS NOT NULL)
 ) v(metric,available)
 GROUP BY v.metric
)
SELECT * FROM anomaly
UNION ALL SELECT * FROM early
UNION ALL SELECT * FROM catalog
UNION ALL SELECT * FROM rhythm_summary
UNION ALL SELECT * FROM feature_coverage
ORDER BY section,population,metric;
-- END Q2_EICU

-- BEGIN Q3_MIMIC: exact-index rhythm and source-derived vasoactive timeline.
-- Run only this block on MIMIC-IV. Read-only aggregate output, no patient identifiers.
-- Uses charttime equality (existing index), bounded vital-sign lookups, and a single
-- join per small vasoactive derived source (combined and individual). No labevents scan.
-- Timing comparisons are alternative reconstructions, not assertions about old SQL.
WITH c AS MATERIALIZED (
 SELECT o.*, CASE WHEN EXISTS(SELECT 1 FROM work_noaf_ami.model_cohort_v1 m WHERE m.stay_id=o.stay_id)
  THEN 'included' ELSE 'excluded' END AS pop,
  (o.new_vaso_after_noaf_24h=1 OR o.existing_vaso_dose_increase_20pct=1 OR o.additional_vaso_agent_24h=1) AS treat
 FROM work_noaf_ami.noaf_outcome_v3 o
),
rhythm_raw AS (
 SELECT c.stay_id, c.pop, c.deathtime<c.noaf_time AS death_before_index, c.circulatory_treatment_escalation_24h AS y,
  r.n_rows, r.n_af, r.n_afl, r.n_available, r.n_late, r.n_missing_store, r.n_id_mismatch
 FROM c
 CROSS JOIN LATERAL (
  SELECT count(*) AS n_rows,
   count(*) FILTER(WHERE z.af) AS n_af, count(*) FILTER(WHERE z.afl) AS n_afl,
   count(*) FILTER(WHERE (z.af OR z.afl) AND z.storetime<=c.noaf_time) AS n_available,
   count(*) FILTER(WHERE (z.af OR z.afl) AND z.storetime>c.noaf_time) AS n_late,
   count(*) FILTER(WHERE (z.af OR z.afl) AND z.storetime IS NULL) AS n_missing_store,
   count(*) FILTER(WHERE z.subject_id IS DISTINCT FROM c.subject_id OR z.hadm_id IS DISTINCT FROM c.hadm_id) AS n_id_mismatch
  FROM (
   SELECT ce.subject_id,ce.hadm_id,ce.storetime,
    (ce.value ILIKE '%atrial fibrillation%' OR lower(trim(ce.value))='af') AS af,
    (ce.value ILIKE '%atrial flutter%' OR lower(trim(ce.value)) IN ('afl','a flut')) AS afl
   FROM mimiciv_icu.chartevents ce
   WHERE ce.charttime=c.noaf_time AND ce.stay_id=c.stay_id AND ce.itemid=220048
  ) z
 ) r
),
rhythm_group AS (
 SELECT *, CASE WHEN n_af>0 AND n_afl=0 THEN 'AF text only'
 WHEN n_afl>0 AND n_af=0 THEN 'AFL text only'
 WHEN n_af>0 AND n_afl>0 THEN 'both'
 WHEN n_rows=0 THEN 'no exact index source row' ELSE 'other or unclear' END AS rhythm
 FROM rhythm_raw
),
rhythm_summary AS (
 SELECT '01_rhythm'::text AS section,pop AS population,concat(rhythm,': ',v.metric) AS metric,
  count(*) FILTER(WHERE v.hit) AS n,'Exact charttime with itemid 220048; text classification, not ECG adjudication.'::text AS detail
 FROM rhythm_group CROSS JOIN LATERAL (VALUES ('stays',true),('composite events',y=1),
 ('at least one AF/AFL row stored by charttime',n_available>0),
 ('AF/AFL found but none stored by charttime',n_af+n_afl>0 AND n_available=0),
 ('any AF/AFL late storetime',n_late>0),('any AF/AFL missing storetime',n_missing_store>0),
 ('any source subject/hadm mismatch',n_id_mismatch>0)) v(metric,hit)
 GROUP BY pop,rhythm,v.metric
 UNION ALL
 SELECT '01_rhythm',pop,concat('death-before-index: ',rhythm),count(*),
  'Contradictory chronology; do not impute or auto-relabel.'
 FROM rhythm_group WHERE death_before_index GROUP BY pop,rhythm
),
source_check AS MATERIALIZED (
 SELECT c.stay_id,
  bool_or(h.hadm_id IS NOT NULL AND h.deathtime IS NOT DISTINCT FROM c.deathtime) AS admission_match,
  bool_or(i.stay_id IS NOT NULL AND i.intime IS NOT DISTINCT FROM c.intime AND i.outtime IS NOT DISTINCT FROM c.outtime) AS icu_match
 FROM c LEFT JOIN mimiciv_hosp.admissions h ON h.hadm_id=c.hadm_id AND h.subject_id=c.subject_id
 LEFT JOIN mimiciv_icu.icustays i ON i.stay_id=c.stay_id
 GROUP BY c.stay_id
),
chronology AS (
 SELECT '02_chronology'::text AS section,pop AS population,v.metric,count(*) FILTER(WHERE v.hit) AS n,
  'Compare saved time with source admission/ICU tables.'::text AS detail
 FROM c JOIN source_check x USING(stay_id) CROSS JOIN LATERAL (VALUES
  ('saved death before index',c.deathtime<c.noaf_time),
  ('source admission death time matches saved',x.admission_match),
  ('source ICU times match saved',x.icu_match),
  ('death-before-index confirmed in hospital source',c.deathtime<c.noaf_time AND x.admission_match)
 ) v(metric,hit)
 GROUP BY pop,v.metric
),
saved AS MATERIALIZED (
 SELECT c.stay_id, c.pop, c.noaf_time, k.agent, k.pre, k.post
 FROM c CROSS JOIN LATERAL (VALUES
  ('dopamine',dopamine_pre6_max,dopamine_post24_max),
  ('epinephrine',epinephrine_pre6_max,epinephrine_post24_max),
  ('norepinephrine',norepinephrine_pre6_max,norepinephrine_post24_max),
  ('phenylephrine',phenylephrine_pre6_max,phenylephrine_post24_max),
  ('vasopressin',vasopressin_pre6_max,vasopressin_post24_max),
  ('dobutamine',dobutamine_pre6_max,dobutamine_post24_max),
  ('milrinone',milrinone_pre6_max,milrinone_post24_max)
 ) k(agent,pre,post)
),
segments AS MATERIALIZED (
 SELECT c.stay_id,c.noaf_time,v.starttime,v.endtime,
  v.dopamine,v.epinephrine,v.norepinephrine,v.phenylephrine,v.vasopressin,v.dobutamine,v.milrinone
 FROM c JOIN mimiciv_derived.vasoactive_agent v ON v.stay_id=c.stay_id
  AND v.starttime<=c.noaf_time+interval '24 hours' AND v.endtime>=c.noaf_time-interval '6 hours'
),
long_source AS MATERIALIZED (
 SELECT 'combined'::text AS src,v.stay_id,v.noaf_time,v.starttime,v.endtime,x.agent,x.rate
 FROM segments v CROSS JOIN LATERAL (VALUES
  ('dopamine',v.dopamine),('epinephrine',v.epinephrine),('norepinephrine',v.norepinephrine),
  ('phenylephrine',v.phenylephrine),('vasopressin',v.vasopressin),('dobutamine',v.dobutamine),('milrinone',v.milrinone)
 ) x(agent,rate)
 WHERE x.rate>0 AND x.rate<'Infinity'::double precision AND v.endtime>v.starttime
 UNION ALL
 SELECT 'individual',c.stay_id,c.noaf_time,d.starttime,d.endtime,d.agent,d.vaso_rate
 FROM c JOIN (
  SELECT stay_id,starttime,endtime,vaso_rate,'dopamine'::text AS agent FROM mimiciv_derived.dopamine
  UNION ALL
  SELECT stay_id,starttime,endtime,vaso_rate,'epinephrine'::text AS agent FROM mimiciv_derived.epinephrine
  UNION ALL
  SELECT stay_id,starttime,endtime,vaso_rate,'norepinephrine'::text AS agent FROM mimiciv_derived.norepinephrine
  UNION ALL
  SELECT stay_id,starttime,endtime,vaso_rate,'phenylephrine'::text AS agent FROM mimiciv_derived.phenylephrine
  UNION ALL
  SELECT stay_id,starttime,endtime,vaso_rate,'vasopressin'::text AS agent FROM mimiciv_derived.vasopressin
  UNION ALL
  SELECT stay_id,starttime,endtime,vaso_rate,'dobutamine'::text AS agent FROM mimiciv_derived.dobutamine
  UNION ALL
  SELECT stay_id,starttime,endtime,vaso_rate,'milrinone'::text AS agent FROM mimiciv_derived.milrinone
 ) d ON d.stay_id=c.stay_id AND d.starttime<=c.noaf_time+interval '24 hours'
 AND d.endtime>=c.noaf_time-interval '6 hours'
 WHERE d.vaso_rate>0 AND d.vaso_rate<'Infinity'::double precision AND d.endtime>d.starttime
),
recon AS (
 SELECT src.src,s.stay_id,s.pop,s.agent,s.pre,s.post,
  coalesce(max(l.rate) FILTER(WHERE l.starttime<s.noaf_time AND l.endtime>s.noaf_time-interval '6 hours'),0) pre_overlap,
  coalesce(max(l.rate) FILTER(WHERE l.starttime<s.noaf_time+interval '24 hours' AND l.endtime>s.noaf_time),0) post_overlap,
  coalesce(max(l.rate) FILTER(WHERE l.starttime>=s.noaf_time-interval '6 hours' AND l.starttime<s.noaf_time),0) pre_start,
  coalesce(max(l.rate) FILTER(WHERE l.starttime>=s.noaf_time AND l.starttime<s.noaf_time+interval '24 hours'),0) post_start,
  coalesce(max(l.rate) FILTER(WHERE l.starttime<=s.noaf_time AND l.endtime>=s.noaf_time-interval '6 hours'),0) pre_closed,
  coalesce(max(l.rate) FILTER(WHERE l.starttime<=s.noaf_time+interval '24 hours' AND l.endtime>=s.noaf_time),0) post_closed,
  min(greatest(l.starttime,s.noaf_time)) FILTER(WHERE l.starttime<s.noaf_time+interval '24 hours' AND l.endtime>s.noaf_time
    AND (coalesce(s.pre,0)=0 OR l.rate>=1.2*s.pre)) AS first_overlap,
  min(l.starttime) FILTER(WHERE l.starttime>=s.noaf_time AND l.starttime<s.noaf_time+interval '24 hours'
    AND (coalesce(s.pre,0)=0 OR l.rate>=1.2*s.pre)) AS first_start
 FROM saved s CROSS JOIN (VALUES ('combined'),('individual')) src(src)
 LEFT JOIN long_source l ON l.stay_id=s.stay_id AND l.agent=s.agent AND l.src=src.src
 GROUP BY src.src,s.stay_id,s.pop,s.agent,s.pre,s.post
),
matches AS (
 SELECT *,
 (abs(pre_overlap-coalesce(pre,0))<=1e-8*greatest(1,abs(coalesce(pre,0))) AND
  abs(post_overlap-coalesce(post,0))<=1e-8*greatest(1,abs(coalesce(post,0)))) AS match_overlap,
 (abs(pre_start-coalesce(pre,0))<=1e-8*greatest(1,abs(coalesce(pre,0))) AND
  abs(post_start-coalesce(post,0))<=1e-8*greatest(1,abs(coalesce(post,0)))) AS match_start,
 (abs(pre_closed-coalesce(pre,0))<=1e-8*greatest(1,abs(coalesce(pre,0))) AND
  abs(post_closed-coalesce(post,0))<=1e-8*greatest(1,abs(coalesce(post,0)))) AS match_closed
 FROM recon
),
perstay AS (
 SELECT src,stay_id, pop, bool_and(match_overlap) overlap_ok,bool_and(match_start) start_ok,
  bool_and(match_closed) closed_ok,min(first_overlap) first_overlap,min(first_start) first_start
 FROM matches GROUP BY src,stay_id,pop
),
dose_summary AS (
 SELECT '03_vaso_source'::text AS section,pop AS population,concat(src,': ',agent,': ',v.metric) AS metric,count(*) FILTER(WHERE v.hit) AS n,
  'Mismatch of pre/post maxima from derived interval source versus saved maxima; diagnostic reconstruction.'::text AS detail
 FROM matches CROSS JOIN LATERAL (VALUES
 ('strict overlap mismatch',NOT match_overlap),('start-in-window mismatch',NOT match_start),('closed overlap mismatch',NOT match_closed)
 ) v(metric,hit) GROUP BY src,pop,agent,v.metric
 UNION ALL
 SELECT '03_vaso_source',pop,concat(src,': ',v.metric),count(*) FILTER(WHERE v.hit),
  'All seven agent maxima, not merely total count.'
 FROM perstay CROSS JOIN LATERAL(VALUES
 ('stays',true),('all maxima match strict overlap',overlap_ok),('all maxima match start-only',start_ok),('all maxima match closed overlap',closed_ok)
 ) v(metric,hit) GROUP BY src,pop,v.metric
 UNION ALL
 SELECT '03_vaso_source',c.pop,concat(p.src,': ',v.metric),count(*) FILTER(WHERE v.hit),
  'Candidate reconstruction versus recorded treatment component OR.'
 FROM c JOIN perstay p USING(stay_id) CROSS JOIN LATERAL (VALUES
 ('strict overlap event flag differs from saved',c.treat IS DISTINCT FROM (p.first_overlap IS NOT NULL)),
 ('start-only event flag differs from saved',c.treat IS DISTINCT FROM (p.first_start IS NOT NULL)),
 ('strict overlap first event after ICU discharge',p.first_overlap>c.outtime),
 ('strict overlap first event at/after known death',c.deathtime IS NOT NULL AND p.first_overlap>=c.deathtime),
 ('strict overlap first event within 24h and before ICU discharge',p.first_overlap IS NOT NULL AND p.first_overlap<c.outtime)
 ) v(metric,hit) GROUP BY p.src,c.pop,v.metric
),
death_order AS (
 SELECT '04_death_order'::text AS section,c.pop AS population,
 concat(p.src,': ',v.algorithm,': ',CASE
  WHEN NOT v.matched OR v.t IS NULL OR c.deathtime IS NULL THEN 'unresolved'
  WHEN v.t<c.deathtime THEN 'first qualifying segment before recorded death'
  WHEN v.t=c.deathtime THEN 'same timestamp'
  ELSE 'first qualifying segment after recorded death' END) AS metric,count(*) AS n,
 'Restricted to recorded death+escalation; order based on derived segment and saved hospital-death timestamp, not clinician decision.'::text AS detail
 FROM c JOIN perstay p USING(stay_id)
 CROSS JOIN LATERAL(VALUES ('strict overlap',p.overlap_ok,p.first_overlap),('start-only',p.start_ok,p.first_start)) v(algorithm,matched,t)
 WHERE c.death_within_24h_after_noaf=1 AND c.treat
 GROUP BY c.pop,metric
),
vitals AS (
 SELECT c.stay_id,c.pop,z.hr_n,z.post_map_n,z.map_span_min
 FROM c
 CROSS JOIN LATERAL (
  SELECT count(*) FILTER(WHERE v.charttime<c.noaf_time AND v.heart_rate BETWEEN 20 AND 250) AS hr_n,
   count(*) FILTER(WHERE v.charttime>=c.noaf_time AND ((v.mbp BETWEEN 20 AND 200) OR (v.mbp_ni BETWEEN 20 AND 200))) AS post_map_n,
   extract(epoch FROM (max(v.charttime) FILTER(WHERE v.charttime>=c.noaf_time AND (v.mbp BETWEEN 20 AND 200 OR v.mbp_ni BETWEEN 20 AND 200))
     -min(v.charttime) FILTER(WHERE v.charttime>=c.noaf_time AND (v.mbp BETWEEN 20 AND 200 OR v.mbp_ni BETWEEN 20 AND 200))))/60.0 AS map_span_min
  FROM mimiciv_derived.vitalsign v WHERE v.stay_id=c.stay_id
    AND v.charttime>=c.noaf_time-interval '1 hour'
    AND v.charttime<least(c.noaf_time+interval '24 hours',c.outtime,CASE WHEN c.deathtime>=c.noaf_time THEN c.deathtime ELSE c.outtime END)
 ) z
 WHERE c.pop='included'
),
vital_summary AS (
 SELECT '05_objective_coverage'::text AS section,pop AS population,v.metric,count(*) FILTER(WHERE v.hit) AS n,
  'Coverage only: HR in prior 1h and valid MAP during available 24h ICU observation, not a sustained hypotension definition.'::text AS detail
 FROM vitals CROSS JOIN LATERAL(VALUES
 ('near-index HR available',hr_n>=1),('post-index MAP available',post_map_n>=1),
 ('post-index MAP >=2 readings spanning >=15min',post_map_n>=2 AND map_span_min>=15)
 ) v(metric,hit) GROUP BY pop,v.metric
)
SELECT * FROM rhythm_summary UNION ALL SELECT * FROM chronology UNION ALL SELECT * FROM dose_summary
UNION ALL SELECT * FROM death_order UNION ALL SELECT * FROM vital_summary
ORDER BY section,population,metric;
-- END Q3_MIMIC

-- BEGIN Q3_EICU: person identity, source infusion record chronology and unit audit.
-- Run only this block on eICU. Read-only aggregate output, no patient identifiers.
-- Bounded indexed reads by patientunitstayid+offset; no nursecharting scan.
-- Drug name/unit and numeric drugrate are diagnostic alternative reconstructions.
-- Do not substitute infusionrate (often mL/hr) for drugrate.
WITH c AS MATERIALIZED (
 SELECT o.*,CASE WHEN EXISTS(SELECT 1 FROM work_noaf_ami_eicu.model_cohort_dx_v2 m WHERE m.patientunitstayid=o.patientunitstayid)
 THEN 'included' ELSE 'excluded' END AS pop,
 (o.new_vaso_after_noaf_24h=1 OR o.existing_vaso_dose_increase_20pct_eicu=1 OR o.additional_vaso_agent_24h=1) AS treat
 FROM work_noaf_ami_eicu.noaf_outcome_dx_v2 o
),
person AS (
 SELECT c.patientunitstayid,c.pop,c.noaf_offset,c.death_within_24h_after_noaf,c.treat,
 p.uniquepid,p.patienthealthsystemstayid AS raw_hosp_id,p.patientunitstayid AS raw_stay,
 (p.patienthealthsystemstayid IS NOT DISTINCT FROM c.patienthealthsystemstayid) AS hospital_id_match,
 (p.unitdischargeoffset IS NOT DISTINCT FROM c.unitdischargeoffset AND p.hospitaldischargeoffset IS NOT DISTINCT FROM c.hospitaldischargeoffset
 AND p.unitdischargestatus IS NOT DISTINCT FROM c.unitdischargestatus AND p.hospitaldischargestatus IS NOT DISTINCT FROM c.hospitaldischargestatus) AS discharge_match,
 (p.hospitaldischargeoffset<p.unitdischargeoffset) AS hosp_out_before_unit_out,
 p.unitdischargestatus,p.hospitaldischargestatus,
 CASE WHEN p.hospitaldischargeoffset<p.unitdischargeoffset AND p.unitdischargeoffset-p.hospitaldischargeoffset<=5 THEN '<=5min'
 WHEN p.hospitaldischargeoffset<p.unitdischargeoffset AND p.unitdischargeoffset-p.hospitaldischargeoffset<=60 THEN '>5-60min'
 WHEN p.hospitaldischargeoffset<p.unitdischargeoffset THEN '>60min' ELSE 'not earlier' END AS offset_bin
 FROM c LEFT JOIN public.patient p USING(patientunitstayid)
),
identity_summary AS (
 SELECT '01_identity'::text AS section,pop AS population,'distinct nonempty uniquepid'::text AS metric,
  count(DISTINCT nullif(trim(uniquepid),'')) AS n,'Person-level identifier from patient; do not export individual identifiers.'::text AS detail
 FROM person GROUP BY pop
 UNION ALL SELECT '01_identity',pop,'rows with missing uniquepid',count(*) FILTER(WHERE nullif(trim(uniquepid),'') IS NULL),'Audit patient clustering.' FROM person GROUP BY pop
 UNION ALL SELECT '01_identity',pop,'rows unmatched / hospital ID differs / discharge fields differ',count(*) FILTER(WHERE raw_stay IS NULL OR NOT hospital_id_match OR NOT discharge_match),
 'Checks saved patient time coordinates.' FROM person GROUP BY pop
 UNION ALL SELECT '01_identity','all_candidates','distinct nonempty uniquepid',count(DISTINCT nullif(trim(uniquepid),'')),'Across included and excluded stays.' FROM person
 UNION ALL SELECT '01_identity',pop,concat('hospital discharge before ICU: ',offset_bin,'; ICU=',coalesce(unitdischargestatus,'missing'),
 '; hospital=',coalesce(hospitaldischargestatus,'missing'),'; death24=',death_within_24h_after_noaf,'; treatment=',treat::integer),
 count(*),'Source-level time-coordinate anomaly; not corrected here.'
 FROM person WHERE hosp_out_before_unit_out GROUP BY pop,3
),
raw AS MATERIALIZED (
 SELECT c.patientunitstayid,c.noaf_offset, i.infusionoffset, trim(i.drugname) AS raw_name, lower(trim(i.drugname)) AS name,
 trim(i.drugrate) AS rate_text
 FROM c CROSS JOIN LATERAL (
  SELECT infusionoffset,drugname,drugrate FROM public.infusiondrug i
  WHERE i.patientunitstayid=c.patientunitstayid AND i.infusionoffset>=c.noaf_offset-360 AND i.infusionoffset<=c.noaf_offset+1440
  OFFSET 0
 ) i
),
classified AS MATERIALIZED (
 SELECT *,CASE
  WHEN name LIKE '%volume%' THEN NULL
  WHEN name ~ '(norepinephrine|noradrenaline|levophed|norepi)' THEN 'norepinephrine'
  WHEN name ~ '(epinephrine|adrenaline)' THEN 'epinephrine'
  WHEN name ~ '(phenylephrine|neo[ -]?synephrine)' THEN 'phenylephrine'
  WHEN name LIKE '%vasopressin%' THEN 'vasopressin'
  WHEN name LIKE '%dobutamine%' THEN 'dobutamine'
  WHEN name LIKE '%dopamine%' THEN 'dopamine'
  WHEN name LIKE '%milrinone%' THEN 'milrinone' END AS agent,
  nullif(regexp_replace((regexp_match(name,'[(]([^()]*)[)][[:space:]]*$'))[1],'[[:space:]]+','','g'),'') AS unit_text,
  CASE WHEN rate_text ~ '^[+-]?([0-9]+([.][0-9]*)?|[.][0-9]+)([eE][+-]?[0-9]{1,3})?$' THEN rate_text::numeric END AS rate
 FROM raw
),
drugs AS MATERIALIZED (
 SELECT *,coalesce(unit_text ~ '^(mcg|ug|µg|μg|mg|unit|units|iu|u)/(kg/)?(min|minute|hr|hour|h)$',false) AS explicit_unit
 FROM classified WHERE agent IS NOT NULL
),
unit_summary AS (
 SELECT '02_raw_labels'::text AS section,'all_candidates'::text AS population,
  concat(agent,': ',coalesce(raw_name,'(missing)')) AS metric,count(*) AS n,
  concat('unit=',coalesce(unit_text,'unparsed'),'; explicit dose unit=',explicit_unit::integer,
  '; strictly numeric=',count(*) FILTER(WHERE rate IS NOT NULL),'; positive numeric=',count(*) FILTER(WHERE rate>0),
  '; zero=',count(*) FILTER(WHERE rate=0)) AS detail
 FROM drugs GROUP BY agent,raw_name,unit_text,explicit_unit
),
class_saved AS (
 SELECT c.patientunitstayid,c.pop,c.noaf_offset,z.agent,z.pre,z.post
 FROM c JOIN work_noaf_ami_eicu.vaso_window_dx w USING(patientunitstayid)
 CROSS JOIN LATERAL(VALUES
 ('dopamine',w.dopamine_pre6,w.dopamine_post24),('epinephrine',w.epinephrine_pre6,w.epinephrine_post24),
 ('norepinephrine',w.norepinephrine_pre6,w.norepinephrine_post24),('phenylephrine',w.phenylephrine_pre6,w.phenylephrine_post24),
 ('vasopressin',w.vasopressin_pre6,w.vasopressin_post24),('dobutamine',w.dobutamine_pre6,w.dobutamine_post24),
 ('milrinone',w.milrinone_pre6,w.milrinone_post24)
 ) z(agent,pre,post)
),
class_recon AS (
 SELECT s.patientunitstayid,s.pop,s.agent,s.pre,s.post,
 count(*) FILTER(WHERE d.infusionoffset<s.noaf_offset)>0 AS pre_any,
 count(*) FILTER(WHERE d.infusionoffset>=s.noaf_offset AND d.infusionoffset<s.noaf_offset+1440)>0 AS post_any,
 count(*) FILTER(WHERE d.infusionoffset<s.noaf_offset AND d.rate>0)>0 AS pre_pos,
 count(*) FILTER(WHERE d.infusionoffset>=s.noaf_offset AND d.infusionoffset<s.noaf_offset+1440 AND d.rate>0)>0 AS post_pos,
 min(d.infusionoffset) FILTER(WHERE d.infusionoffset>=s.noaf_offset AND d.infusionoffset<s.noaf_offset+1440 AND d.rate>0 AND s.pre=0) AS first_new_candidate
 FROM class_saved s LEFT JOIN drugs d ON d.patientunitstayid=s.patientunitstayid AND d.agent=s.agent
 GROUP BY s.patientunitstayid,s.pop,s.agent,s.pre,s.post
),
dose_per_unit AS (
 SELECT patientunitstayid,agent,unit_text,explicit_unit,
 max(rate) FILTER(WHERE infusionoffset<noaf_offset AND rate>0) AS pre_max,
 max(rate) FILTER(WHERE infusionoffset>=noaf_offset AND infusionoffset<noaf_offset+1440 AND rate>0) AS post_max
 FROM drugs GROUP BY patientunitstayid,agent,unit_text,explicit_unit
),
dose_per_stay AS (
 SELECT u.patientunitstayid,
 bool_or(coalesce(u.pre_max>0 AND u.post_max>=1.2*u.pre_max AND u.explicit_unit,false)) AS known_unit_increase,
 bool_or(coalesce(u.pre_max>0 AND u.post_max>=1.2*u.pre_max,false)) AS all_unit_increase
 FROM dose_per_unit u GROUP BY u.patientunitstayid
),
dose_first AS (
 SELECT u.patientunitstayid,min(d.infusionoffset) AS first_dose_candidate
 FROM dose_per_unit u JOIN drugs d ON d.patientunitstayid=u.patientunitstayid AND d.agent=u.agent AND d.unit_text IS NOT DISTINCT FROM u.unit_text
 WHERE u.explicit_unit AND u.pre_max>0 AND d.rate>=1.2*u.pre_max
 AND d.infusionoffset>=d.noaf_offset AND d.infusionoffset<d.noaf_offset+1440
 GROUP BY u.patientunitstayid
),
perstay AS (
 SELECT patientunitstayid,pop,
 bool_and((pre=1)=pre_any AND (post=1)=post_any) AS any_match,
 bool_and((pre=1)=pre_pos AND (post=1)=post_pos) AS pos_match,
 min(first_new_candidate) AS first_new_candidate
 FROM class_recon GROUP BY patientunitstayid,pop
),
comparison AS (
 SELECT c.*,p.any_match,p.pos_match,
 coalesce(s.known_unit_increase,false) AS known_increase,coalesce(s.all_unit_increase,false) AS all_increase,
 least(p.first_new_candidate,d.first_dose_candidate) AS first_candidate
 FROM c LEFT JOIN perstay p USING(patientunitstayid) LEFT JOIN dose_per_stay s USING(patientunitstayid)
 LEFT JOIN dose_first d USING(patientunitstayid)
),
compare_summary AS (
 SELECT '03_vaso_source'::text AS section,pop AS population,concat(agent,': ',v.metric) AS metric,
 count(*) FILTER(WHERE v.hit) AS n,'Alternative reconstruction of saved class flags.'::text AS detail
 FROM class_recon CROSS JOIN LATERAL(VALUES
 ('pre any-row mismatch',(pre=1) IS DISTINCT FROM pre_any),('post any-row mismatch',(post=1) IS DISTINCT FROM post_any),
 ('pre positive-rate mismatch',(pre=1) IS DISTINCT FROM pre_pos),('post positive-rate mismatch',(post=1) IS DISTINCT FROM post_pos)
 ) v(metric,hit) GROUP BY pop,agent,v.metric
 UNION ALL
 SELECT '03_vaso_source',pop,v.metric,count(*) FILTER(WHERE v.hit),'Diagnostic comparison: exact parsed dose units; no cross-unit normalization and no substitution of infusionrate.'
 FROM comparison CROSS JOIN LATERAL(VALUES
 ('stays',true),('all seven class flags match any-record definition',any_match),
 ('all seven class flags match positive-drugrate definition',pos_match),
 ('dose label differs from explicit same-unit >=20% reconstruction',(existing_vaso_dose_increase_20pct_eicu=1) IS DISTINCT FROM known_increase),
 ('dose label differs from including unknown unit group (diagnostic only)',(existing_vaso_dose_increase_20pct_eicu=1) IS DISTINCT FROM all_increase),
 ('source candidate event differs from recorded treatment OR',treat IS DISTINCT FROM (first_candidate IS NOT NULL)),
 ('source candidate event after ICU discharge',first_candidate>unitdischargeoffset),
 ('source candidate event at/after recorded hospital discharge death',death_within_24h_after_noaf=1 AND first_candidate>=hospitaldischargeoffset)
 ) v(metric,hit) GROUP BY pop,v.metric
),
death_order AS (
 SELECT '04_death_order'::text AS section,pop AS population,
  CASE WHEN NOT coalesce(pos_match,false) OR (existing_vaso_dose_increase_20pct_eicu=1) IS DISTINCT FROM known_increase OR first_candidate IS NULL THEN 'unresolved'
   WHEN first_candidate<hospitaldischargeoffset THEN 'candidate infusion record before hospital-death proxy'
   WHEN first_candidate=hospitaldischargeoffset THEN 'same offset'
   ELSE 'candidate infusion record after hospital-death proxy' END AS metric,
 count(*) AS n,'Ordering of infusion documentation vs hospital-discharge death proxy only.'::text AS detail
 FROM comparison WHERE death_within_24h_after_noaf=1 AND treat GROUP BY pop,metric
),
vitals AS (
 SELECT c.patientunitstayid,c.pop,p.hr_n,p.map_n+a.map_n AS map_n,
 greatest(p.last_map,a.last_map)-least(p.first_map,a.first_map) AS map_span_min
 FROM c
 CROSS JOIN LATERAL (
  SELECT count(*) FILTER(WHERE v.observationoffset<c.noaf_offset AND v.heartrate BETWEEN 20 AND 250) AS hr_n,
   count(*) FILTER(WHERE v.observationoffset>=c.noaf_offset AND v.systemicmean BETWEEN 20 AND 200) AS map_n,
   min(v.observationoffset) FILTER(WHERE v.observationoffset>=c.noaf_offset AND v.systemicmean BETWEEN 20 AND 200) AS first_map,
   max(v.observationoffset) FILTER(WHERE v.observationoffset>=c.noaf_offset AND v.systemicmean BETWEEN 20 AND 200) AS last_map
  FROM public.vitalperiodic v WHERE v.patientunitstayid=c.patientunitstayid
    AND v.observationoffset>=c.noaf_offset-60
    AND v.observationoffset<least(c.noaf_offset+1440,c.unitdischargeoffset,CASE WHEN c.death_within_24h_after_noaf=1 THEN c.hospitaldischargeoffset ELSE c.unitdischargeoffset END)
 ) p
 CROSS JOIN LATERAL (
  SELECT count(*) AS map_n,min(v.observationoffset) AS first_map,max(v.observationoffset) AS last_map
  FROM public.vitalaperiodic v WHERE v.patientunitstayid=c.patientunitstayid AND v.noninvasivemean BETWEEN 20 AND 200
   AND v.observationoffset>=c.noaf_offset
   AND v.observationoffset<least(c.noaf_offset+1440,c.unitdischargeoffset,CASE WHEN c.death_within_24h_after_noaf=1 THEN c.hospitaldischargeoffset ELSE c.unitdischargeoffset END)
 ) a
 WHERE c.pop='included'
),
vital_summary AS (
 SELECT '05_objective_coverage'::text AS section,pop AS population,v.metric,count(*) FILTER(WHERE v.hit) AS n,
 'Coverage only: prior 1h HR and available ICU post-index MAP readings; not sustained hypotension.'::text AS detail
 FROM vitals CROSS JOIN LATERAL(VALUES
 ('near-index HR available',hr_n>=1),('post-index MAP available',map_n>=1),
 ('post-index MAP >=2 readings spanning >=15min',map_n>=2 AND map_span_min>=15)
 ) v(metric,hit) GROUP BY pop,v.metric
)
SELECT * FROM identity_summary UNION ALL SELECT * FROM unit_summary UNION ALL SELECT * FROM compare_summary
UNION ALL SELECT * FROM death_order UNION ALL SELECT * FROM vital_summary
ORDER BY section,population,metric;
-- END Q3_EICU

-- BEGIN Q4_MIMIC_EXPORT: one final analysis extract; save LOCALLY as MIMIC_NOAF_Q4.csv.
-- 893 candidate rows, original 739 modeling stays have complete frozen feature rows.
-- No source identifiers or absolute dates. Excluded candidates have NULL model features.
-- Chronology issues are FLAGGED, not deleted. Post-index fields are OUTCOMES/DESCRIPTIVE ONLY.
-- Repeated documented hypotension: >=2 MAP<65 readings spanning >=15 min in an uninterrupted
-- sequence (gap <=60 min; measured MAP>=65 breaks sequence). Evaluate only if MAP coverage:
-- >=2 readings spanning >=15 min, available observation >=15 min, first/last/between gaps <=120 min.
-- Prefer invasive MAP at same timestamp; average duplicated valid readings. No claim of continuous hypotension.
WITH c AS MATERIALIZED (
 SELECT o.*,row_number() OVER(ORDER BY o.stay_id) AS study_row_id,
 1::bigint AS hospital_cluster,
 CASE WHEN EXISTS(SELECT 1 FROM work_noaf_ami.model_cohort_v1 m WHERE m.stay_id=o.stay_id) THEN 'included' ELSE 'excluded' END AS pop,
 (o.new_vaso_after_noaf_24h=1 OR o.existing_vaso_dose_increase_20pct=1 OR o.additional_vaso_agent_24h=1) AS treat
 FROM work_noaf_ami.noaf_outcome_v3 o
),
rhythm_raw AS (
 SELECT c.stay_id, c.pop, c.deathtime<c.noaf_time AS death_before_index, c.circulatory_treatment_escalation_24h AS y,
  r.n_rows, r.n_af, r.n_afl, r.n_available, r.n_late, r.n_missing_store, r.n_id_mismatch
 FROM c
 CROSS JOIN LATERAL (
  SELECT count(*) AS n_rows,
   count(*) FILTER(WHERE z.af) AS n_af, count(*) FILTER(WHERE z.afl) AS n_afl,
   count(*) FILTER(WHERE (z.af OR z.afl) AND z.storetime<=c.noaf_time) AS n_available,
   count(*) FILTER(WHERE (z.af OR z.afl) AND z.storetime>c.noaf_time) AS n_late,
   count(*) FILTER(WHERE (z.af OR z.afl) AND z.storetime IS NULL) AS n_missing_store,
   count(*) FILTER(WHERE z.subject_id IS DISTINCT FROM c.subject_id OR z.hadm_id IS DISTINCT FROM c.hadm_id) AS n_id_mismatch
  FROM (
   SELECT ce.subject_id,ce.hadm_id,ce.storetime,
    (ce.value ILIKE '%atrial fibrillation%' OR lower(trim(ce.value))='af') AS af,
    (ce.value ILIKE '%atrial flutter%' OR lower(trim(ce.value)) IN ('afl','a flut')) AS afl
   FROM mimiciv_icu.chartevents ce
   WHERE ce.charttime=c.noaf_time AND ce.stay_id=c.stay_id AND ce.itemid=220048
  ) z
 ) r
),
rhythm_group AS (
 SELECT *, CASE WHEN n_af>0 AND n_afl=0 THEN 'AF text only'
 WHEN n_afl>0 AND n_af=0 THEN 'AFL text only'
 WHEN n_af>0 AND n_afl>0 THEN 'both'
 WHEN n_rows=0 THEN 'no exact index source row' ELSE 'other or unclear' END AS rhythm
 FROM rhythm_raw
),
saved AS MATERIALIZED (
 SELECT c.stay_id, c.pop, c.noaf_time, k.agent, k.pre, k.post
 FROM c CROSS JOIN LATERAL (VALUES
  ('dopamine',dopamine_pre6_max,dopamine_post24_max),
  ('epinephrine',epinephrine_pre6_max,epinephrine_post24_max),
  ('norepinephrine',norepinephrine_pre6_max,norepinephrine_post24_max),
  ('phenylephrine',phenylephrine_pre6_max,phenylephrine_post24_max),
  ('vasopressin',vasopressin_pre6_max,vasopressin_post24_max),
  ('dobutamine',dobutamine_pre6_max,dobutamine_post24_max),
  ('milrinone',milrinone_pre6_max,milrinone_post24_max)
 ) k(agent,pre,post)
),
segments AS MATERIALIZED (
 SELECT c.stay_id,c.noaf_time,v.starttime,v.endtime,
  v.dopamine,v.epinephrine,v.norepinephrine,v.phenylephrine,v.vasopressin,v.dobutamine,v.milrinone
 FROM c JOIN mimiciv_derived.vasoactive_agent v ON v.stay_id=c.stay_id
  AND v.starttime<=c.noaf_time+interval '24 hours' AND v.endtime>=c.noaf_time-interval '6 hours'
),
long_source AS MATERIALIZED (
 SELECT 'combined'::text AS src,v.stay_id,v.noaf_time,v.starttime,v.endtime,x.agent,x.rate
 FROM segments v CROSS JOIN LATERAL (VALUES
  ('dopamine',v.dopamine),('epinephrine',v.epinephrine),('norepinephrine',v.norepinephrine),
  ('phenylephrine',v.phenylephrine),('vasopressin',v.vasopressin),('dobutamine',v.dobutamine),('milrinone',v.milrinone)
 ) x(agent,rate)
 WHERE x.rate>0 AND x.rate<'Infinity'::double precision AND v.endtime>v.starttime

),
recon AS (
 SELECT src.src,s.stay_id,s.pop,s.agent,s.pre,s.post,
  coalesce(max(l.rate) FILTER(WHERE l.starttime<s.noaf_time AND l.endtime>s.noaf_time-interval '6 hours'),0) pre_overlap,
  coalesce(max(l.rate) FILTER(WHERE l.starttime<s.noaf_time+interval '24 hours' AND l.endtime>s.noaf_time),0) post_overlap,
  coalesce(max(l.rate) FILTER(WHERE l.starttime>=s.noaf_time-interval '6 hours' AND l.starttime<s.noaf_time),0) pre_start,
  coalesce(max(l.rate) FILTER(WHERE l.starttime>=s.noaf_time AND l.starttime<s.noaf_time+interval '24 hours'),0) post_start,
  coalesce(max(l.rate) FILTER(WHERE l.starttime<=s.noaf_time AND l.endtime>=s.noaf_time-interval '6 hours'),0) pre_closed,
  coalesce(max(l.rate) FILTER(WHERE l.starttime<=s.noaf_time+interval '24 hours' AND l.endtime>=s.noaf_time),0) post_closed,
  min(greatest(l.starttime,s.noaf_time)) FILTER(WHERE l.starttime<s.noaf_time+interval '24 hours' AND l.endtime>s.noaf_time
    AND (coalesce(s.pre,0)=0 OR l.rate>=1.2*s.pre)) AS first_overlap,
  min(l.starttime) FILTER(WHERE l.starttime>=s.noaf_time AND l.starttime<s.noaf_time+interval '24 hours'
    AND (coalesce(s.pre,0)=0 OR l.rate>=1.2*s.pre)) AS first_start
 FROM saved s CROSS JOIN (VALUES ('combined')) src(src)
 LEFT JOIN long_source l ON l.stay_id=s.stay_id AND l.agent=s.agent AND l.src=src.src
 GROUP BY src.src,s.stay_id,s.pop,s.agent,s.pre,s.post
),
matches AS (
 SELECT *,
 (abs(pre_overlap-coalesce(pre,0))<=1e-8*greatest(1,abs(coalesce(pre,0))) AND
  abs(post_overlap-coalesce(post,0))<=1e-8*greatest(1,abs(coalesce(post,0)))) AS match_overlap,
 (abs(pre_start-coalesce(pre,0))<=1e-8*greatest(1,abs(coalesce(pre,0))) AND
  abs(post_start-coalesce(post,0))<=1e-8*greatest(1,abs(coalesce(post,0)))) AS match_start,
 (abs(pre_closed-coalesce(pre,0))<=1e-8*greatest(1,abs(coalesce(pre,0))) AND
  abs(post_closed-coalesce(post,0))<=1e-8*greatest(1,abs(coalesce(post,0)))) AS match_closed
 FROM recon
),
perstay AS (
 SELECT src,stay_id, pop, bool_and(match_overlap) overlap_ok,bool_and(match_start) start_ok,
  bool_and(match_closed) closed_ok,min(first_overlap) first_overlap,min(first_start) first_start
 FROM matches GROUP BY src,stay_id,pop
),
v_raw AS MATERIALIZED (
 SELECT c.stay_id,extract(epoch FROM(v.charttime-c.noaf_time))/60.0 AS t_min,
 CASE WHEN v.heart_rate BETWEEN 20 AND 250 THEN v.heart_rate END AS hr,
 CASE WHEN v.mbp BETWEEN 20 AND 200 THEN v.mbp WHEN v.mbp_ni BETWEEN 20 AND 200 THEN v.mbp_ni END AS map,
 CASE WHEN v.mbp BETWEEN 20 AND 200 THEN 1 ELSE 2 END AS priority
 FROM c CROSS JOIN LATERAL (
   SELECT charttime,heart_rate,mbp,mbp_ni FROM mimiciv_derived.vitalsign v
   WHERE v.stay_id=c.stay_id AND v.charttime>=c.noaf_time-interval '1 hour'
   AND v.charttime<least(c.noaf_time+interval '24 hours',c.outtime,CASE WHEN c.deathtime>=c.noaf_time THEN c.deathtime ELSE c.outtime END)
   OFFSET 0
 ) v WHERE c.pop='included'
),
v_collapsed AS (
 SELECT stay_id,t_min,avg(hr) AS hr,coalesce(avg(map) FILTER(WHERE priority=1),avg(map) FILTER(WHERE priority=2)) AS map
 FROM v_raw GROUP BY stay_id,t_min
),
hr_rank AS (
 SELECT stay_id,t_min,hr,row_number() OVER(PARTITION BY stay_id ORDER BY abs(t_min),t_min) AS rn
 FROM v_collapsed WHERE t_min BETWEEN -15 AND 15 AND hr IS NOT NULL
),
hr_sum AS (
 SELECT stay_id,avg(hr) FILTER(WHERE t_min<0) AS hr_mean_pre1,
 (array_agg(hr ORDER BY t_min DESC) FILTER(WHERE t_min<0 AND hr IS NOT NULL))[1] AS hr_last_pre1,
 max(t_min) FILTER(WHERE t_min<0 AND hr IS NOT NULL) AS hr_last_pre1_offset_min
 FROM v_collapsed GROUP BY stay_id
),
map_lag AS (
 SELECT stay_id,t_min,map,lag(t_min) OVER(PARTITION BY stay_id ORDER BY t_min) AS prior_t,
 lag(map) OVER(PARTITION BY stay_id ORDER BY t_min) AS prior_map
 FROM v_collapsed WHERE t_min>=0 AND map IS NOT NULL
),
map_run AS (
 SELECT *,sum(CASE WHEN map>=65 OR prior_map IS NULL OR prior_map>=65 OR t_min-prior_t>60 THEN 1 ELSE 0 END)
 OVER(PARTITION BY stay_id ORDER BY t_min ROWS UNBOUNDED PRECEDING) AS run_id
 FROM map_lag
),
low_run AS (
 SELECT stay_id,run_id,count(*) AS n_low,max(t_min)-min(t_min) AS span_min
 FROM map_run WHERE map<65 GROUP BY stay_id,run_id
),
low_summary AS (
 SELECT stay_id,max(span_min) AS max_low_run_span_min,
 bool_or(n_low>=2 AND span_min>=15) AS documented_low_run
 FROM low_run GROUP BY stay_id
),
map_summary AS (
 SELECT stay_id,count(*) AS post_map_n,min(t_min) AS first_map_min,max(t_min) AS last_map_min,
 max(t_min-prior_t) AS max_map_gap_min,min(map) AS min_post_map
 FROM map_lag GROUP BY stay_id
),
v_check AS (
 SELECT c.stay_id,h.hr_mean_pre1,h.hr_last_pre1,h.hr_last_pre1_offset_min,
 r.hr AS hr_near_index15,r.t_min AS hr_near_index15_offset_min,
 greatest(0.0,least(1440.0,extract(epoch FROM(c.outtime-c.noaf_time))/60.0,CASE WHEN c.deathtime>=c.noaf_time THEN extract(epoch FROM(c.deathtime-c.noaf_time))/60.0 ELSE 1440.0 END)) AS map_observation_min,coalesce(m.post_map_n,0) AS post_map_n,m.first_map_min,m.last_map_min,m.max_map_gap_min,m.min_post_map,
 coalesce(l.max_low_run_span_min,0) AS max_low_run_span_min,
 coalesce(l.documented_low_run,false)::int AS documented_low_run
 FROM c LEFT JOIN hr_sum h ON h.stay_id=c.stay_id
 LEFT JOIN hr_rank r ON r.stay_id=c.stay_id AND r.rn=1
 LEFT JOIN map_summary m ON m.stay_id=c.stay_id LEFT JOIN low_summary l ON l.stay_id=c.stay_id
 WHERE c.pop='included'
),
v_final AS (
 SELECT *,CASE WHEN map_observation_min>=15 AND post_map_n>=2 AND last_map_min-first_map_min>=15
 AND first_map_min<=120 AND map_observation_min-last_map_min<=120 AND max_map_gap_min<=120 THEN 1 ELSE 0 END AS map_adequate
 FROM v_check
),
sofa_candidates AS (
 SELECT c.stay_id,s.sofa_24hours,extract(epoch FROM (c.noaf_time-s.endtime))/60.0 AS lag_min,
 row_number() OVER(PARTITION BY c.stay_id ORDER BY s.endtime DESC,s.hr DESC) AS rn
 FROM c JOIN mimiciv_derived.sofa s ON s.stay_id=c.stay_id
 AND s.endtime<=c.noaf_time AND s.endtime>c.noaf_time-interval '6 hours'
 WHERE c.pop='included' AND s.sofa_24hours IS NOT NULL
)
SELECT 'MIMIC-IV'::text AS cohort_source,c.study_row_id,c.hospital_cluster,(c.pop='included')::int AS original_included,
 c.circulatory_treatment_escalation_24h AS outcome_escalation_24h,c.treat::int AS outcome_treatment,
 c.new_vaso_after_noaf_24h AS outcome_new,c.existing_vaso_dose_increase_20pct AS outcome_dose,
 c.additional_vaso_agent_24h AS outcome_add,c.death_within_24h_after_noaf AS outcome_death,
 coalesce(c.deathtime<c.noaf_time,false)::int AS chronology_conflict,
 c.hours_from_noaf_to_icu_out AS remaining_icu_h,
 CASE WHEN c.death_within_24h_after_noaf=1 THEN extract(epoch FROM(c.deathtime-c.noaf_time))/3600.0 END AS death_record_h,
 CASE WHEN p.overlap_ok AND c.treat AND p.first_overlap IS NOT NULL THEN extract(epoch FROM(p.first_overlap-c.noaf_time))/3600.0 END AS first_treatment_record_h,
 coalesce(p.overlap_ok,false)::int AS source_treatment_maxima_match,
 r.rhythm AS index_rhythm,(r.n_available>0)::int AS index_rhythm_stored_by_index,
 c.vaso_pre6_any AS original_support_flag,
 -- Model predictors from the archived export; never use any post-index field as a predictor.
 x.age, x.male, x.hours_from_icu_to_noaf, x.hr_mean_pre6, x.hr_max_pre6, x.map_mean_pre6, x.map_min_pre6, x.sbp_mean_pre6, x.sbp_min_pre6, x.rr_mean_pre6, x.spo2_min_pre6, x.shock_index_mean_pre6, x.shock_index_worst_pre6, x.hypotension_map65_pre6, x.hypotension_sbp90_pre6, x.hypoxemia_spo2_90_pre6, x.bicarbonate_min_pre24, x.creatinine_max_pre24, x.bun_max_pre24, x.potassium_max_pre24, x.magnesium_min_pre24, x.wbc_max_pre24, x.hemoglobin_min_pre24, x.platelet_min_pre24, x.vaso_pre6_any, x.vaso_agent_count_pre6,
 d.potassium_min_pre24,d.lactate_max_pre24,d.ph_min_pre24,
 d.possible_stemi_flag,d.possible_nstemi_flag,d.charlson_comorbidity_index,d.congestive_heart_failure,
 z.hr_mean_pre1,z.hr_last_pre1,z.hr_last_pre1_offset_min,z.hr_near_index15,z.hr_near_index15_offset_min,
 z.map_observation_min,z.post_map_n,z.first_map_min,z.last_map_min,z.max_map_gap_min,z.min_post_map,
 z.max_low_run_span_min,z.documented_low_run,z.map_adequate,
 CASE WHEN z.map_adequate=1 THEN z.documented_low_run END AS outcome_repeated_hypotension,
 sc.sofa_24hours AS sofa_preindex,sc.lag_min AS sofa_lag_min,
 (c.hours_from_icu_to_noaf>=24)::int AS index_after_first24h
FROM c
LEFT JOIN work_noaf_ami.export_mimic_core_model x ON x.record_id=c.stay_id::text
LEFT JOIN work_noaf_ami.model_dataset_for_r_v1 d ON d.stay_id=c.stay_id
LEFT JOIN rhythm_group r ON r.stay_id=c.stay_id
LEFT JOIN perstay p ON p.stay_id=c.stay_id AND p.src='combined'
LEFT JOIN v_final z ON z.stay_id=c.stay_id
LEFT JOIN sofa_candidates sc ON sc.stay_id=c.stay_id AND sc.rn=1
ORDER BY c.study_row_id;
-- END Q4_MIMIC_EXPORT

-- BEGIN Q4_EICU_EXPORT: one final analysis extract; save LOCALLY as eICU_NOAF_Q4.csv.
-- 246 candidate rows; 215 original modeling stays. Only frozen model predictors used for primary model.
-- Conservative eICU sensitivity 1: replace original dose label by an explicit SAME dose-unit >=20% rate change,
-- keep original new/addition/death components. Sensitivity 2: positive numeric drugrate for class exposure,
-- explicit same-unit dose increase, no infusionrate substitution or conversion of ml/hr to pharmacologic dose.
-- Both are alternative DOCUMENTED endpoints, not reclassified clinical truth; keep original labels.
-- Repeated documented hypotension and MAP adequate criteria mirror MIMIC Q4.
WITH c AS MATERIALIZED (
 SELECT o.*,row_number() OVER(ORDER BY o.patientunitstayid) AS study_row_id,
 CASE WHEN o.hospitalid IS NOT NULL THEN dense_rank() OVER(ORDER BY o.hospitalid) END AS hospital_cluster,
 CASE WHEN EXISTS(SELECT 1 FROM work_noaf_ami_eicu.model_cohort_dx_v2 m WHERE m.patientunitstayid=o.patientunitstayid) THEN 'included' ELSE 'excluded' END AS pop,
 (o.new_vaso_after_noaf_24h=1 OR o.existing_vaso_dose_increase_20pct_eicu=1 OR o.additional_vaso_agent_24h=1) AS treat
 FROM work_noaf_ami_eicu.noaf_outcome_dx_v2 o
),
raw AS MATERIALIZED (
 SELECT c.patientunitstayid,c.noaf_offset, i.infusionoffset, trim(i.drugname) AS raw_name, lower(trim(i.drugname)) AS name,
 trim(i.drugrate) AS rate_text
 FROM c CROSS JOIN LATERAL (
  SELECT infusionoffset,drugname,drugrate FROM public.infusiondrug i
  WHERE i.patientunitstayid=c.patientunitstayid AND i.infusionoffset>=c.noaf_offset-360 AND i.infusionoffset<=c.noaf_offset+1440
  OFFSET 0
 ) i
),
classified AS MATERIALIZED (
 SELECT *,CASE
  WHEN name LIKE '%volume%' THEN NULL
  WHEN name ~ '(norepinephrine|noradrenaline|levophed|norepi)' THEN 'norepinephrine'
  WHEN name ~ '(epinephrine|adrenaline)' THEN 'epinephrine'
  WHEN name ~ '(phenylephrine|neo[ -]?synephrine)' THEN 'phenylephrine'
  WHEN name LIKE '%vasopressin%' THEN 'vasopressin'
  WHEN name LIKE '%dobutamine%' THEN 'dobutamine'
  WHEN name LIKE '%dopamine%' THEN 'dopamine'
  WHEN name LIKE '%milrinone%' THEN 'milrinone' END AS agent,
  nullif(regexp_replace((regexp_match(name,'[(]([^()]*)[)][[:space:]]*$'))[1],'[[:space:]]+','','g'),'') AS unit_text,
  CASE WHEN rate_text ~ '^[+-]?([0-9]+([.][0-9]*)?|[.][0-9]+)([eE][+-]?[0-9]{1,3})?$' THEN rate_text::numeric END AS rate
 FROM raw
),
drugs AS MATERIALIZED (
 SELECT *,coalesce(unit_text ~ '^(mcg|ug|µg|μg|mg|unit|units|iu|u)/(kg/)?(min|minute|hr|hour|h)$',false) AS explicit_unit
 FROM classified WHERE agent IS NOT NULL
),
class_saved AS (
 SELECT c.patientunitstayid,c.pop,c.noaf_offset,z.agent,z.pre,z.post
 FROM c JOIN work_noaf_ami_eicu.vaso_window_dx w USING(patientunitstayid)
 CROSS JOIN LATERAL(VALUES
 ('dopamine',w.dopamine_pre6,w.dopamine_post24),('epinephrine',w.epinephrine_pre6,w.epinephrine_post24),
 ('norepinephrine',w.norepinephrine_pre6,w.norepinephrine_post24),('phenylephrine',w.phenylephrine_pre6,w.phenylephrine_post24),
 ('vasopressin',w.vasopressin_pre6,w.vasopressin_post24),('dobutamine',w.dobutamine_pre6,w.dobutamine_post24),
 ('milrinone',w.milrinone_pre6,w.milrinone_post24)
 ) z(agent,pre,post)
),
class_recon AS (
 SELECT s.patientunitstayid,s.pop,s.agent,s.pre,s.post,
 count(*) FILTER(WHERE d.infusionoffset<s.noaf_offset)>0 AS pre_any,
 count(*) FILTER(WHERE d.infusionoffset>=s.noaf_offset AND d.infusionoffset<s.noaf_offset+1440)>0 AS post_any,
 count(*) FILTER(WHERE d.infusionoffset<s.noaf_offset AND d.rate>0)>0 AS pre_pos,
 count(*) FILTER(WHERE d.infusionoffset>=s.noaf_offset AND d.infusionoffset<s.noaf_offset+1440 AND d.rate>0)>0 AS post_pos,
 min(d.infusionoffset) FILTER(WHERE d.infusionoffset>=s.noaf_offset AND d.infusionoffset<s.noaf_offset+1440 AND d.rate>0 AND s.pre=0) AS first_new_candidate
 FROM class_saved s LEFT JOIN drugs d ON d.patientunitstayid=s.patientunitstayid AND d.agent=s.agent
 GROUP BY s.patientunitstayid,s.pop,s.agent,s.pre,s.post
),
dose_per_unit AS (
 SELECT patientunitstayid,agent,unit_text,explicit_unit,
 max(rate) FILTER(WHERE infusionoffset<noaf_offset AND rate>0) AS pre_max,
 max(rate) FILTER(WHERE infusionoffset>=noaf_offset AND infusionoffset<noaf_offset+1440 AND rate>0) AS post_max
 FROM drugs GROUP BY patientunitstayid,agent,unit_text,explicit_unit
),
dose_per_stay AS (
 SELECT u.patientunitstayid,
 bool_or(coalesce(u.pre_max>0 AND u.post_max>=1.2*u.pre_max AND u.explicit_unit,false)) AS known_unit_increase,
 bool_or(coalesce(u.pre_max>0 AND u.post_max>=1.2*u.pre_max,false)) AS all_unit_increase
 FROM dose_per_unit u GROUP BY u.patientunitstayid
),
dose_first AS (
 SELECT u.patientunitstayid,min(d.infusionoffset) AS first_dose_candidate
 FROM dose_per_unit u JOIN drugs d ON d.patientunitstayid=u.patientunitstayid AND d.agent=u.agent AND d.unit_text IS NOT DISTINCT FROM u.unit_text
 WHERE u.explicit_unit AND u.pre_max>0 AND d.rate>=1.2*u.pre_max
 AND d.infusionoffset>=d.noaf_offset AND d.infusionoffset<d.noaf_offset+1440
 GROUP BY u.patientunitstayid
),
perstay AS (
 SELECT patientunitstayid,pop,
 bool_and((pre=1)=pre_any AND (post=1)=post_any) AS any_match,
 bool_and((pre=1)=pre_pos AND (post=1)=post_pos) AS pos_match,
 min(first_new_candidate) AS first_new_candidate,
 count(*) FILTER(WHERE pre_pos) AS strict_pre_count,
 count(*) FILTER(WHERE post_pos) AS strict_post_count,
 bool_or(NOT pre_pos AND post_pos) AS strict_new_class
 FROM class_recon GROUP BY patientunitstayid,pop
),
comparison AS (
 SELECT c.*,p.any_match,p.pos_match,p.strict_pre_count,p.strict_post_count,p.strict_new_class,
 coalesce(s.known_unit_increase,false) AS known_increase,coalesce(s.all_unit_increase,false) AS all_increase,
 least(p.first_new_candidate,d.first_dose_candidate) AS first_candidate
 FROM c LEFT JOIN perstay p USING(patientunitstayid) LEFT JOIN dose_per_stay s USING(patientunitstayid)
 LEFT JOIN dose_first d USING(patientunitstayid)
),
v_raw AS MATERIALIZED (
 SELECT c.patientunitstayid,(v.observationoffset-c.noaf_offset)::numeric AS t_min,
 CASE WHEN v.heartrate BETWEEN 20 AND 250 THEN v.heartrate::double precision END AS hr,
 CASE WHEN v.systemicmean BETWEEN 20 AND 200 THEN v.systemicmean::double precision END AS map,1 AS priority
 FROM c CROSS JOIN LATERAL (
   SELECT observationoffset,heartrate,systemicmean FROM public.vitalperiodic v
   WHERE v.patientunitstayid=c.patientunitstayid AND v.observationoffset>=c.noaf_offset-60
   AND v.observationoffset<least(c.noaf_offset+1440,c.unitdischargeoffset,CASE WHEN c.death_within_24h_after_noaf=1 THEN c.hospitaldischargeoffset ELSE c.unitdischargeoffset END)
   OFFSET 0
 ) v WHERE c.pop='included'
 UNION ALL
 SELECT c.patientunitstayid,(v.observationoffset-c.noaf_offset)::numeric,NULL::double precision,
 v.noninvasivemean::double precision,2
 FROM c CROSS JOIN LATERAL (
   SELECT observationoffset,noninvasivemean FROM public.vitalaperiodic v
   WHERE v.patientunitstayid=c.patientunitstayid AND v.observationoffset>=c.noaf_offset
    AND v.observationoffset<least(c.noaf_offset+1440,c.unitdischargeoffset,CASE WHEN c.death_within_24h_after_noaf=1 THEN c.hospitaldischargeoffset ELSE c.unitdischargeoffset END)
    AND v.noninvasivemean BETWEEN 20 AND 200
   OFFSET 0
 ) v WHERE c.pop='included'
),
v_collapsed AS (
 SELECT patientunitstayid,t_min,avg(hr) AS hr,coalesce(avg(map) FILTER(WHERE priority=1),avg(map) FILTER(WHERE priority=2)) AS map
 FROM v_raw GROUP BY patientunitstayid,t_min
),
hr_rank AS (
 SELECT patientunitstayid,t_min,hr,row_number() OVER(PARTITION BY patientunitstayid ORDER BY abs(t_min),t_min) AS rn
 FROM v_collapsed WHERE t_min BETWEEN -15 AND 15 AND hr IS NOT NULL
),
hr_sum AS (
 SELECT patientunitstayid,avg(hr) FILTER(WHERE t_min<0) AS hr_mean_pre1,
 (array_agg(hr ORDER BY t_min DESC) FILTER(WHERE t_min<0 AND hr IS NOT NULL))[1] AS hr_last_pre1,
 max(t_min) FILTER(WHERE t_min<0 AND hr IS NOT NULL) AS hr_last_pre1_offset_min
 FROM v_collapsed GROUP BY patientunitstayid
),
map_lag AS (
 SELECT patientunitstayid,t_min,map,lag(t_min) OVER(PARTITION BY patientunitstayid ORDER BY t_min) AS prior_t,
 lag(map) OVER(PARTITION BY patientunitstayid ORDER BY t_min) AS prior_map
 FROM v_collapsed WHERE t_min>=0 AND map IS NOT NULL
),
map_run AS (
 SELECT *,sum(CASE WHEN map>=65 OR prior_map IS NULL OR prior_map>=65 OR t_min-prior_t>60 THEN 1 ELSE 0 END)
 OVER(PARTITION BY patientunitstayid ORDER BY t_min ROWS UNBOUNDED PRECEDING) AS run_id
 FROM map_lag
),
low_run AS (
 SELECT patientunitstayid,run_id,count(*) AS n_low,max(t_min)-min(t_min) AS span_min
 FROM map_run WHERE map<65 GROUP BY patientunitstayid,run_id
),
low_summary AS (
 SELECT patientunitstayid,max(span_min) AS max_low_run_span_min,
 bool_or(n_low>=2 AND span_min>=15) AS documented_low_run
 FROM low_run GROUP BY patientunitstayid
),
map_summary AS (
 SELECT patientunitstayid,count(*) AS post_map_n,min(t_min) AS first_map_min,max(t_min) AS last_map_min,
 max(t_min-prior_t) AS max_map_gap_min,min(map) AS min_post_map
 FROM map_lag GROUP BY patientunitstayid
),
v_check AS (
 SELECT c.patientunitstayid,h.hr_mean_pre1,h.hr_last_pre1,h.hr_last_pre1_offset_min,
 r.hr AS hr_near_index15,r.t_min AS hr_near_index15_offset_min,
 greatest(0.0,least(1440.0,(c.unitdischargeoffset-c.noaf_offset)::numeric,CASE WHEN c.death_within_24h_after_noaf=1 THEN (c.hospitaldischargeoffset-c.noaf_offset)::numeric ELSE 1440.0 END)) AS map_observation_min,coalesce(m.post_map_n,0) AS post_map_n,m.first_map_min,m.last_map_min,m.max_map_gap_min,m.min_post_map,
 coalesce(l.max_low_run_span_min,0) AS max_low_run_span_min,
 coalesce(l.documented_low_run,false)::int AS documented_low_run
 FROM c LEFT JOIN hr_sum h ON h.patientunitstayid=c.patientunitstayid
 LEFT JOIN hr_rank r ON r.patientunitstayid=c.patientunitstayid AND r.rn=1
 LEFT JOIN map_summary m ON m.patientunitstayid=c.patientunitstayid LEFT JOIN low_summary l ON l.patientunitstayid=c.patientunitstayid
 WHERE c.pop='included'
),
v_final AS (
 SELECT *,CASE WHEN map_observation_min>=15 AND post_map_n>=2 AND last_map_min-first_map_min>=15
 AND first_map_min<=120 AND map_observation_min-last_map_min<=120 AND max_map_gap_min<=120 THEN 1 ELSE 0 END AS map_adequate
 FROM v_check
),
idx_rhythm AS (
 SELECT c.patientunitstayid,
  CASE WHEN coalesce(bool_or(a.diagnosisstring ILIKE '%atrial fibrillation%'),false)
       AND coalesce(bool_or(a.diagnosisstring ILIKE '%atrial flutter%'),false) THEN 'both'
       WHEN coalesce(bool_or(a.diagnosisstring ILIKE '%atrial fibrillation%'),false) THEN 'AF text only'
       WHEN coalesce(bool_or(a.diagnosisstring ILIKE '%atrial flutter%'),false) THEN 'AFL text only'
       ELSE 'other or unclear' END AS index_rhythm
 FROM c LEFT JOIN work_noaf_ami_eicu.af_dx_events a ON a.patientunitstayid=c.patientunitstayid AND a.af_offset=c.noaf_offset
 GROUP BY c.patientunitstayid
),
apache AS (
 SELECT c.patientunitstayid,
  CASE WHEN min(a.apachescore) FILTER(WHERE lower(trim(a.apacheversion))='iv' AND a.apachescore>=0)
         =max(a.apachescore) FILTER(WHERE lower(trim(a.apacheversion))='iv' AND a.apachescore>=0)
       THEN max(a.apachescore) FILTER(WHERE lower(trim(a.apacheversion))='iv' AND a.apachescore>=0) END AS apache_iv,
  CASE WHEN min(a.apachescore) FILTER(WHERE lower(trim(a.apacheversion))='iva' AND a.apachescore>=0)
         =max(a.apachescore) FILTER(WHERE lower(trim(a.apacheversion))='iva' AND a.apachescore>=0)
       THEN max(a.apachescore) FILTER(WHERE lower(trim(a.apacheversion))='iva' AND a.apachescore>=0) END AS apache_iva
 FROM c LEFT JOIN public.apachepatientresult a USING(patientunitstayid) WHERE c.pop='included'
 GROUP BY c.patientunitstayid
),
ef AS (
 SELECT c.patientunitstayid,
 CASE WHEN min(a.ejectfx)=max(a.ejectfx) THEN max(a.ejectfx) END AS apache_ejectfx_raw
 FROM c LEFT JOIN public.apachepredvar a USING(patientunitstayid) WHERE c.pop='included'
 GROUP BY c.patientunitstayid
),
lab_raw AS MATERIALIZED (
 SELECT c.patientunitstayid,c.noaf_offset,l.labid,l.labresultoffset,l.labresultrevisedoffset,l.labresult,
  CASE WHEN lower(trim(l.labname)) IN ('bicarbonate','hco3','bicarb') THEN 'bicarb'
       WHEN lower(trim(l.labname)) IN ('wbc x 1000','wbc') THEN 'wbc'
       WHEN lower(trim(l.labname)) IN ('platelets x 1000','platelets','platelet count') THEN 'plt'
       WHEN lower(trim(l.labname))='lactate' AND (lower(coalesce(l.labmeasurenamesystem,'')) LIKE '%mmol%' OR lower(coalesce(l.labmeasurenameinterface,'')) LIKE '%mmol%') THEN 'lactate' END AS labclass
 FROM c CROSS JOIN LATERAL (
  SELECT labid,labresultoffset,labresultrevisedoffset,labresult,labname,labmeasurenamesystem,labmeasurenameinterface FROM public.lab l
  WHERE l.patientunitstayid=c.patientunitstayid AND l.labresultoffset>=c.noaf_offset-1440
   AND l.labresultoffset<least(c.noaf_offset+360,c.unitdischargeoffset,CASE WHEN c.death_within_24h_after_noaf=1 THEN c.hospitaldischargeoffset ELSE c.unitdischargeoffset END)
   AND l.labresult>0
  OFFSET 0
 ) l WHERE c.pop='included'
),
lab_sum AS (
 SELECT patientunitstayid,
 min(labresult) FILTER(WHERE labclass='bicarb' AND labresultoffset<noaf_offset) AS src_bicarb,
 max(labresult) FILTER(WHERE labclass='wbc' AND labresultoffset<noaf_offset) AS src_wbc,
 min(labresult) FILTER(WHERE labclass='plt' AND labresultoffset<noaf_offset) AS src_plt,
 min(labresult) FILTER(WHERE labclass='bicarb' AND labresultoffset<noaf_offset AND labresultrevisedoffset<noaf_offset) AS conservative_bicarb,
 max(labresult) FILTER(WHERE labclass='wbc' AND labresultoffset<noaf_offset AND labresultrevisedoffset<noaf_offset) AS conservative_wbc,
 min(labresult) FILTER(WHERE labclass='plt' AND labresultoffset<noaf_offset AND labresultrevisedoffset<noaf_offset) AS conservative_plt,
 count(*) FILTER(WHERE labclass IN ('bicarb','wbc','plt') AND labresultoffset<noaf_offset) AS src_lab_n,
 count(*) FILTER(WHERE labclass IN ('bicarb','wbc','plt') AND labresultoffset<noaf_offset AND labresultrevisedoffset>=noaf_offset) AS lab_late_revision_n,
 count(*) FILTER(WHERE labclass IN ('bicarb','wbc','plt') AND labresultoffset<noaf_offset AND labresultrevisedoffset IS NULL) AS lab_unknown_revision_n,
 (array_agg(labresult ORDER BY labresultoffset DESC,labid DESC) FILTER(WHERE labclass='lactate' AND labresultoffset>=noaf_offset-360 AND labresultoffset<noaf_offset))[1] AS lactate_last_pre6,
 (array_agg(labresult ORDER BY labresultoffset,labid) FILTER(WHERE labclass='lactate' AND labresultoffset>=noaf_offset AND labresultoffset<noaf_offset+360))[1] AS lactate_first_post6
 FROM lab_raw GROUP BY patientunitstayid
)
SELECT 'eICU'::text AS cohort_source,c.study_row_id,c.hospital_cluster,(c.pop='included')::int AS original_included,
 c.circulatory_treatment_escalation_24h_v2 AS outcome_escalation_24h,c.treat::int AS outcome_treatment,
 c.new_vaso_after_noaf_24h AS outcome_new,c.existing_vaso_dose_increase_20pct_eicu AS outcome_dose,c.additional_vaso_agent_24h AS outcome_add,
 c.death_within_24h_after_noaf AS outcome_death,
 coalesce(c.hospitaldischargeoffset<c.unitdischargeoffset,false)::int AS chronology_conflict,
 c.hours_from_noaf_to_icu_out AS remaining_icu_h,
 CASE WHEN c.death_within_24h_after_noaf=1 THEN (c.hospitaldischargeoffset-c.noaf_offset)/60.0 END AS death_record_h,
 CASE WHEN coalesce(c.pos_match,false) AND c.treat AND (c.existing_vaso_dose_increase_20pct_eicu=1)=c.known_increase
 THEN (c.first_candidate-c.noaf_offset)/60.0 END AS first_treatment_record_h,
 c.known_increase::int AS strict_dose,
 (c.new_vaso_after_noaf_24h=1 OR c.additional_vaso_agent_24h=1 OR c.known_increase)::int AS strict_dose_treatment,
 (c.new_vaso_after_noaf_24h=1 OR c.additional_vaso_agent_24h=1 OR c.known_increase OR c.death_within_24h_after_noaf=1)::int AS strict_dose_composite,
 c.strict_pre_count AS strict_pre_agent_count,c.strict_post_count AS strict_post_agent_count,
 CASE WHEN c.strict_pre_count IS NOT NULL THEN (c.strict_pre_count=0 AND c.strict_post_count>0)::int END AS strict_positive_new,
 CASE WHEN c.strict_pre_count IS NOT NULL THEN (c.strict_pre_count>0 AND c.strict_new_class)::int END AS strict_positive_add,
 CASE WHEN c.strict_pre_count IS NOT NULL THEN ((c.strict_pre_count=0 AND c.strict_post_count>0) OR (c.strict_pre_count>0 AND c.strict_new_class) OR c.known_increase)::int END AS strict_positive_treatment,
 CASE WHEN c.strict_pre_count IS NOT NULL THEN ((c.strict_pre_count=0 AND c.strict_post_count>0) OR (c.strict_pre_count>0 AND c.strict_new_class) OR c.known_increase OR c.death_within_24h_after_noaf=1)::int END AS strict_positive_composite,
 r.index_rhythm,c.vaso_pre6_any AS original_support_flag,
 x.age, x.male, x.hours_from_icu_to_noaf, x.hr_mean_pre6, x.hr_max_pre6, x.map_mean_pre6, x.map_min_pre6, x.sbp_mean_pre6, x.sbp_min_pre6, x.rr_mean_pre6, x.spo2_min_pre6, x.shock_index_mean_pre6, x.shock_index_worst_pre6, x.hypotension_map65_pre6, x.hypotension_sbp90_pre6, x.hypoxemia_spo2_90_pre6, x.bicarbonate_min_pre24, x.creatinine_max_pre24, x.bun_max_pre24, x.potassium_max_pre24, x.magnesium_min_pre24, x.wbc_max_pre24, x.hemoglobin_min_pre24, x.platelet_min_pre24, x.vaso_pre6_any, x.vaso_agent_count_pre6,d.potassium_min_pre24,d.lactate_max_pre24,d.ph_min_pre24,
 z.hr_mean_pre1,z.hr_last_pre1,z.hr_last_pre1_offset_min,z.hr_near_index15,z.hr_near_index15_offset_min,
 z.map_observation_min,z.post_map_n,z.first_map_min,z.last_map_min,z.max_map_gap_min,z.min_post_map,z.max_low_run_span_min,z.documented_low_run,z.map_adequate,
 CASE WHEN z.map_adequate=1 THEN z.documented_low_run END AS outcome_repeated_hypotension,
 a.apache_iv,a.apache_iva,f.apache_ejectfx_raw,(c.hours_from_icu_to_noaf>=24)::int AS index_after_first24h,
 l.src_bicarb,l.src_wbc,l.src_plt,l.conservative_bicarb,l.conservative_wbc,l.conservative_plt,
 coalesce(l.src_lab_n,0) AS src_lab_n,coalesce(l.lab_late_revision_n,0) AS lab_late_revision_n,coalesce(l.lab_unknown_revision_n,0) AS lab_unknown_revision_n,
 l.lactate_last_pre6,l.lactate_first_post6
FROM comparison c
LEFT JOIN work_noaf_ami_eicu.export_eicu_core_model x ON x.record_id=c.patientunitstayid::text
LEFT JOIN work_noaf_ami_eicu.model_dataset_dx_v2 d ON d.patientunitstayid=c.patientunitstayid
LEFT JOIN idx_rhythm r ON r.patientunitstayid=c.patientunitstayid LEFT JOIN v_final z ON z.patientunitstayid=c.patientunitstayid
LEFT JOIN apache a ON a.patientunitstayid=c.patientunitstayid LEFT JOIN ef f ON f.patientunitstayid=c.patientunitstayid LEFT JOIN lab_sum l ON l.patientunitstayid=c.patientunitstayid
ORDER BY c.study_row_id;
-- END Q4_EICU_EXPORT

-- BEGIN Q4_MIMIC_LAB: targeted timestamp-availability sensitivity; save LOCALLY as MIMIC_NOAF_Q4_LAB.csv.
-- 739 included stays; same surrogate ID as Q4_MIMIC_EXPORT. No source identifiers or dates.
-- Indexed charttime range per stay; clinical source item IDs from MIT-LCP concepts.
-- This is a transparent alternative reconstruction; compare raw extrema with frozen values before interpreting
-- the effect of excluding labs stored after the index. Storetime is a documentation proxy.
WITH c AS MATERIALIZED (
 SELECT o.*,row_number() OVER(ORDER BY o.stay_id) AS study_row_id,
 1::bigint AS hospital_cluster,
 CASE WHEN EXISTS(SELECT 1 FROM work_noaf_ami.model_cohort_v1 m WHERE m.stay_id=o.stay_id) THEN 'included' ELSE 'excluded' END AS pop,
 (o.new_vaso_after_noaf_24h=1 OR o.existing_vaso_dose_increase_20pct=1 OR o.additional_vaso_agent_24h=1) AS treat
 FROM work_noaf_ami.noaf_outcome_v3 o
),
lr AS MATERIALIZED (
 SELECT c.study_row_id,c.noaf_time,l.labevent_id,l.charttime,l.storetime,l.valuenum,l.itemid
 FROM c CROSS JOIN LATERAL (
  SELECT labevent_id,charttime,storetime,valuenum,itemid,valueuom
  FROM mimiciv_hosp.labevents l
  WHERE l.charttime>=c.noaf_time-interval '24 hours'
   AND l.charttime<least(c.noaf_time+interval '6 hours',c.outtime,CASE WHEN c.deathtime>=c.noaf_time THEN c.deathtime ELSE c.outtime END)
   AND l.subject_id=c.subject_id AND l.hadm_id=c.hadm_id
   AND l.itemid IN (50882,51300,51301,51265,50813) AND l.valuenum>0
   AND (l.itemid<>50813 OR lower(coalesce(l.valueuom,'')) LIKE '%mmol%')
  OFFSET 0
 ) l WHERE c.pop='included'
),
ag AS (
 SELECT study_row_id,
 min(valuenum) FILTER(WHERE itemid=50882 AND charttime<noaf_time) AS src_bicarb,
 max(valuenum) FILTER(WHERE itemid IN (51300,51301) AND charttime<noaf_time) AS src_wbc,
 min(valuenum) FILTER(WHERE itemid=51265 AND charttime<noaf_time) AS src_plt,
 min(valuenum) FILTER(WHERE itemid=50882 AND charttime<noaf_time AND storetime<noaf_time) AS conservative_bicarb,
 max(valuenum) FILTER(WHERE itemid IN (51300,51301) AND charttime<noaf_time AND storetime<noaf_time) AS conservative_wbc,
 min(valuenum) FILTER(WHERE itemid=51265 AND charttime<noaf_time AND storetime<noaf_time) AS conservative_plt,
 count(*) FILTER(WHERE itemid IN (50882,51300,51301,51265) AND charttime<noaf_time) AS src_lab_n,
 count(*) FILTER(WHERE itemid IN (50882,51300,51301,51265) AND charttime<noaf_time AND storetime>=noaf_time) AS lab_late_store_n,
 count(*) FILTER(WHERE itemid IN (50882,51300,51301,51265) AND charttime<noaf_time AND storetime IS NULL) AS lab_unknown_store_n,
 (array_agg(valuenum ORDER BY charttime DESC,labevent_id DESC) FILTER(WHERE itemid=50813 AND charttime>=noaf_time-interval '6 hours' AND charttime<noaf_time))[1] AS lactate_last_pre6,
 (array_agg(valuenum ORDER BY charttime,labevent_id) FILTER(WHERE itemid=50813 AND charttime>=noaf_time AND charttime<noaf_time+interval '6 hours'))[1] AS lactate_first_post6
 FROM lr GROUP BY study_row_id
)
SELECT c.study_row_id,a.src_bicarb,a.src_wbc,a.src_plt,a.conservative_bicarb,a.conservative_wbc,a.conservative_plt,
 coalesce(a.src_lab_n,0) AS src_lab_n,coalesce(a.lab_late_store_n,0) AS lab_late_store_n,coalesce(a.lab_unknown_store_n,0) AS lab_unknown_store_n,
 a.lactate_last_pre6,a.lactate_first_post6
FROM c LEFT JOIN ag a USING(study_row_id) WHERE c.pop='included' ORDER BY c.study_row_id;
-- END Q4_MIMIC_LAB


-- BEGIN Q5_MIMIC_SOURCES: instant metadata check (no export).
SELECT t AS source_table,to_regclass(t) IS NOT NULL AS available
FROM unnest(ARRAY['mimiciv_hosp.emar','mimiciv_icu.inputevents','mimiciv_icu.procedureevents',
 'mimiciv_icu.d_items','mimiciv_hosp.labevents','mimiciv_hosp.d_labitems',
 'mimiciv_hosp.diagnoses_icd','mimiciv_hosp.procedures_icd']) AS x(t);
-- END Q5_MIMIC_SOURCES

-- BEGIN Q5_MIMIC_CLINICAL: final focused clinical characterization. Export locally as MIMIC_NOAF_Q5.csv.
-- Corrected included cohort 738; study_row_id same as Q4. No source IDs/absolute dates.
-- Systemic-agent name list (route not adjudicated; timolol excluded).
-- eMAR explicit Administered + positive ICU input records, recorded starts within 24h before/after index.
-- Presence only; no documented administration != no treatment. Post-index observations descriptive.
-- K/Mg explicit units, storetime < index; pre-index max troponin I/T separate (ng/mL).
-- ICU procedure label evidence is not necessarily exact time of procedure or complete MCS ascertainment.
WITH a AS MATERIALIZED (
 SELECT o.*,row_number() OVER(ORDER BY o.stay_id) AS study_row_id
 FROM work_noaf_ami.noaf_outcome_v3 o
), c AS MATERIALIZED (
 SELECT a.*,least(a.noaf_time+interval '24 hours',a.outtime,
        CASE WHEN a.deathtime>=a.noaf_time THEN a.deathtime ELSE a.outtime END) AS endtime
 FROM a JOIN work_noaf_ami.model_cohort_v1 m USING(stay_id)
 WHERE NOT coalesce(a.deathtime<a.noaf_time,false)
),
emar AS MATERIALIZED (
 SELECT c.study_row_id,extract(epoch FROM(e.charttime-c.noaf_time))/3600.0 AS h,
 lower(coalesce(e.medication,'')) AS name,
 lower(trim(coalesce(e.event_txt,'')))='administered' AS valid
 FROM c CROSS JOIN LATERAL (
 SELECT charttime,medication,event_txt FROM mimiciv_hosp.emar e
 WHERE e.charttime>=greatest(c.admittime,c.noaf_time-interval '24 hours')
   AND e.charttime<c.endtime AND e.subject_id=c.subject_id AND e.hadm_id=c.hadm_id
 OFFSET 0
 ) e
),
input AS MATERIALIZED (
 SELECT c.study_row_id,extract(epoch FROM(i.starttime-c.noaf_time))/3600.0 AS h,
 lower(coalesce(d.label,'')) AS name,
 (coalesce(i.amount,0)>0 OR coalesce(i.rate,0)>0)
 AND lower(coalesce(i.statusdescription,'')) NOT IN ('rewritten','cancelled','canceled') AS valid
 FROM c CROSS JOIN LATERAL (
 SELECT starttime,itemid,amount,rate,statusdescription FROM mimiciv_icu.inputevents i
 WHERE i.starttime>=greatest(c.intime,c.noaf_time-interval '24 hours')
   AND i.starttime<c.endtime AND i.stay_id=c.stay_id
 OFFSET 0
 ) i JOIN mimiciv_icu.d_items d ON d.itemid=i.itemid
),
drug AS MATERIALIZED (
 SELECT * FROM emar UNION ALL SELECT * FROM input
),
rx AS (
 SELECT study_row_id,count(*) FILTER(WHERE h<0)::int AS rx_any_record_pre_n,
 count(*) FILTER(WHERE h>=0)::int AS rx_any_record_post_n,
 count(*) FILTER(WHERE valid AND h<0)::int AS rx_confirmed_pre_n,
 count(*) FILTER(WHERE valid AND h>=0)::int AS rx_confirmed_post_n,
 count(*) FILTER(WHERE name ~ '(metoprolol|lopressor|toprol|esmolol|brevibloc|atenolol|tenormin|bisoprolol|zebeta|carvedilol|coreg|propranolol|inderal|labetalol|trandate|nadolol|corgard|nebivolol|bystolic|sotalol|betapace|acebutolol|pindolol)' AND valid AND h<0)::int AS beta_pre24_n,
 count(*) FILTER(WHERE name ~ '(metoprolol|lopressor|toprol|esmolol|brevibloc|atenolol|tenormin|bisoprolol|zebeta|carvedilol|coreg|propranolol|inderal|labetalol|trandate|nadolol|corgard|nebivolol|bystolic|sotalol|betapace|acebutolol|pindolol)' AND valid AND h>=0)::int AS beta_post24_n,
 min(h) FILTER(WHERE name ~ '(metoprolol|lopressor|toprol|esmolol|brevibloc|atenolol|tenormin|bisoprolol|zebeta|carvedilol|coreg|propranolol|inderal|labetalol|trandate|nadolol|corgard|nebivolol|bystolic|sotalol|betapace|acebutolol|pindolol)' AND valid AND h>=0) AS beta_first_post_h,
 count(*) FILTER(WHERE name ~ '(amiodarone|cordarone|pacerone)' AND valid AND h<0)::int AS amio_pre24_n,
 count(*) FILTER(WHERE name ~ '(amiodarone|cordarone|pacerone)' AND valid AND h>=0)::int AS amio_post24_n,
 min(h) FILTER(WHERE name ~ '(amiodarone|cordarone|pacerone)' AND valid AND h>=0) AS amio_first_post_h,
 count(*) FILTER(WHERE name ~ '(digoxin|lanoxin)' AND valid AND h<0)::int AS digoxin_pre24_n,
 count(*) FILTER(WHERE name ~ '(digoxin|lanoxin)' AND valid AND h>=0)::int AS digoxin_post24_n,
 min(h) FILTER(WHERE name ~ '(digoxin|lanoxin)' AND valid AND h>=0) AS digoxin_first_post_h,
 count(*) FILTER(WHERE name ~ '(diltiazem|cardizem|cartia|tiazac|verapamil|calan|isoptin)' AND valid AND h<0)::int AS nondhp_pre24_n,
 count(*) FILTER(WHERE name ~ '(diltiazem|cardizem|cartia|tiazac|verapamil|calan|isoptin)' AND valid AND h>=0)::int AS nondhp_post24_n,
 min(h) FILTER(WHERE name ~ '(diltiazem|cardizem|cartia|tiazac|verapamil|calan|isoptin)' AND valid AND h>=0) AS nondhp_first_post_h,
 count(*) FILTER(WHERE name ~ '(sotalol|betapace)' AND valid AND h<0)::int AS sotalol_pre24_n,
 count(*) FILTER(WHERE name ~ '(sotalol|betapace)' AND valid AND h>=0)::int AS sotalol_post24_n,
 min(h) FILTER(WHERE name ~ '(sotalol|betapace)' AND valid AND h>=0) AS sotalol_first_post_h
 FROM drug GROUP BY study_row_id
),
pr AS MATERIALIZED (
 SELECT c.study_row_id,extract(epoch FROM(p.starttime-c.noaf_time))/3600.0 AS h,
 lower(coalesce(d.label,'')) AS name,p.starttime<c.noaf_time AND p.endtime>c.noaf_time AS ongoing_at_index
 FROM c CROSS JOIN LATERAL (
 SELECT starttime,endtime,itemid,statusdescription FROM mimiciv_icu.procedureevents p
 WHERE p.starttime>=c.intime AND p.starttime<c.endtime AND p.stay_id=c.stay_id
   AND lower(coalesce(p.statusdescription,'')) NOT IN ('rewritten','cancelled','canceled')
 OFFSET 0
 ) p JOIN mimiciv_icu.d_items d ON d.itemid=p.itemid
),
ps AS (
 SELECT study_row_id,count(*)::int AS procedure_any_n,
 count(*) FILTER(WHERE name ~ '(intra[ -]?aortic balloon|\miabp\M|impella|extracorporeal membrane oxygenation|\mecmo\M|ventricular assist device|\mvad\M)' AND h<0)::int AS mcs_pre_n,
 count(*) FILTER(WHERE name ~ '(intra[ -]?aortic balloon|\miabp\M|impella|extracorporeal membrane oxygenation|\mecmo\M|ventricular assist device|\mvad\M)' AND h>=0)::int AS mcs_post_n,
 count(*) FILTER(WHERE name ~ '(cardioversion|cardio[ -]version)' AND h<0)::int AS cardioversion_pre_n,
 count(*) FILTER(WHERE name ~ '(cardioversion|cardio[ -]version)' AND h>=0)::int AS cardioversion_post_n,
 count(*) FILTER(WHERE name ~ '(percutaneous coronary intervention|coronary angioplasty|\mpci\M|\mptca\M|coronary stent)' AND h<0)::int AS pci_pre_n,
 count(*) FILTER(WHERE name ~ '(percutaneous coronary intervention|coronary angioplasty|\mpci\M|\mptca\M|coronary stent)' AND h>=0)::int AS pci_post_n,
 count(*) FILTER(WHERE name ~ '(coronary artery bypass|\mcabg\M)' AND h<0)::int AS cabg_pre_n,
 count(*) FILTER(WHERE name ~ '(coronary artery bypass|\mcabg\M)' AND h>=0)::int AS cabg_post_n,
 count(*) FILTER(WHERE name ~ '(echocardiogra|\mtee\M|\mtte\M)' AND h<0)::int AS echo_pre_n,
 count(*) FILTER(WHERE name ~ '(echocardiogra|\mtee\M|\mtte\M)' AND h>=0)::int AS echo_post_n,
 count(*) FILTER(WHERE name ~ '(intra[ -]?aortic balloon|\miabp\M|impella|extracorporeal membrane oxygenation|\mecmo\M|ventricular assist device|\mvad\M)' AND ongoing_at_index)::int AS mcs_interval_at_index_n
 FROM pr GROUP BY study_row_id
),
lab0 AS MATERIALIZED (
 SELECT c.study_row_id,l.valuenum AS val,l.storetime<c.noaf_time AS available,
 lower(regexp_replace(coalesce(l.valueuom,''),'[[:space:]]','','g')) AS unit,
 CASE WHEN l.itemid=50971 THEN 'k'
      WHEN lower(trim(d.label))='magnesium' THEN 'mg'
      WHEN lower(trim(d.label)) ~ '^troponin[ -]+i$' THEN 'trop_i'
      WHEN lower(trim(d.label)) ~ '^troponin[ -]+t$' THEN 'trop_t' END AS labclass
 FROM c CROSS JOIN LATERAL (
 SELECT itemid,valuenum,valueuom,storetime
 FROM mimiciv_hosp.labevents l
 WHERE l.charttime>=c.noaf_time-interval '24 hours' AND l.charttime<c.noaf_time
   AND l.subject_id=c.subject_id AND l.hadm_id=c.hadm_id AND l.valuenum>=0
   AND l.itemid IN (SELECT itemid FROM mimiciv_hosp.d_labitems
       WHERE lower(trim(fluid))='blood' AND (itemid=50971 OR lower(trim(label))='magnesium'
              OR lower(trim(label)) ~ '^troponin[ -]+[it]$'))
 OFFSET 0
 ) l JOIN mimiciv_hosp.d_labitems d USING(itemid)
),
lab1 AS (SELECT *,CASE WHEN labclass='k' AND unit IN ('mmol/l','meq/l') THEN val
 WHEN labclass='mg' AND unit='mg/dl' THEN val
 WHEN labclass IN ('trop_i','trop_t') AND unit='ng/ml' THEN val
 WHEN labclass IN ('trop_i','trop_t') AND unit IN ('ng/l','pg/ml') THEN val/1000.0 END AS norm FROM lab0),
ls AS (SELECT study_row_id,count(*) FILTER(WHERE labclass='k')::int AS k_raw_n,
 count(*) FILTER(WHERE labclass='mg')::int AS mg_raw_n,
 count(*) FILTER(WHERE labclass='k' AND norm IS NOT NULL)::int AS k_unit_n,
 count(*) FILTER(WHERE labclass='mg' AND norm IS NOT NULL)::int AS mg_unit_n,
 min(norm) FILTER(WHERE labclass='k' AND available AND norm BETWEEN 1 AND 10) AS k_min_verified,
 min(norm) FILTER(WHERE labclass='mg' AND available AND norm BETWEEN 0.2 AND 8) AS mg_min_verified,
 count(*) FILTER(WHERE labclass='trop_i')::int AS trop_i_raw_n,
 count(*) FILTER(WHERE labclass='trop_t')::int AS trop_t_raw_n,
 max(norm) FILTER(WHERE labclass='trop_i' AND available AND norm>=0) AS trop_i_max_ng_ml,
 max(norm) FILTER(WHERE labclass='trop_t' AND available AND norm>=0) AS trop_t_max_ng_ml FROM lab1 GROUP BY study_row_id),
dx AS (
 SELECT c.study_row_id,count(*) FILTER(WHERE
  (d.icd_version=9 AND replace(trim(d.icd_code),'.','')='78551')
  OR (d.icd_version=10 AND upper(replace(trim(d.icd_code),'.',''))='R570'))::int AS cardiogenic_shock_hospital_code_n
 FROM c LEFT JOIN mimiciv_hosp.diagnoses_icd d ON d.subject_id=c.subject_id AND d.hadm_id=c.hadm_id
 GROUP BY c.study_row_id
)
SELECT c.study_row_id,rx.rx_any_record_pre_n,rx.rx_any_record_post_n,rx.rx_confirmed_pre_n,rx.rx_confirmed_post_n,rx.beta_pre24_n,rx.beta_post24_n,rx.beta_first_post_h,rx.amio_pre24_n,rx.amio_post24_n,rx.amio_first_post_h,rx.digoxin_pre24_n,rx.digoxin_post24_n,rx.digoxin_first_post_h,rx.nondhp_pre24_n,rx.nondhp_post24_n,rx.nondhp_first_post_h,rx.sotalol_pre24_n,rx.sotalol_post24_n,rx.sotalol_first_post_h,ps.procedure_any_n,ps.mcs_pre_n,ps.mcs_post_n,ps.cardioversion_pre_n,ps.cardioversion_post_n,ps.pci_pre_n,ps.pci_post_n,ps.cabg_pre_n,ps.cabg_post_n,ps.echo_pre_n,ps.echo_post_n,ps.mcs_interval_at_index_n,ls.k_raw_n,ls.mg_raw_n,ls.k_unit_n,ls.mg_unit_n,ls.k_min_verified,ls.mg_min_verified,ls.trop_i_raw_n,ls.trop_t_raw_n,ls.trop_i_max_ng_ml,ls.trop_t_max_ng_ml,dx.cardiogenic_shock_hospital_code_n
FROM c LEFT JOIN rx USING(study_row_id) LEFT JOIN ps USING(study_row_id)
LEFT JOIN ls USING(study_row_id) LEFT JOIN dx USING(study_row_id)
ORDER BY c.study_row_id;
-- END Q5_MIMIC_CLINICAL


-- BEGIN Q5_MIMIC_ICD: optional billed revascularization codes. Export locally as MIMIC_NOAF_Q5_ICD.csv.
-- Check to_regclass if this source table was not imported. Date precision only:
-- earlier calendar day vs index date vs later day; never infer timing within index date.
WITH a AS MATERIALIZED (
 SELECT o.*,row_number() OVER(ORDER BY o.stay_id) AS study_row_id
 FROM work_noaf_ami.noaf_outcome_v3 o
), c AS MATERIALIZED (
 SELECT a.* FROM a JOIN work_noaf_ami.model_cohort_v1 m USING(stay_id)
 WHERE NOT coalesce(a.deathtime<a.noaf_time,false)
), p AS (
 SELECT c.study_row_id,c.noaf_time::date AS index_date,d.chartdate,
 CASE WHEN (icd_version=9 AND replace(trim(icd_code),'.','') IN ('0066','3601','3602','3605','3606','3607'))
        OR (icd_version=10 AND upper(trim(icd_code)) ~ '^027[0-3]3') THEN 'pci'
      WHEN (icd_version=9 AND replace(trim(icd_code),'.','') ~ '^361[0-9]$')
        OR (icd_version=10 AND upper(trim(icd_code)) ~ '^021[0-3]') THEN 'cabg' END AS class
 FROM c LEFT JOIN mimiciv_hosp.procedures_icd d ON d.subject_id=c.subject_id AND d.hadm_id=c.hadm_id
)
SELECT study_row_id,count(chartdate)::int AS billed_procedure_any_n,
 count(*) FILTER(WHERE class='pci' AND chartdate<index_date)::int AS pci_earlier_day_n,
 count(*) FILTER(WHERE class='pci' AND chartdate=index_date)::int AS pci_same_day_n,
 count(*) FILTER(WHERE class='pci' AND chartdate>index_date)::int AS pci_later_day_n,
 count(*) FILTER(WHERE class='cabg' AND chartdate<index_date)::int AS cabg_earlier_day_n,
 count(*) FILTER(WHERE class='cabg' AND chartdate=index_date)::int AS cabg_same_day_n,
 count(*) FILTER(WHERE class='cabg' AND chartdate>index_date)::int AS cabg_later_day_n
FROM p GROUP BY study_row_id ORDER BY study_row_id;
-- END Q5_MIMIC_ICD


-- BEGIN Q5_EICU_SOURCES: instant metadata check (no export).
SELECT t AS source_table,to_regclass(t) IS NOT NULL AS available
FROM unnest(ARRAY['public.medication','public.infusiondrug','public.admissiondrug',
 'public.treatment','public.diagnosis','public.lab']) AS x(t);
-- END Q5_EICU_SOURCES

-- BEGIN Q5_EICU_CLINICAL: final focused clinical characterization. Export locally as eICU_NOAF_Q5.csv.
-- Corrected included cohort 212; same surrogate row IDs as Q4. No absolute time or source IDs.
-- Systemic-agent name list (route not adjudicated; timolol excluded).
-- Orders and charted positive infusions remain separate. Treatment/diagnosis offsets denote entry.
-- Admissiondrug is pre-ICU medication history, not necessarily chronic outpatient use; row absence unknown.
-- K/Mg explicit units and conservative last-revision offset before index; troponin I/T separate.
WITH a AS MATERIALIZED (
 SELECT o.*,row_number() OVER(ORDER BY o.patientunitstayid) AS study_row_id
 FROM work_noaf_ami_eicu.noaf_outcome_dx_v2 o
), c AS MATERIALIZED (
 SELECT a.*,least(a.noaf_offset+1440,a.unitdischargeoffset,
     CASE WHEN a.death_within_24h_after_noaf=1 THEN a.hospitaldischargeoffset ELSE a.unitdischargeoffset END) AS endoffset
 FROM a JOIN work_noaf_ami_eicu.model_cohort_dx_v2 m USING(patientunitstayid)
 WHERE NOT coalesce(a.hospitaldischargeoffset<a.unitdischargeoffset,false)
),
med AS MATERIALIZED (
 SELECT c.study_row_id,(d.drugstartoffset-c.noaf_offset)/60.0 AS h,
 lower(coalesce(d.drugname,'')) AS name,
 lower(trim(coalesce(d.drugordercancelled::text,''))) IN ('no','false','0','n') AS valid
 FROM public.medication d JOIN c ON c.patientunitstayid=d.patientunitstayid
 WHERE d.drugstartoffset>=c.noaf_offset-1440 AND d.drugstartoffset<c.endoffset
),
rx AS (
 SELECT study_row_id,count(*) FILTER(WHERE h<0)::int AS order_any_record_pre_n,
 count(*) FILTER(WHERE h>=0)::int AS order_any_record_post_n,
 count(*) FILTER(WHERE valid AND h<0)::int AS order_noncancelled_pre_n,
 count(*) FILTER(WHERE valid AND h>=0)::int AS order_noncancelled_post_n,
 count(*) FILTER(WHERE name ~ '(metoprolol|lopressor|toprol|esmolol|brevibloc|atenolol|tenormin|bisoprolol|zebeta|carvedilol|coreg|propranolol|inderal|labetalol|trandate|nadolol|corgard|nebivolol|bystolic|sotalol|betapace|acebutolol|pindolol)' AND valid AND h<0)::int AS order_beta_pre24_n,
 count(*) FILTER(WHERE name ~ '(metoprolol|lopressor|toprol|esmolol|brevibloc|atenolol|tenormin|bisoprolol|zebeta|carvedilol|coreg|propranolol|inderal|labetalol|trandate|nadolol|corgard|nebivolol|bystolic|sotalol|betapace|acebutolol|pindolol)' AND valid AND h>=0)::int AS order_beta_post24_n,
 min(h) FILTER(WHERE name ~ '(metoprolol|lopressor|toprol|esmolol|brevibloc|atenolol|tenormin|bisoprolol|zebeta|carvedilol|coreg|propranolol|inderal|labetalol|trandate|nadolol|corgard|nebivolol|bystolic|sotalol|betapace|acebutolol|pindolol)' AND valid AND h>=0) AS order_beta_first_post_h,
 count(*) FILTER(WHERE name ~ '(amiodarone|cordarone|pacerone)' AND valid AND h<0)::int AS order_amio_pre24_n,
 count(*) FILTER(WHERE name ~ '(amiodarone|cordarone|pacerone)' AND valid AND h>=0)::int AS order_amio_post24_n,
 min(h) FILTER(WHERE name ~ '(amiodarone|cordarone|pacerone)' AND valid AND h>=0) AS order_amio_first_post_h,
 count(*) FILTER(WHERE name ~ '(digoxin|lanoxin)' AND valid AND h<0)::int AS order_digoxin_pre24_n,
 count(*) FILTER(WHERE name ~ '(digoxin|lanoxin)' AND valid AND h>=0)::int AS order_digoxin_post24_n,
 min(h) FILTER(WHERE name ~ '(digoxin|lanoxin)' AND valid AND h>=0) AS order_digoxin_first_post_h,
 count(*) FILTER(WHERE name ~ '(diltiazem|cardizem|cartia|tiazac|verapamil|calan|isoptin)' AND valid AND h<0)::int AS order_nondhp_pre24_n,
 count(*) FILTER(WHERE name ~ '(diltiazem|cardizem|cartia|tiazac|verapamil|calan|isoptin)' AND valid AND h>=0)::int AS order_nondhp_post24_n,
 min(h) FILTER(WHERE name ~ '(diltiazem|cardizem|cartia|tiazac|verapamil|calan|isoptin)' AND valid AND h>=0) AS order_nondhp_first_post_h,
 count(*) FILTER(WHERE name ~ '(sotalol|betapace)' AND valid AND h<0)::int AS order_sotalol_pre24_n,
 count(*) FILTER(WHERE name ~ '(sotalol|betapace)' AND valid AND h>=0)::int AS order_sotalol_post24_n,
 min(h) FILTER(WHERE name ~ '(sotalol|betapace)' AND valid AND h>=0) AS order_sotalol_first_post_h
 FROM med GROUP BY study_row_id
),
inf AS MATERIALIZED (
 SELECT c.study_row_id,(d.infusionoffset-c.noaf_offset)/60.0 AS h,
 lower(coalesce(d.drugname,'')) AS name,
 CASE WHEN trim(d.drugrate) ~ '^[+]?[0-9]+([.][0-9]+)?([eE][-+]?[0-9]+)?$'
      THEN trim(d.drugrate)::numeric>0 ELSE false END AS valid
 FROM c JOIN public.infusiondrug d ON d.patientunitstayid=c.patientunitstayid
 WHERE d.infusionoffset>=c.noaf_offset-1440 AND d.infusionoffset<c.endoffset
),
ix AS (
 SELECT study_row_id,count(*) FILTER(WHERE h<0)::int AS infusion_any_record_pre_n,
 count(*) FILTER(WHERE h>=0)::int AS infusion_any_record_post_n,
 count(*) FILTER(WHERE valid AND h<0)::int AS infusion_positive_pre_n,
 count(*) FILTER(WHERE valid AND h>=0)::int AS infusion_positive_post_n,
 count(*) FILTER(WHERE name ~ '(metoprolol|lopressor|toprol|esmolol|brevibloc|atenolol|tenormin|bisoprolol|zebeta|carvedilol|coreg|propranolol|inderal|labetalol|trandate|nadolol|corgard|nebivolol|bystolic|sotalol|betapace|acebutolol|pindolol)' AND valid AND h<0)::int AS inf_beta_pre24_n,
 count(*) FILTER(WHERE name ~ '(metoprolol|lopressor|toprol|esmolol|brevibloc|atenolol|tenormin|bisoprolol|zebeta|carvedilol|coreg|propranolol|inderal|labetalol|trandate|nadolol|corgard|nebivolol|bystolic|sotalol|betapace|acebutolol|pindolol)' AND valid AND h>=0)::int AS inf_beta_post24_n,
 min(h) FILTER(WHERE name ~ '(metoprolol|lopressor|toprol|esmolol|brevibloc|atenolol|tenormin|bisoprolol|zebeta|carvedilol|coreg|propranolol|inderal|labetalol|trandate|nadolol|corgard|nebivolol|bystolic|sotalol|betapace|acebutolol|pindolol)' AND valid AND h>=0) AS inf_beta_first_post_h,
 count(*) FILTER(WHERE name ~ '(amiodarone|cordarone|pacerone)' AND valid AND h<0)::int AS inf_amio_pre24_n,
 count(*) FILTER(WHERE name ~ '(amiodarone|cordarone|pacerone)' AND valid AND h>=0)::int AS inf_amio_post24_n,
 min(h) FILTER(WHERE name ~ '(amiodarone|cordarone|pacerone)' AND valid AND h>=0) AS inf_amio_first_post_h,
 count(*) FILTER(WHERE name ~ '(digoxin|lanoxin)' AND valid AND h<0)::int AS inf_digoxin_pre24_n,
 count(*) FILTER(WHERE name ~ '(digoxin|lanoxin)' AND valid AND h>=0)::int AS inf_digoxin_post24_n,
 min(h) FILTER(WHERE name ~ '(digoxin|lanoxin)' AND valid AND h>=0) AS inf_digoxin_first_post_h,
 count(*) FILTER(WHERE name ~ '(diltiazem|cardizem|cartia|tiazac|verapamil|calan|isoptin)' AND valid AND h<0)::int AS inf_nondhp_pre24_n,
 count(*) FILTER(WHERE name ~ '(diltiazem|cardizem|cartia|tiazac|verapamil|calan|isoptin)' AND valid AND h>=0)::int AS inf_nondhp_post24_n,
 min(h) FILTER(WHERE name ~ '(diltiazem|cardizem|cartia|tiazac|verapamil|calan|isoptin)' AND valid AND h>=0) AS inf_nondhp_first_post_h,
 count(*) FILTER(WHERE name ~ '(sotalol|betapace)' AND valid AND h<0)::int AS inf_sotalol_pre24_n,
 count(*) FILTER(WHERE name ~ '(sotalol|betapace)' AND valid AND h>=0)::int AS inf_sotalol_post24_n,
 min(h) FILTER(WHERE name ~ '(sotalol|betapace)' AND valid AND h>=0) AS inf_sotalol_first_post_h
 FROM inf GROUP BY study_row_id
),
adm AS (
 SELECT c.study_row_id,count(d.admissiondrugid)::int AS admission_med_history_n,
 count(*) FILTER(WHERE lower(coalesce(d.drugname,'')) ~ '(metoprolol|lopressor|toprol|esmolol|brevibloc|atenolol|tenormin|bisoprolol|zebeta|carvedilol|coreg|propranolol|inderal|labetalol|trandate|nadolol|corgard|nebivolol|bystolic|sotalol|betapace|acebutolol|pindolol)')::int AS admission_beta_history_n
 FROM c LEFT JOIN public.admissiondrug d ON d.patientunitstayid=c.patientunitstayid
   AND d.drugenteredoffset<c.noaf_offset
 GROUP BY c.study_row_id
),
pr AS MATERIALIZED (
 SELECT c.study_row_id,(p.treatmentoffset-c.noaf_offset)/60.0 AS h,lower(p.treatmentstring) AS name
 FROM c JOIN public.treatment p ON p.patientunitstayid=c.patientunitstayid
 WHERE p.treatmentoffset<c.endoffset
),
ps AS (
 SELECT study_row_id,count(*)::int AS procedure_any_n,
 count(*) FILTER(WHERE name ~ '(intra[ -]?aortic balloon|\miabp\M|impella|extracorporeal membrane oxygenation|\mecmo\M|ventricular assist device|\mvad\M)' AND h<0)::int AS mcs_pre_n,
 count(*) FILTER(WHERE name ~ '(intra[ -]?aortic balloon|\miabp\M|impella|extracorporeal membrane oxygenation|\mecmo\M|ventricular assist device|\mvad\M)' AND h>=0)::int AS mcs_post_n,
 count(*) FILTER(WHERE name ~ '(cardioversion|cardio[ -]version)' AND h<0)::int AS cardioversion_pre_n,
 count(*) FILTER(WHERE name ~ '(cardioversion|cardio[ -]version)' AND h>=0)::int AS cardioversion_post_n,
 count(*) FILTER(WHERE name ~ '(percutaneous coronary intervention|coronary angioplasty|\mpci\M|\mptca\M|coronary stent)' AND h<0)::int AS pci_pre_n,
 count(*) FILTER(WHERE name ~ '(percutaneous coronary intervention|coronary angioplasty|\mpci\M|\mptca\M|coronary stent)' AND h>=0)::int AS pci_post_n,
 count(*) FILTER(WHERE name ~ '(coronary artery bypass|\mcabg\M)' AND h<0)::int AS cabg_pre_n,
 count(*) FILTER(WHERE name ~ '(coronary artery bypass|\mcabg\M)' AND h>=0)::int AS cabg_post_n,
 count(*) FILTER(WHERE name ~ '(echocardiogra|\mtee\M|\mtte\M)' AND h<0)::int AS echo_pre_n,
 count(*) FILTER(WHERE name ~ '(echocardiogra|\mtee\M|\mtte\M)' AND h>=0)::int AS echo_post_n
 FROM pr GROUP BY study_row_id
),
dx AS (
 SELECT c.study_row_id,count(*) FILTER(WHERE d.diagnosisoffset<c.noaf_offset AND
        (lower(d.diagnosisstring) LIKE '%cardiogenic shock%' OR
         d.icd9code ~ '(^|[,;[:space:]])(785[.]?51|R57[.]?0)($|[,;[:space:]])'))::int AS cardiogenic_shock_preindex_document_n,
 count(*) FILTER(WHERE d.diagnosisoffset<c.noaf_offset AND lower(d.diagnosisstring) ~ '(myocardial infarction [(]with st elevation[)]|\mstemi\M)')::int AS stemi_preindex_document_n,
 count(*) FILTER(WHERE d.diagnosisoffset<c.noaf_offset AND lower(d.diagnosisstring) ~ '(myocardial infarction [(]no st elevation[)]|\mnstemi\M)')::int AS nstemi_preindex_document_n
 FROM c LEFT JOIN public.diagnosis d USING(patientunitstayid)
 GROUP BY c.study_row_id
),
lab0 AS MATERIALIZED (
 SELECT c.study_row_id,l.labresult AS val,l.labresultrevisedoffset<c.noaf_offset AS available,
 lower(regexp_replace(coalesce(l.labmeasurenamesystem,''),'[[:space:]]','','g')) AS unit_system,
 lower(regexp_replace(coalesce(l.labmeasurenameinterface,''),'[[:space:]]','','g')) AS unit_interface,
 CASE WHEN lower(trim(l.labname))='potassium' THEN 'k'
      WHEN lower(trim(l.labname))='magnesium' THEN 'mg'
      WHEN lower(trim(l.labname)) ~ '^troponin[ -]+i$' THEN 'trop_i'
      WHEN lower(trim(l.labname)) ~ '^troponin[ -]+t$' THEN 'trop_t' END AS labclass
 FROM c JOIN public.lab l USING(patientunitstayid)
 WHERE l.labresultoffset>=c.noaf_offset-1440 AND l.labresultoffset<c.noaf_offset AND l.labresult>=0
  AND (lower(trim(l.labname)) IN ('potassium','magnesium') OR lower(trim(l.labname)) ~ '^troponin[ -]+[it]$')
),
labu AS (
 -- Only accept agreement (or one explicitly recorded unit) to avoid conflicting units.
 SELECT *,CASE WHEN unit_system='' THEN unit_interface WHEN unit_interface='' THEN unit_system
 WHEN unit_system=unit_interface THEN unit_system
 WHEN labclass='k' AND unit_system IN ('mmol/l','meq/l') AND unit_interface IN ('mmol/l','meq/l') THEN unit_system
 ELSE NULL END AS unit FROM lab0
),
lab1 AS (SELECT *,CASE WHEN labclass='k' AND unit IN ('mmol/l','meq/l') THEN val
 WHEN labclass='mg' AND unit='mg/dl' THEN val
 WHEN labclass IN ('trop_i','trop_t') AND unit='ng/ml' THEN val
 WHEN labclass IN ('trop_i','trop_t') AND unit IN ('ng/l','pg/ml') THEN val/1000.0 END AS norm FROM labu),
ls AS (SELECT study_row_id,count(*) FILTER(WHERE labclass='k')::int AS k_raw_n,
 count(*) FILTER(WHERE labclass='mg')::int AS mg_raw_n,
 count(*) FILTER(WHERE labclass='k' AND norm IS NOT NULL)::int AS k_unit_n,
 count(*) FILTER(WHERE labclass='mg' AND norm IS NOT NULL)::int AS mg_unit_n,
 min(norm) FILTER(WHERE labclass='k' AND available AND norm BETWEEN 1 AND 10) AS k_min_verified,
 min(norm) FILTER(WHERE labclass='mg' AND available AND norm BETWEEN 0.2 AND 8) AS mg_min_verified,
 count(*) FILTER(WHERE labclass='trop_i')::int AS trop_i_raw_n,
 count(*) FILTER(WHERE labclass='trop_t')::int AS trop_t_raw_n,
 max(norm) FILTER(WHERE labclass='trop_i' AND available AND norm>=0) AS trop_i_max_ng_ml,
 max(norm) FILTER(WHERE labclass='trop_t' AND available AND norm>=0) AS trop_t_max_ng_ml FROM lab1 GROUP BY study_row_id)
SELECT c.study_row_id,rx.order_any_record_pre_n,rx.order_any_record_post_n,rx.order_noncancelled_pre_n,rx.order_noncancelled_post_n,rx.order_beta_pre24_n,rx.order_beta_post24_n,rx.order_beta_first_post_h,rx.order_amio_pre24_n,rx.order_amio_post24_n,rx.order_amio_first_post_h,rx.order_digoxin_pre24_n,rx.order_digoxin_post24_n,rx.order_digoxin_first_post_h,rx.order_nondhp_pre24_n,rx.order_nondhp_post24_n,rx.order_nondhp_first_post_h,rx.order_sotalol_pre24_n,rx.order_sotalol_post24_n,rx.order_sotalol_first_post_h,ix.infusion_any_record_pre_n,ix.infusion_any_record_post_n,ix.infusion_positive_pre_n,ix.infusion_positive_post_n,ix.inf_beta_pre24_n,ix.inf_beta_post24_n,ix.inf_beta_first_post_h,ix.inf_amio_pre24_n,ix.inf_amio_post24_n,ix.inf_amio_first_post_h,ix.inf_digoxin_pre24_n,ix.inf_digoxin_post24_n,ix.inf_digoxin_first_post_h,ix.inf_nondhp_pre24_n,ix.inf_nondhp_post24_n,ix.inf_nondhp_first_post_h,ix.inf_sotalol_pre24_n,ix.inf_sotalol_post24_n,ix.inf_sotalol_first_post_h,adm.admission_med_history_n,adm.admission_beta_history_n,ps.procedure_any_n,ps.mcs_pre_n,ps.mcs_post_n,ps.cardioversion_pre_n,ps.cardioversion_post_n,ps.pci_pre_n,ps.pci_post_n,ps.cabg_pre_n,ps.cabg_post_n,ps.echo_pre_n,ps.echo_post_n,dx.cardiogenic_shock_preindex_document_n,
 dx.stemi_preindex_document_n,dx.nstemi_preindex_document_n,ls.k_raw_n,ls.mg_raw_n,ls.k_unit_n,ls.mg_unit_n,ls.k_min_verified,ls.mg_min_verified,ls.trop_i_raw_n,ls.trop_t_raw_n,ls.trop_i_max_ng_ml,ls.trop_t_max_ng_ml
FROM c LEFT JOIN rx USING(study_row_id) LEFT JOIN ix USING(study_row_id)
LEFT JOIN adm USING(study_row_id) LEFT JOIN ps USING(study_row_id)
LEFT JOIN dx USING(study_row_id) LEFT JOIN ls USING(study_row_id)
ORDER BY c.study_row_id;
-- END Q5_EICU_CLINICAL
