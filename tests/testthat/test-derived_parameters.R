test_that("mercury percentage replaces EQWin results and mappings exactly once", {
     con <- connect_test()
     on.exit(cleanup_postgres_session(con), add = TRUE)
     query <- function(sql) DBI::dbGetQuery(con, sql)
     run <- function(sql) DBI::dbExecute(con, sql, immediate = TRUE)
     skip_if_not(
          query(
               "SELECT to_regclass('discrete.derived_parameters') IS NOT NULL ok"
          )$ok,
          "Requires patch 79"
     )
     DBI::dbBegin(con)
     on.exit(DBI::dbRollback(con), add = TRUE, after = FALSE)
     read_percentage <- function() {
          query(
               "SELECT result_id,result,cardinality(derived_from) AS sources
           FROM discrete.results WHERE parameter_id=1408 AND sample_id=1"
          )
     }
     expect_true(
          query(
               "SELECT active AND NOT allow_reported AS ok
           FROM discrete.derived_parameters WHERE parameter_id=1408"
          )$ok
     )
     # Recreate the pre-migration state only inside this rollback fixture.
     skip_if_not(
          query("SELECT current_user='postgres' ok")$ok,
          "Migration requires postgres"
     )
     run("DELETE FROM discrete.derived_parameters WHERE parameter_id=1408")
     run(
          "DELETE FROM information.version_info WHERE item='EQWin mercury percentage retired'"
     )
     run(
          "INSERT INTO discrete.results(sample_id,parameter_id,result_type_id,matrix_state_id,sample_fraction_id,result)
          SELECT 1,p,2,1,sample_fraction_id,v FROM discrete.sample_fractions
          CROSS JOIN (VALUES (1408,99),(1105,0.002),(1106,0.0005)) x(p,v)
          WHERE sample_fraction='total'"
     )
     run(
          "INSERT INTO discrete.import_parameter_mappings
            (import_source_id,source_match,parameter_id,result_type_id,sample_fraction_id,matrix_state_id,active)
          SELECT import_source_id,jsonb_build_object('analyte','legacy-'||p),p,2,sample_fraction_id,1,false
          FROM discrete.import_sources CROSS JOIN discrete.sample_fractions
          CROSS JOIN (VALUES (1408),(1105)) x(p)
          WHERE source_code='aquacache_standard' AND sample_fraction='total'"
     )
     migrate <- function(file) {
          path <- system.file(
               "patches",
               "patch_79",
               file,
               package = "AquaCache",
               mustWork = TRUE
          )
          run(paste(readLines(path, warn = FALSE), collapse = "\n"))
     }
     migrate("mercury.sql")
     migrate("validate_derivations.sql")
     first <- read_percentage()
     expect_equal(first$result, 25)
     expect_equal(first$sources, 2L)
     expect_equal(
          query(
               "SELECT parameter_id FROM discrete.import_parameter_mappings
           WHERE parameter_id=1408 OR source_match->>'analyte'='legacy-1105'"
          )$parameter_id,
          1105L
     )
     migrate("mercury.sql")
     expect_identical(read_percentage(), first)
     run(
          "UPDATE discrete.results SET result=0 WHERE sample_id=1 AND parameter_id=1105"
     )
     expect_equal(nrow(read_percentage()), 0L)
     run(
          "UPDATE discrete.results SET result=0.001 WHERE sample_id=1 AND parameter_id=1105"
     )
     expect_equal(read_percentage()$result, 50)
     run(
          "UPDATE discrete.results SET sample_fraction_id=5
          WHERE sample_id=1 AND parameter_id IN (1105,1106)"
     )
     expect_equal(nrow(read_percentage()), 0L)
     expect_error(
          run(
               "INSERT INTO discrete.results(sample_id,parameter_id,result_type_id,matrix_state_id,sample_fraction_id,result)
           VALUES (1,1408,2,1,5,99)"
          ),
          "derived"
     )
})

test_that("an entirely optional sum needs one usable measurement", {
     con <- connect_test()
     on.exit(cleanup_postgres_session(con), add = TRUE)
     query <- function(sql) DBI::dbGetQuery(con, sql)
     run <- function(sql) DBI::dbExecute(con, sql)
     skip_if_not(
          query(
               "SELECT to_regclass('discrete.derived_parameters') IS NOT NULL ok"
          )$ok,
          "Requires patch 79"
     )
     DBI::dbBegin(con)
     on.exit(DBI::dbRollback(con), add = TRUE, after = FALSE)
     result <- function() {
          query(
               "SELECT result FROM discrete.results JOIN public.parameters USING(parameter_id)
           WHERE sample_id=1 AND param_name='nonylphenol, toxicity equivalents'"
          )$result
     }
     run(
          "UPDATE discrete.derived_parameter_inputs SET required=false, omit_unusable=true
          WHERE parameter_id=(SELECT parameter_id FROM public.parameters
                              WHERE param_name='nonylphenol, toxicity equivalents')"
     )
     expect_length(result(), 0L)
     run(
          "INSERT INTO discrete.results(sample_id,parameter_id,result_type_id,matrix_state_id,result)
          VALUES (1,523,2,1,10)"
     )
     expect_equal(result(), 5)
     run(
          "UPDATE discrete.results SET result=0 WHERE sample_id=1 AND parameter_id=523"
     )
     expect_equal(result(), 0)
     run("DELETE FROM discrete.results WHERE sample_id=1 AND parameter_id=523")
     expect_length(result(), 0L)
})

test_that("stored derivations follow measurements, visibility and rule edits", {
     con <- connect_test()
     on.exit(cleanup_postgres_session(con), add = TRUE)
     query <- function(sql) DBI::dbGetQuery(con, sql)
     run <- function(sql) DBI::dbExecute(con, sql)
     skip_if_not(
          query(
               "SELECT to_regclass('discrete.derived_parameters') IS NOT NULL ok"
          )$ok,
          "Requires patch 79"
     )
     DBI::dbBegin(con)
     on.exit(DBI::dbRollback(con), add = TRUE, after = FALSE)
     run("SET LOCAL search_path = public, discrete, continuous, audit")
     output <- query(
          "SELECT parameter_id FROM public.parameters
                   WHERE param_name='nonylphenol, toxicity equivalents'"
     )$parameter_id
     expect_length(output, 1L)
     read_np <- function() {
          query(sprintf(
               "SELECT result_id, result, cardinality(derived_from) AS n, share_with::text AS shares,
            no_source_update, result_value_type, result_type
     FROM discrete.results JOIN discrete.result_value_types USING(result_value_type_id)
     JOIN discrete.result_types USING(result_type_id)
     WHERE sample_id=1 AND parameter_id=%d",
               output
          ))
     }
     blocked <- function(sql, pattern = "derived") {
          run("SAVEPOINT denied")
          expect_error(run(sql), pattern)
          suppressWarnings(run("ROLLBACK TO denied"))
     }

     blocked(sprintf(
          "INSERT INTO discrete.results(sample_id,parameter_id,result_type_id,matrix_state_id,result)
                   VALUES(1,%d,2,1,3)",
          output
     ))
     blocked(sprintf(
          "INSERT INTO discrete.results(sample_id,parameter_id,result_type_id,matrix_state_id,result,derived_from)
                   VALUES(1,%d,2,1,3,ARRAY[1])",
          output
     ))
     run(
          "INSERT INTO discrete.results(sample_id,parameter_id,result_type_id,matrix_state_id,result)
       VALUES (1,522,2,1,0.4),(1,523,2,1,0.2),(1,252,2,1,0.3),
              (1,249,2,1,0.1),(1,250,2,1,0.4),(1,251,2,1,0.6),(2,523,2,1,10)"
     )
     first <- read_np()
     expect_equal(first$result, 1.2)
     expect_equal(first$n, 6L)
     expect_true(first$no_source_update)
     expect_equal(first$result_value_type, "Calculated")
     expect_equal(first$result_type, "aquacache")
     blocked(
          "INSERT INTO discrete.results(sample_id,parameter_id,result_type_id,matrix_state_id,result)
              SELECT 2,1148,result_type_id,1,3 FROM discrete.result_types WHERE result_type='aquacache'",
          "reserved"
     )
     blocked(
          "UPDATE discrete.results SET result_type_id=(
                SELECT result_type_id FROM discrete.result_types WHERE result_type='aquacache')
              WHERE sample_id=1 AND parameter_id=522",
          "reserved"
     )
     blocked(
          "DELETE FROM discrete.result_types WHERE result_type='aquacache'",
          "reserved"
     )
     # Names that differ only in case or surrounding whitespace must not
     # provide an alternative origin for manually entered calculations.
     blocked(
          "INSERT INTO discrete.result_types(result_type) VALUES ('AquaCache')",
          "canonical_aquacache_type"
     )
     blocked(
          "UPDATE discrete.result_types SET result_type=E'\\t aquacache ' WHERE result_type='lab'",
          "canonical_aquacache_type"
     )
     blocked(
          "UPDATE discrete.result_value_types SET result_value_type='Computed'
           WHERE result_value_type='Calculated'",
          "reserved"
     )
     blocked(
          "UPDATE discrete.result_value_types SET result_value_type_id=99999
           WHERE result_value_type='Calculated'",
          "reserved"
     )
     blocked(
          "DELETE FROM discrete.result_value_types WHERE result_value_type='Calculated'",
          "reserved"
     )
     for (code in c("N", "MISS")) {
          blocked(
               sprintf(
                    "UPDATE public.grade_types SET grade_type_code='OK' WHERE grade_type_code='%s'",
                    code
               ),
               "reserved"
          )
          blocked(
               sprintf(
                    "DELETE FROM public.grade_types WHERE grade_type_code='%s'",
                    code
               ),
               "reserved"
          )
     }
     blocked(
          "UPDATE public.approval_types SET approval_type_code='OK' WHERE approval_type_code='RR'",
          "reserved"
     )
     blocked(
          "DELETE FROM public.approval_types WHERE approval_type_code='RR'",
          "reserved"
     )
     run(
          "UPDATE discrete.results SET approval_type_id=(
             SELECT approval_type_id FROM public.approval_types WHERE approval_type_code='RR')
           WHERE sample_id=1 AND parameter_id=522"
     )
     expect_equal(nrow(read_np()), 0L)
     run(
          "UPDATE discrete.results SET approval_type_id=NULL WHERE sample_id=1 AND parameter_id=522"
     )
     first <- read_np()
     expect_equal(first$result, 1.2)
     expect_equal(first$result_value_type, "Calculated")
     expect_equal(first$shares, "{public_reader}")
     expect_equal(
          query(
               "SELECT count(*)::int n FROM discrete.results
                      WHERE sample_id=2 AND derived_from IS NOT NULL"
          )$n,
          0L
     )
     blocked(sprintf(
          "UPDATE discrete.results SET result=0 WHERE result_id=%d",
          first$result_id
     ))
     blocked(sprintf(
          "DELETE FROM discrete.results WHERE result_id=%d",
          first$result_id
     ))
     blocked(sprintf(
          "UPDATE discrete.results SET parameter_id=%d WHERE sample_id=1 AND parameter_id=249",
          output
     ))

     group <- query(
          "SELECT rolname FROM pg_roles WHERE NOT rolcanlogin
                  AND rolname ~ '^[a-z][a-z_]+$' AND rolname NOT LIKE 'pg_%'
                  AND rolname <> 'public_reader' LIMIT 1"
     )$rolname
     run(sprintf(
          "UPDATE discrete.results SET result=1, share_with=ARRAY['%s']
               WHERE sample_id=1 AND parameter_id=523",
          group
     ))
     expect_equal(read_np()$result, 1.6)
     expect_equal(read_np()$shares, sprintf("{%s}", group))
     expect_equal(read_np()$result_id, first$result_id)
     run("SET LOCAL ROLE public_reader")
     expect_equal(nrow(read_np()), 0L)
     run("RESET ROLE")
     run(
          "UPDATE discrete.results SET share_with=NULL WHERE sample_id=1 AND parameter_id=252"
     )
     expect_true(is.na(read_np()$shares))
     run(
          "UPDATE discrete.results SET result=NULL,result_condition_id=1,result_condition_value=0.2
       WHERE sample_id=1 AND parameter_id=523"
     )
     expect_equal(nrow(read_np()), 0L)
     run("DELETE FROM discrete.results WHERE sample_id=1 AND parameter_id=523")
     expect_equal(read_np()$result, 1.1)
     run(
          "UPDATE discrete.results SET sample_id=2 WHERE sample_id=1 AND parameter_id=522"
     )
     expect_equal(nrow(read_np()), 0L)
     expect_equal(
          query(sprintf(
               "SELECT result FROM discrete.results WHERE sample_id=2 AND parameter_id=%d",
               output
          ))$result,
          5.4
     )
     run(
          "UPDATE discrete.results SET sample_id=1 WHERE sample_id=2 AND parameter_id=522"
     )
     run(
          "INSERT INTO discrete.results(sample_id,parameter_id,result_type_id,matrix_state_id,result,analysis_datetime)
       VALUES (1,522,2,1,0.3,now())"
     )
     expect_equal(nrow(read_np()), 0L)
     run(
          "DELETE FROM discrete.results WHERE sample_id=1 AND parameter_id=522 AND analysis_datetime IS NOT NULL"
     )
     run(
          "UPDATE discrete.derived_parameter_inputs SET coefficient=1 WHERE input_parameter_id=251"
     )
     expect_equal(read_np()$result, 1.4)
     blocked(
          "DELETE FROM discrete.derived_parameter_inputs WHERE input_parameter_id=251",
          "Incomplete"
     )
     blocked(
          "UPDATE public.parameters SET liquid_unit_id=36 WHERE parameter_id=523",
          "derived"
     )
     run(sprintf(
          "UPDATE discrete.derived_parameters SET active=false WHERE parameter_id=%d",
          output
     ))
     expect_equal(nrow(read_np()), 0L)
     run(sprintf(
          "UPDATE discrete.derived_parameters SET active=true WHERE parameter_id=%d",
          output
     ))
     expect_equal(read_np()$result, 1.4)
     expect_equal(
          query(
               "SELECT count(DISTINCT table_name)::int n FROM audit.general_log
                      WHERE schema_name='discrete' AND action='UPDATE'
                      AND table_name IN ('derived_parameters','derived_parameter_inputs')
                      AND transaction_id=txid_current()"
          )$n,
          2L
     )
     run("DELETE FROM discrete.results WHERE sample_id=1 AND parameter_id=522")
     expect_equal(nrow(read_np()), 0L)
})

test_that("derived ratios and nitrogen sums respect scope and input quality", {
     con <- connect_test()
     on.exit(cleanup_postgres_session(con), add = TRUE)
     query <- function(sql) DBI::dbGetQuery(con, sql)
     run <- function(sql) DBI::dbExecute(con, sql)
     skip_if_not(
          query(
               "SELECT to_regclass('discrete.derived_parameters') IS NOT NULL ok"
          )$ok,
          "Requires patch 79"
     )
     DBI::dbBegin(con)
     on.exit(DBI::dbRollback(con), add = TRUE, after = FALSE)
     run("SET LOCAL search_path = public, discrete, continuous, audit")
     run(
          "INSERT INTO discrete.results(sample_id,parameter_id,result_type_id,matrix_state_id,result)
       VALUES (2,1148,2,1,12),(2,1149,2,1,0)"
     )
     ratio <- function() {
          query(
               "SELECT result FROM discrete.results WHERE sample_id=2 AND parameter_id=15"
          )$result
     }
     expect_length(ratio(), 0L)
     run(
          "UPDATE discrete.results SET result=3 WHERE sample_id=2 AND parameter_id=1149"
     )
     expect_equal(ratio(), 4)
     run(
          "UPDATE discrete.results SET grade_type_id=5 WHERE sample_id=2 AND parameter_id=1149"
     )
     expect_length(ratio(), 0L)
     run(
          "INSERT INTO discrete.results(sample_id,parameter_id,result_type_id,matrix_state_id,result,
                                    reporting_basis_id,sample_fraction_id)
       VALUES (2,1031,2,1,2,14,5),(2,1036,2,1,3,14,5),(2,1037,2,1,4,14,19)"
     )
     nitrogen <- function() {
          query(
               "SELECT result FROM discrete.results WHERE sample_id=2
                                 AND parameter_id=1033 AND sample_fraction_id=5 AND reporting_basis_id=14"
          )$result
     }
     expect_length(nitrogen(), 0L)
     run(
          "UPDATE discrete.results SET sample_fraction_id=5 WHERE sample_id=2 AND parameter_id=1037"
     )
     expect_equal(nitrogen(), 9)
     run(
          "UPDATE discrete.results SET grade_type_id=NULL WHERE sample_id=2 AND parameter_id=1149"
     )
     run(
          "INSERT INTO discrete.results(sample_id,parameter_id,result_type_id,matrix_state_id,
                                        result,reporting_basis_id,sample_fraction_id,result_value_type_id)
           VALUES (2,15,2,1,3.9,NULL,NULL,3),(2,1033,2,1,8.8,14,5,3)"
     )
     expect_equal(sort(ratio()), c(3.9, 4))
     expect_equal(sort(nitrogen()), c(8.8, 9))
     run(
          "DELETE FROM discrete.results WHERE sample_id=2 AND parameter_id IN (1149,1037)"
     )
     expect_equal(ratio(), 3.9)
     expect_equal(nitrogen(), 8.8)
     run("DELETE FROM discrete.samples WHERE sample_id=2")
     expect_length(nitrogen(), 0L)
})

test_that("mixed ion results keep both origins and refresh nested calculations in order", {
     con <- connect_test()
     on.exit(cleanup_postgres_session(con), add = TRUE)
     query <- function(sql) DBI::dbGetQuery(con, sql)
     run <- function(sql) DBI::dbExecute(con, sql)
     skip_if_not(
          query(
               "SELECT to_regclass('discrete.derived_parameters') IS NOT NULL ok"
          )$ok,
          "Requires patch 79"
     )
     DBI::dbBegin(con)
     on.exit(DBI::dbRollback(con), add = TRUE, after = FALSE)
     run("SET LOCAL search_path = public, discrete, continuous, audit")
     auto <- function(id) {
          query(sprintf(
               "SELECT result FROM discrete.results JOIN discrete.result_types USING(result_type_id)
     WHERE sample_id=2 AND parameter_id=%d AND result_type='aquacache'",
               id
          ))$result
     }
     # Lab and AquaCache values both use Calculated. Only their result types differ.
     run(
          "INSERT INTO discrete.results(sample_id,parameter_id,result_type_id,result_value_type_id,matrix_state_id,result)
       VALUES (2,1148,2,3,1,12),(2,1149,2,3,1,8),(2,1255,2,3,1,-19)"
     )
     expect_equal(auto(15), 1.5)
     expect_equal(auto(1255), -20)
     run(
          "INSERT INTO discrete.results(sample_id,parameter_id,result_type_id,matrix_state_id,sample_fraction_id,result)
       VALUES (2,1061,2,1,5,10),(2,1103,2,1,5,10),(2,1113,2,1,5,10),(2,1129,2,1,5,10),
              (2,1069,2,1,5,10),(2,1131,2,1,5,10)"
     )
     expect_equal(auto(1149), 2.0124)
     expect_length(auto(1148), 0L)
     expect_equal(auto(15), 1.5)
     run(
          "INSERT INTO discrete.results(sample_id,parameter_id,result_type_id,matrix_state_id,
                                   sample_fraction_id,result,reporting_basis_id,endpoint_mode,endpoint_ph)
       VALUES (2,1036,2,1,5,10,14,NULL,NULL),(2,92,2,1,19,10,3,'fixed',4.5)"
     )
     expect_equal(auto(1148), 1.404)
     expect_equal(auto(15), 1.404 / 2.0124)
     expect_equal(auto(1255), 100 * (2.0124 - 1.404) / (2.0124 + 1.404))
     expect_equal(
          query(
               "SELECT result FROM discrete.results JOIN discrete.result_types USING(result_type_id)
                      WHERE sample_id=2 AND result_type='lab' AND derived_from IS NULL
                      AND parameter_id IN (1148,1149,1255) ORDER BY parameter_id"
          )$result,
          c(12, 8, -19)
     )
     expect_equal(
          query(
               "SELECT discrete.get_sample_val(2,1149,matrix_state_id=>1) AS v"
          )$v,
          2.0124
     )
     input <- query(
          "INSERT INTO criteria.guideline_rule_inputs(rule_id,input_code,parameter_id,matrix_state_id)
                  SELECT rule_id,'test_ions',1149,1 FROM criteria.guideline_rule_inputs LIMIT 1 RETURNING input_id"
     )
     expect_equal(
          query(sprintf(
               "SELECT input_value FROM criteria.guideline_get_input_value(2,%d)",
               input$input_id
          ))$input_value,
          2.0124
     )
     run(sprintf(
          "UPDATE criteria.guideline_rule_inputs SET result_type=2 WHERE input_id=%d",
          input$input_id
     ))
     expect_equal(
          query(sprintf(
               "SELECT input_value FROM criteria.guideline_get_input_value(2,%d)",
               input$input_id
          ))$input_value,
          8
     )
     expect_true(
          query(
               "SELECT bool_and(s.derived_from IS NOT NULL) ok FROM discrete.results r
                     JOIN discrete.results s ON s.result_id=ANY(r.derived_from)
                     WHERE r.sample_id=2 AND r.parameter_id=15"
          )$ok
     )
     run(
          "UPDATE discrete.results SET result=20,share_with=NULL WHERE sample_id=2 AND parameter_id=1061"
     )
     expect_equal(auto(1149), 2.5114)
     expect_equal(auto(15), 1.404 / 2.5114)
     expect_true(
          query(
               "SELECT bool_and(share_with IS NULL) ok FROM discrete.results
                     WHERE sample_id=2 AND parameter_id IN (1149,15,1255) AND derived_from IS NOT NULL"
          )$ok
     )
     run("SET LOCAL ROLE public_reader")
     expect_equal(
          query(
               "SELECT discrete.get_sample_val(2,1149,matrix_state_id=>1) AS v"
          )$v,
          8
     )
     run("RESET ROLE")
     run(
          "UPDATE discrete.derived_parameters SET active=false WHERE parameter_id=1149"
     )
     expect_length(auto(1149), 0L)
     expect_equal(auto(15), 1.5)
     run(
          "UPDATE discrete.derived_parameters SET active=true WHERE parameter_id=1149"
     )
     expect_equal(auto(15), 1.404 / 2.5114)
     run("SAVEPOINT cycle")
     expect_error(
          run(
               "UPDATE discrete.derived_parameter_inputs SET input_parameter_id=15
                    WHERE parameter_id=1149 AND input_parameter_id=1061"
          ),
          "Circular dependency"
     )
     suppressWarnings(run("ROLLBACK TO cycle"))
     run(
          "UPDATE discrete.results SET endpoint_ph=4.2 WHERE sample_id=2 AND parameter_id=92"
     )
     expect_length(auto(1148), 0L)
     expect_equal(auto(15), 1.5)
     run(
          "DELETE FROM discrete.results WHERE sample_id=2 AND parameter_id=1149 AND derived_from IS NULL"
     )
     expect_length(auto(15), 0L)
     expect_length(auto(1255), 0L)
     expect_equal(auto(1149), 2.5114)
     run(
          "UPDATE discrete.results SET endpoint_ph=4.5 WHERE sample_id=2 AND parameter_id=92"
     )
     expect_equal(auto(15), 1.404 / 2.5114)
     run("DELETE FROM discrete.results WHERE sample_id=2 AND parameter_id=1061")
     expect_length(auto(15), 0L)
     expect_length(auto(1149), 0L)
     expect_equal(
          query(
               "SELECT result FROM discrete.results WHERE sample_id=2 AND parameter_id=1255"
          )$result,
          -19
     )
})

test_that("matrix selection and duplicate policies isolate inputs and retain provenance", {
     con <- connect_test()
     on.exit(cleanup_postgres_session(con), add = TRUE)
     query <- function(sql) DBI::dbGetQuery(con, sql)
     run <- function(sql) DBI::dbExecute(con, sql)
     skip_if_not(
          query(
               "SELECT to_regclass('discrete.derived_parameters') IS NOT NULL ok"
          )$ok,
          "Requires patch 79"
     )
     DBI::dbBegin(con)
     on.exit(DBI::dbRollback(con), add = TRUE, after = FALSE)
     run("SET LOCAL search_path = public, discrete, continuous, audit")
     id <- query(
          "SELECT parameter_id FROM public.parameters
                  WHERE param_name='nonylphenol, toxicity equivalents'"
     )$parameter_id
     outputs <- function() {
          query(sprintf(
               "SELECT matrix_state_id,result,cardinality(derived_from) AS n,share_with::text AS shares
                FROM discrete.results WHERE parameter_id=%d AND sample_id=1 ORDER BY matrix_state_id",
               id
          ))
     }
     run("SAVEPOINT incompatible")
     expect_error(
          run(sprintf(
               "INSERT INTO discrete.derived_parameter_matrices VALUES (%d,2)",
               id
          )),
          "incompatible"
     )
     suppressWarnings(run("ROLLBACK TO incompatible"))
     # Give the test formula compatible solid units without changing the seed.
     run(sprintf(
          "UPDATE discrete.derived_parameters SET active=false WHERE parameter_id=%d",
          id
     ))
     run(sprintf(
          "UPDATE public.parameters SET solid_unit_id=liquid_unit_id
           WHERE parameter_id IN (522,249,250,251,252,523,%d)",
          id
     ))
     run(sprintf(
          "UPDATE discrete.derived_parameters SET active=true WHERE parameter_id=%d",
          id
     ))
     run(
          "INSERT INTO discrete.results(sample_id,parameter_id,result_type_id,matrix_state_id,
                                        result,analysis_datetime,share_with)
           VALUES (1,522,2,1,4,NULL,'{public_reader}'),(1,522,2,2,10,NULL,'{public_reader}'),
                  (1,523,2,2,2,NULL,'{public_reader}'),(1,523,2,2,6,now(),NULL)"
     )
     expect_equal(outputs()$result, 4)
     run(sprintf(
          "INSERT INTO discrete.derived_parameter_matrices VALUES (%d,2)",
          id
     ))
     expect_equal(outputs()$result, 4)
     for (policy in c("mean", "min", "max")) {
          run(sprintf(
               "UPDATE discrete.derived_parameters SET duplicate_policy='%s' WHERE parameter_id=%d",
               policy,
               id
          ))
          x <- outputs()
          expect_equal(x$matrix_state_id, 1:2)
          expect_equal(
               x$result,
               c(4, switch(policy, mean = 12, min = 11, max = 13))
          )
          expect_equal(x$n, c(1L, 3L))
          expect_equal(x$shares, c("{public_reader}", NA_character_))
     }
     run(
          "UPDATE discrete.results SET grade_type_id=5
          WHERE sample_id=1 AND parameter_id=523 AND analysis_datetime IS NOT NULL"
     )
     expect_equal(outputs()$result, c(4, 11))
     expect_equal(outputs()$n, c(1L, 2L))
     run(sprintf(
          "DELETE FROM discrete.derived_parameter_matrices
                  WHERE parameter_id=%d AND matrix_state_id=1",
          id
     ))
     expect_equal(outputs()$matrix_state_id, 2L)
     expect_error(
          run(sprintf(
               "DELETE FROM discrete.derived_parameter_matrices WHERE parameter_id=%d",
               id
          )),
          "incompatible"
     )
})

test_that("extended ion results track eligible extra ions independently of the fixed suite", {
     con <- connect_test()
     on.exit(cleanup_postgres_session(con), add = TRUE)
     query <- function(sql) DBI::dbGetQuery(con, sql)
     run <- function(sql) DBI::dbExecute(con, sql)
     skip_if_not(
          query(
               "SELECT to_regclass('discrete.derived_parameters') IS NOT NULL ok"
          )$ok,
          "Requires patch 79"
     )
     DBI::dbBegin(con)
     on.exit(DBI::dbRollback(con), add = TRUE, after = FALSE)
     run("SET LOCAL search_path = public, discrete, continuous, audit")
     extended <- function() {
          query(
               "SELECT param_name,result,cardinality(derived_from) AS n,share_with IS NULL AS private
                 FROM discrete.results JOIN public.parameters USING(parameter_id)
                 WHERE sample_id=2 AND param_name LIKE '%, extended' AND derived_from IS NOT NULL
                 ORDER BY param_name"
          )
     }
     run(
          "INSERT INTO discrete.results(sample_id,parameter_id,result_type_id,matrix_state_id,
            sample_fraction_id,result,reporting_basis_id,endpoint_mode,endpoint_ph)
           VALUES (2,1061,2,1,5,10,NULL,NULL,NULL),(2,1103,2,1,5,10,NULL,NULL,NULL),
            (2,1113,2,1,5,10,NULL,NULL,NULL),(2,1129,2,1,5,10,NULL,NULL,NULL),
            (2,1069,2,1,5,10,NULL,NULL,NULL),(2,1131,2,1,5,10,NULL,NULL,NULL),
            (2,1036,2,1,5,10,14,NULL,NULL),(2,92,2,1,19,10,3,'fixed',4.5),
            (2,1032,2,1,5,1,14,NULL,NULL),(2,1037,2,1,5,1,14,NULL,NULL),
            (2,1052,2,1,5,1,NULL,NULL,NULL),(2,1058,2,1,NULL,1,NULL,NULL,NULL),
            (2,1082,2,1,5,1,NULL,NULL,NULL),(2,1101,2,1,5,1,NULL,NULL,NULL),
            (2,1130,2,1,5,1,NULL,NULL,NULL)"
     )
     anions <- 1.404 + 0.05264 + 0.01252 + 0.07139
     cations <- 2.0124 + 0.14409 + 0.02283 + 0.01456 + 0.07139
     x <- extended()
     expect_equal(
          x$param_name,
          c(
               "anion/cation ratio, extended",
               "ion balance, extended",
               "sum of anions, extended",
               "sum of cations, extended"
          )
     )
     expect_equal(
          x$result,
          c(
               anions / cations,
               100 * (cations - anions) / (cations + anions),
               anions,
               cations
          )
     )
     expect_equal(x$n, c(2L, 2L, 7L, 8L))
     expect_equal(
          query(
               "SELECT result FROM discrete.results WHERE sample_id=2
                         AND parameter_id IN (1148,1149) ORDER BY parameter_id"
          )$result,
          c(1.404, 2.0124)
     )
     run(
          "UPDATE discrete.results SET share_with=NULL WHERE sample_id=2 AND parameter_id=1082"
     )
     expect_equal(extended()$private, c(TRUE, TRUE, TRUE, FALSE))
     run(
          "UPDATE discrete.results SET result=NULL,result_condition_id=1,result_condition_value=0.1
          WHERE sample_id=2 AND parameter_id=1082"
     )
     expect_equal(extended()$result[3], anions - 0.05264)
     expect_false(any(extended()$private))
     run(
          "UPDATE discrete.results SET grade_type_id=5 WHERE sample_id=2 AND parameter_id=1101"
     )
     expect_equal(extended()$result[4], cations - 0.14409)
     run(
          "DELETE FROM discrete.results WHERE sample_id=2
          AND parameter_id IN (1032,1037,1052,1058,1082,1101,1130)"
     )
     # Combined ammonia/ammonium and unspeciated metals are not ionic inputs.
     run(
          "INSERT INTO discrete.results(sample_id,parameter_id,result_type_id,matrix_state_id,
                                       sample_fraction_id,result,reporting_basis_id)
          VALUES (2,1031,2,1,5,100,14),(2,1098,2,1,5,100,NULL),(2,1104,2,1,5,100,NULL)"
     )
     expect_equal(extended()$result[3:4], c(1.404, 2.0124))
     expect_equal(extended()$n[3:4], c(4L, 4L))
     run("DELETE FROM discrete.results WHERE sample_id=2 AND parameter_id=1061")
     expect_equal(extended()$param_name, "sum of anions, extended")
     expect_error(
          run(
               "INSERT INTO discrete.results(sample_id,parameter_id,result_type_id,matrix_state_id,result)
                       SELECT 2,parameter_id,2,1,7 FROM public.parameters
                       WHERE param_name='ion balance, extended'"
          ),
          "Direct entry"
     )
})
