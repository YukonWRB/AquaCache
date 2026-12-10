# Patch 77: private saved input sets for AquaLink.
# Source with a postgres connection named con. Rename to patch_77.R to
# include it in AquaCache's numbered patch discovery.
# owner_role is local to this PostgreSQL cluster. Exclude table data from
# logical clones, or export by login and resolve the owners in the new cluster.
local({
  is_postgres <- DBI::dbGetQuery(
    con,
    "SELECT session_user = 'postgres' AND current_user = 'postgres' AS allowed"
  )$allowed
  if (!isTRUE(is_postgres)) {
    stop("Patch 77 requires a postgres connection.")
  }
  if (AquaCache::dbTransCheck(con)) {
    stop("Finish the current transaction before applying Patch 77.")
  }

  changed <- DBI::dbWithTransaction(con, {
    DBI::dbExecute(con, "SET LOCAL lock_timeout = '5s'")
    last_patch <- DBI::dbGetQuery(
      con,
      "SELECT version FROM information.version_info
       WHERE item = 'Last patch number' FOR UPDATE"
    )$version
    if (length(last_patch) != 1L || !last_patch %in% c("76", "77")) {
      stop("Patch 77 requires a database at Patch 76.")
    }
    if (last_patch == "76") {
      DBI::dbExecute(
        con,
        r"---(
CREATE TABLE IF NOT EXISTS application.saved_input_sets (
  set_id bigint GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  owner_role oid NOT NULL,
  module_key text NOT NULL CHECK (module_key ~ '^[a-z][a-z0-9_]{0,63}$'),
  set_name text NOT NULL CHECK (
    char_length(set_name) BETWEEN 1 AND 100 AND set_name = btrim(set_name)
  ),
  fields jsonb NOT NULL CHECK (
    jsonb_typeof(fields) = 'object' AND fields <> '{}'::jsonb
    AND octet_length(fields::text) <= 262144
  ),
  revision integer NOT NULL DEFAULT 1,
  created_at timestamptz NOT NULL DEFAULT now(),
  updated_at timestamptz NOT NULL DEFAULT now()
);

CREATE UNIQUE INDEX IF NOT EXISTS saved_input_sets_owner_module_name_idx
  ON application.saved_input_sets (owner_role, module_key, lower(set_name));

COMMENT ON TABLE application.saved_input_sets IS
  'Private AquaLink settings keyed by cluster-local login role OID and a stable module key. Access through the owner-checked functions.';

-- The app connects using each person's login. A session running under an
-- explicit different role must not act as its original login.
CREATE OR REPLACE FUNCTION application.saved_set_caller()
RETURNS oid LANGUAGE plpgsql STABLE
SET search_path = pg_catalog, pg_temp
AS $function$
DECLARE
  caller oid;
BEGIN
  SELECT r.oid INTO caller
  FROM pg_catalog.pg_roles r
  WHERE r.rolname = SESSION_USER
    AND r.rolcanlogin
    AND r.rolname <> 'public_reader'
    AND current_setting('role') IN ('none', SESSION_USER::text);

  IF caller IS NULL THEN
    RAISE EXCEPTION 'Saved sets require an authenticated AquaLink account'
      USING ERRCODE = '42501';
  END IF;
  RETURN caller;
END;
$function$;

CREATE OR REPLACE FUNCTION application.list_saved_input_sets(p_module text)
RETURNS TABLE (set_id bigint, set_name text, revision integer, updated_at timestamptz)
LANGUAGE plpgsql STABLE SECURITY DEFINER SET search_path = pg_catalog, pg_temp
AS $function$
DECLARE
  caller oid := application.saved_set_caller();
BEGIN
  RETURN QUERY
  SELECT s.set_id, s.set_name, s.revision, s.updated_at
  FROM application.saved_input_sets s
  WHERE s.owner_role = caller AND s.module_key = p_module
  ORDER BY lower(s.set_name), s.set_id;
END;
$function$;

CREATE OR REPLACE FUNCTION application.get_saved_input_set(p_module text, p_id bigint)
RETURNS TABLE (set_id bigint, set_name text, revision integer, fields jsonb)
LANGUAGE plpgsql STABLE SECURITY DEFINER SET search_path = pg_catalog, pg_temp
AS $function$
DECLARE
  caller oid := application.saved_set_caller();
BEGIN
  RETURN QUERY
  SELECT s.set_id, s.set_name, s.revision, s.fields
  FROM application.saved_input_sets s
  WHERE s.owner_role = caller
    AND s.module_key = p_module AND s.set_id = p_id;
END;
$function$;

CREATE OR REPLACE FUNCTION application.save_input_set(
  p_module text, p_id bigint, p_revision integer, p_name text, p_fields jsonb
)
RETURNS bigint LANGUAGE plpgsql SECURITY DEFINER SET search_path = pg_catalog, pg_temp
AS $function$
DECLARE
  caller oid := application.saved_set_caller();
  saved_id bigint;
BEGIN
  IF p_id IS NULL THEN
    INSERT INTO application.saved_input_sets (owner_role, module_key, set_name, fields)
    VALUES (caller, p_module, btrim(p_name), p_fields)
    RETURNING set_id INTO saved_id;
  ELSE
    UPDATE application.saved_input_sets
    SET set_name = btrim(p_name), fields = p_fields,
        revision = revision + 1, updated_at = now()
    WHERE owner_role = caller AND module_key = p_module
      AND set_id = p_id AND revision = p_revision
    RETURNING set_id INTO saved_id;
  END IF;
  RETURN saved_id;
END;
$function$;

CREATE OR REPLACE FUNCTION application.delete_saved_input_set(
  p_module text, p_id bigint, p_revision integer
)
RETURNS boolean LANGUAGE plpgsql SECURITY DEFINER SET search_path = pg_catalog, pg_temp
AS $function$
DECLARE
  caller oid := application.saved_set_caller();
BEGIN
  DELETE FROM application.saved_input_sets
  WHERE owner_role = caller AND module_key = p_module
    AND set_id = p_id AND revision = p_revision;
  RETURN FOUND;
END;
$function$;

-- The definer must own this patch's table and functions. Strip inherited
-- default object grants so normal login roles have only the function API.
DO $acl$
DECLARE
  object_grant record;
BEGIN
  FOR object_grant IN
    SELECT c.oid::regclass AS object_name, c.relkind,
           CASE WHEN a.grantee = 0 THEN 'PUBLIC' ELSE quote_ident(r.rolname) END AS grantee
    FROM pg_catalog.pg_class c
    CROSS JOIN LATERAL pg_catalog.aclexplode(c.relacl) a
    LEFT JOIN pg_catalog.pg_roles r ON r.oid = a.grantee
    WHERE c.oid IN ('application.saved_input_sets'::regclass,
                    'application.saved_input_sets_set_id_seq'::regclass)
      AND a.grantee <> c.relowner
    GROUP BY c.oid, c.relkind, a.grantee, r.rolname
  LOOP
    EXECUTE format('REVOKE ALL ON %s %s FROM %s',
      CASE WHEN object_grant.relkind = 'S' THEN 'SEQUENCE' ELSE 'TABLE' END,
      object_grant.object_name, object_grant.grantee);
  END LOOP;
END;
$acl$;

REVOKE ALL ON FUNCTION application.saved_set_caller() FROM PUBLIC;
GRANT EXECUTE ON FUNCTION application.list_saved_input_sets(text),
  application.get_saved_input_set(text, bigint),
  application.save_input_set(text, bigint, integer, text, jsonb),
  application.delete_saved_input_set(text, bigint, integer) TO PUBLIC;
)---",
        immediate = TRUE
      )
      DBI::dbExecute(
        con,
        "UPDATE information.version_info
         SET version = '77'
         WHERE item = 'Last patch number'"
      )
      DBI::dbExecute(
        con,
        "UPDATE information.version_info
         SET version = $1
         WHERE item = 'AquaCache R package used for last patch'",
        params = list(as.character(utils::packageVersion("AquaCache")))
      )
    }
    last_patch == "76"
  })

  if (changed) {
    message("Patch 77 applied: private saved input sets.")
  } else {
    message("Patch 77 is already applied.")
  }
})
