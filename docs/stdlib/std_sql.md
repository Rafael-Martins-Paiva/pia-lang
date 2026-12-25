# std_sql

Checked Pia contract for `stdlib/std_sql.pia`.

## SqlError

```pia
SqlError
```

Typed SQL errors (ADR 0007 section 2). SQLite's own messages
are preserved verbatim in Other.

## SqlParam

```pia
SqlParam
```

One typed SQL parameter: SqlText, SqlInt, SqlReal, or SqlNull.

## execute

```pia
(str, std_sql::SqlQuery) -> result[int, std_sql::SqlError]
```

Execute a prepared statement against the SQLite database at
`db_path` (created when missing). Returns the number of rows
changed by INSERT/UPDATE/DELETE (0 for DDL/SELECT). Parameters
bind as TEXT; SQLite column affinity applies storage conversion.
Execute against the SQLite file at db_path; Ok(rows changed). SQLite messages come back as Other(SqlError).

## execute_typed

```pia
(str, std_sql::TypedSqlQuery) -> result[int, std_sql::SqlError]
```

Typed variant: parameters bind with their SQLite storage types
(INTEGER/REAL/TEXT/NULL) instead of TEXT.
execute for typed params (storage types preserved).

## prepare

```pia
(str, list[str]) -> result[std_sql::SqlQuery, std_sql::SqlError]
```

Validate a single statement template with ? placeholders and bind TEXT params. Placeholder/statement errors are Err(SqlError).

## prepare_typed

```pia
(str, list[std_sql::SqlParam]) -> result[std_sql::TypedSqlQuery, std_sql::SqlError]
```

Like prepare, but params keep their SQLite storage types (SqlText/SqlInt/SqlReal/SqlNull).

## query

```pia
(str, std_sql::SqlQuery) -> result[list[list[str]], std_sql::SqlError]
```

Run a prepared statement and collect every row as TEXT cells
(numbers render via sqlite3_column_text; SQL NULL becomes "").
Run a query and collect all rows as TEXT cells (SQL NULL becomes "").

## query_typed

```pia
(str, std_sql::TypedSqlQuery) -> result[list[list[str]], std_sql::SqlError]
```

query for typed params (storage types preserved).

## sql_error_text

```pia
(std_sql::SqlError) -> str
```

Canonical message for a SqlError (Other passes the SQLite message through).

## SqlQuery

```pia
SqlQuery
```

A validated template plus TEXT parameters, ready to execute/query.

## TypedSqlQuery

```pia
TypedSqlQuery
```

A validated template plus typed SqlParam parameters.

## Contract

```json
{"schema_version":"0.1","module":{"name":"std_sql","version":"0.1.0","origin":"stdlib/std_sql.pia","package":null,"hash":"sha256:991a2d2ebf7c86ae4005a0c45ccecd9ab91a358f0e132f8fba2c94d43a4b7588","provenance_signature":null,"trust_root":null,"allowlist":[],"policy":{"no_expose_all":false,"no_expose_all_in_release":false,"require_trusted_imports":false,"no_ambient_capabilities":false,"no_dynamic_eval":false,"extra":[]}},"module_cap_ceiling":[],"module_effects":[],"module_privileges":[{"name":"db.execute","params":[]}],"trust":[],"exposed_items":[{"kind":"enum","name":"SqlError","type_signature":"SqlError","type_params":[],"type_param_constraints":[],"linear":false,"derive":["show","eq"],"fields":[],"constructors":[{"name":"InvalidTemplate","params":[],"exposed":true},{"name":"MultipleStatements","params":[],"exposed":true},{"name":"CommentsNotAllowed","params":[],"exposed":true},{"name":"PlaceholderMismatch","params":[],"exposed":true},{"name":"Other","params":[{"name":"message","type":{"kind":"str"}}],"exposed":true}],"origin":"stdlib/std_sql.pia","hash":"sha256:991a2d2ebf7c86ae4005a0c45ccecd9ab91a358f0e132f8fba2c94d43a4b7588"},{"kind":"enum","name":"SqlParam","type_signature":"SqlParam","type_params":[],"type_param_constraints":[],"linear":false,"derive":[],"fields":[],"constructors":[{"name":"SqlText","params":[{"name":"value","type":{"kind":"str"}}],"exposed":true},{"name":"SqlInt","params":[{"name":"value","type":{"kind":"int"}}],"exposed":true},{"name":"SqlReal","params":[{"name":"value","type":{"kind":"float"}}],"exposed":true},{"name":"SqlNull","params":[],"exposed":true}],"origin":"stdlib/std_sql.pia","hash":"sha256:991a2d2ebf7c86ae4005a0c45ccecd9ab91a358f0e132f8fba2c94d43a4b7588"},{"kind":"function","name":"execute","extern":null,"type_signature":"(str, std_sql::SqlQuery) -> result[int, std_sql::SqlError]","return_type":{"kind":"result","ok":{"kind":"int"},"error":{"kind":"named","name":"std_sql::SqlError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"db_path","type":{"kind":"str"},"has_default":false,"default":null},{"name":"query","type":{"kind":"named","name":"std_sql::SqlQuery","args":[]},"has_default":false,"default":null}],"required_cap":["db"],"caller_required_cap":["db"],"module_cap_ceiling":[],"effects":["db"],"caller_required_effect":["db"],"effect_module_ceiling":[],"privileges":[{"name":"db.execute","params":[]}],"caller_required_privileges":[{"name":"db.execute","params":[]}],"module_privilege_ceiling":[{"name":"db.execute","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_sql.pia","hash":"sha256:991a2d2ebf7c86ae4005a0c45ccecd9ab91a358f0e132f8fba2c94d43a4b7588"},{"kind":"function","name":"execute_typed","extern":null,"type_signature":"(str, std_sql::TypedSqlQuery) -> result[int, std_sql::SqlError]","return_type":{"kind":"result","ok":{"kind":"int"},"error":{"kind":"named","name":"std_sql::SqlError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"db_path","type":{"kind":"str"},"has_default":false,"default":null},{"name":"query","type":{"kind":"named","name":"std_sql::TypedSqlQuery","args":[]},"has_default":false,"default":null}],"required_cap":["db"],"caller_required_cap":["db"],"module_cap_ceiling":[],"effects":["db"],"caller_required_effect":["db"],"effect_module_ceiling":[],"privileges":[{"name":"db.execute","params":[]}],"caller_required_privileges":[{"name":"db.execute","params":[]}],"module_privilege_ceiling":[{"name":"db.execute","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_sql.pia","hash":"sha256:991a2d2ebf7c86ae4005a0c45ccecd9ab91a358f0e132f8fba2c94d43a4b7588"},{"kind":"function","name":"prepare","extern":null,"type_signature":"(str, list[str]) -> result[std_sql::SqlQuery, std_sql::SqlError]","return_type":{"kind":"result","ok":{"kind":"named","name":"std_sql::SqlQuery","args":[]},"error":{"kind":"named","name":"std_sql::SqlError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"template","type":{"kind":"str"},"has_default":false,"default":null},{"name":"params","type":{"kind":"list","element":{"kind":"str"}},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":[],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[{"name":"db.execute","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_sql.pia","hash":"sha256:991a2d2ebf7c86ae4005a0c45ccecd9ab91a358f0e132f8fba2c94d43a4b7588"},{"kind":"function","name":"prepare_typed","extern":null,"type_signature":"(str, list[std_sql::SqlParam]) -> result[std_sql::TypedSqlQuery, std_sql::SqlError]","return_type":{"kind":"result","ok":{"kind":"named","name":"std_sql::TypedSqlQuery","args":[]},"error":{"kind":"named","name":"std_sql::SqlError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"template","type":{"kind":"str"},"has_default":false,"default":null},{"name":"params","type":{"kind":"list","element":{"kind":"named","name":"std_sql::SqlParam","args":[]}},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":[],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[{"name":"db.execute","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_sql.pia","hash":"sha256:991a2d2ebf7c86ae4005a0c45ccecd9ab91a358f0e132f8fba2c94d43a4b7588"},{"kind":"function","name":"query","extern":null,"type_signature":"(str, std_sql::SqlQuery) -> result[list[list[str]], std_sql::SqlError]","return_type":{"kind":"result","ok":{"kind":"list","element":{"kind":"list","element":{"kind":"str"}}},"error":{"kind":"named","name":"std_sql::SqlError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"db_path","type":{"kind":"str"},"has_default":false,"default":null},{"name":"query","type":{"kind":"named","name":"std_sql::SqlQuery","args":[]},"has_default":false,"default":null}],"required_cap":["db"],"caller_required_cap":["db"],"module_cap_ceiling":[],"effects":["db"],"caller_required_effect":["db"],"effect_module_ceiling":[],"privileges":[{"name":"db.execute","params":[]}],"caller_required_privileges":[{"name":"db.execute","params":[]}],"module_privilege_ceiling":[{"name":"db.execute","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_sql.pia","hash":"sha256:991a2d2ebf7c86ae4005a0c45ccecd9ab91a358f0e132f8fba2c94d43a4b7588"},{"kind":"function","name":"query_typed","extern":null,"type_signature":"(str, std_sql::TypedSqlQuery) -> result[list[list[str]], std_sql::SqlError]","return_type":{"kind":"result","ok":{"kind":"list","element":{"kind":"list","element":{"kind":"str"}}},"error":{"kind":"named","name":"std_sql::SqlError","args":[]}},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"db_path","type":{"kind":"str"},"has_default":false,"default":null},{"name":"query","type":{"kind":"named","name":"std_sql::TypedSqlQuery","args":[]},"has_default":false,"default":null}],"required_cap":["db"],"caller_required_cap":["db"],"module_cap_ceiling":[],"effects":["db"],"caller_required_effect":["db"],"effect_module_ceiling":[],"privileges":[{"name":"db.execute","params":[]}],"caller_required_privileges":[{"name":"db.execute","params":[]}],"module_privilege_ceiling":[{"name":"db.execute","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_sql.pia","hash":"sha256:991a2d2ebf7c86ae4005a0c45ccecd9ab91a358f0e132f8fba2c94d43a4b7588"},{"kind":"function","name":"sql_error_text","extern":null,"type_signature":"(std_sql::SqlError) -> str","return_type":{"kind":"str"},"type_params":[],"lifetime_params":[],"lifetime_bounds":[],"type_param_constraints":[],"params":[{"name":"error","type":{"kind":"named","name":"std_sql::SqlError","args":[]},"has_default":false,"default":null}],"required_cap":[],"caller_required_cap":[],"module_cap_ceiling":[],"effects":[],"caller_required_effect":[],"effect_module_ceiling":[],"privileges":[],"caller_required_privileges":[],"module_privilege_ceiling":[{"name":"db.execute","params":[]}],"trust":[],"trust_inherited":true,"data":{"output":["public"],"input":["public"]},"origin":"stdlib/std_sql.pia","hash":"sha256:991a2d2ebf7c86ae4005a0c45ccecd9ab91a358f0e132f8fba2c94d43a4b7588"},{"kind":"record","name":"SqlQuery","type_signature":"SqlQuery","type_params":[],"type_param_constraints":[],"linear":false,"derive":[],"fields":[{"name":"sql","type":{"kind":"named","name":"TrustedSqlString","args":[]},"exposed":true,"has_default":false,"default":null},{"name":"params","type":{"kind":"list","element":{"kind":"str"}},"exposed":true,"has_default":false,"default":null}],"constructors":[{"name":"SqlQuery","params":[{"name":"sql","type":{"kind":"named","name":"TrustedSqlString","args":[]},"has_default":false,"default":null},{"name":"params","type":{"kind":"list","element":{"kind":"str"}},"has_default":false,"default":null}],"exposed":true}],"origin":"stdlib/std_sql.pia","hash":"sha256:991a2d2ebf7c86ae4005a0c45ccecd9ab91a358f0e132f8fba2c94d43a4b7588"},{"kind":"record","name":"TypedSqlQuery","type_signature":"TypedSqlQuery","type_params":[],"type_param_constraints":[],"linear":false,"derive":[],"fields":[{"name":"sql","type":{"kind":"named","name":"TrustedSqlString","args":[]},"exposed":true,"has_default":false,"default":null},{"name":"params","type":{"kind":"list","element":{"kind":"named","name":"std_sql::SqlParam","args":[]}},"exposed":true,"has_default":false,"default":null}],"constructors":[{"name":"TypedSqlQuery","params":[{"name":"sql","type":{"kind":"named","name":"TrustedSqlString","args":[]},"has_default":false,"default":null},{"name":"params","type":{"kind":"list","element":{"kind":"named","name":"std_sql::SqlParam","args":[]}},"has_default":false,"default":null}],"exposed":true}],"origin":"stdlib/std_sql.pia","hash":"sha256:991a2d2ebf7c86ae4005a0c45ccecd9ab91a358f0e132f8fba2c94d43a4b7588"}],"dependencies":["std_sql::SqlError","std_sql::SqlParam","std_sql::SqlQuery","std_sql::TypedSqlQuery"],"expose_list":["SqlError","InvalidTemplate","MultipleStatements","CommentsNotAllowed","PlaceholderMismatch","Other","sql_error_text","SqlQuery","prepare","execute","query","SqlParam","SqlText","SqlInt","SqlReal","SqlNull","TypedSqlQuery","prepare_typed","execute_typed","query_typed"],"confirm":[]}
```
