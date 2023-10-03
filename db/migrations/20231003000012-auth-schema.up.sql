CREATE SCHEMA auth;
--;;
CREATE TABLE auth.role (
    name   text  PRIMARY KEY,
    grants jsonb NOT NULL
);
--;;
CREATE TABLE auth.token (
    token text   PRIMARY KEY,
    roles text[] NOT NULL
);
