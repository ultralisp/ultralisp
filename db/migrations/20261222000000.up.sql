CREATE TABLE reblocks_session (
    id TEXT PRIMARY KEY,
    session_data TEXT NOT NULL,
    created_at TIMESTAMPTZ NOT NULL DEFAULT NOW(),
    expires_at TIMESTAMPTZ NOT NULL
);

CREATE INDEX reblocks_session_expires_idx ON reblocks_session (expires_at);
