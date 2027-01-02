-- Initial schema for haskell-events
-- All tables created from scratch. Run on empty database.

CREATE TABLE events (
  id SERIAL PRIMARY KEY,
  title TEXT NOT NULL,
  date TEXT NOT NULL,
  place TEXT NOT NULL,
  category TEXT NOT NULL DEFAULT 'general'
);

CREATE TABLE users (
  id SERIAL PRIMARY KEY,
  email TEXT NOT NULL UNIQUE,
  password_hash TEXT NOT NULL,
  role TEXT NOT NULL DEFAULT 'attendee',
  verified BOOLEAN NOT NULL DEFAULT FALSE,
  created_at TIMESTAMP DEFAULT NOW()
);

CREATE TABLE sessions (
  token TEXT PRIMARY KEY,
  user_id INT NOT NULL REFERENCES users(id),
  expires_at TIMESTAMP NOT NULL
);

CREATE TABLE email_verifications (
  id SERIAL PRIMARY KEY,
  user_id INT NOT NULL REFERENCES users(id),
  token TEXT NOT NULL UNIQUE,
  created_at TIMESTAMP DEFAULT NOW()
);

CREATE TABLE passes (
  id SERIAL PRIMARY KEY,
  user_id INT REFERENCES users(id),
  pass_code TEXT UNIQUE,
  pass_type TEXT NOT NULL,
  total_classes INT NOT NULL,
  remaining_classes INT NOT NULL,
  created_at TIMESTAMP DEFAULT NOW()
);

CREATE TABLE orders (
  id SERIAL PRIMARY KEY,
  user_id INT REFERENCES users(id),
  pass_id INT REFERENCES passes(id),
  event_id INT NOT NULL REFERENCES events(id),
  created_at TIMESTAMP DEFAULT NOW()
);

-- Schema migration tracking table
CREATE TABLE IF NOT EXISTS schema_migrations (
  version TEXT PRIMARY KEY,
  applied_at TIMESTAMP DEFAULT NOW()
);
