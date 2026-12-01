-- Recuperação de senha: cada usuário tem no máximo um token ativo.
-- Só o hash SHA-256 do token é guardado; o token em si vai apenas no link enviado.
ALTER TABLE users ADD COLUMN password_reset_token_hash TEXT DEFAULT NULL;
ALTER TABLE users ADD COLUMN password_reset_expires_at TIMESTAMP WITH TIME ZONE DEFAULT NULL;
CREATE UNIQUE INDEX users_password_reset_token_hash_index ON users (password_reset_token_hash);
