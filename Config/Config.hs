module Config where

import IHP.Prelude
import IHP.Environment
import IHP.FrameworkConfig
import IHP.LoginSupport.Middleware
import IHP.EnvVar (envOrDefault, envOrNothing)
import IHP.Mail.Types (MailServer (..), SMTPEncryption (STARTTLS))
import Generated.Types
import Web.Types (RemetenteEmail (..)) -- também traz a instância CurrentUserRecord = User

config :: ConfigBuilder
config = do
    -- See https://ihp.digitallyinduced.com/Guide/config.html
    -- for what you can do here

    -- Carrega o usuário logado (currentUser) em cada requisição
    option $ AuthMiddleware (authMiddleware @User)

    -- E-mail (recuperação de senha) por SMTP. Em desenvolvimento, o .envrc aponta
    -- para o sandbox do Mailtrap, que captura as mensagens sem entregá-las a
    -- ninguém. Usuário e senha da inbox ficam no .env (fora do git).
    -- Sem SMTP_HOST, nenhum servidor é configurado e o envio falha com log de erro.
    smtpHost <- envOrNothing "SMTP_HOST"
    forM_ smtpHost \servidor -> do
        porta        <- envOrDefault "SMTP_PORT" 2525
        criptografia <- envOrDefault "SMTP_ENCRYPTION" STARTTLS
        usuario      <- envOrNothing "SMTP_USER"
        senha        <- envOrNothing "SMTP_PASSWORD"
        option SMTP
            { host        = servidor
            , port        = porta
            , credentials = (,) <$> usuario <*> senha
            , encryption  = criptografia
            }

    remetente <- envOrDefault "MAIL_FROM" "nao-responda@schoolcontrol.dev"
    option (RemetenteEmail remetente)
