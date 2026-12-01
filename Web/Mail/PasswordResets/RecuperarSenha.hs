module Web.Mail.PasswordResets.RecuperarSenha where

import Web.View.Prelude hiding (html)
import IHP.MailPrelude
import qualified Data.Text as Text
import IHP.ControllerSupport (getAppConfig)

-- E-mail com o link de recuperação de senha.
-- O link (com o token em texto puro) só existe aqui e no banco fica apenas o hash.
data RecuperarSenhaMail = RecuperarSenhaMail
    { user :: User
    , link :: Text
    }

instance BuildMail RecuperarSenhaMail where
    subject = "Recuperação de senha — " <> nomeDoSistema

    to RecuperarSenhaMail { .. } = Address
        { addressName  = Just user.name
        , addressEmail = user.email
        }

    -- Remetente configurável pela variável MAIL_FROM (ver Config/Config.hs).
    from = Address
        { addressName  = Just nomeDoSistema
        , addressEmail = remetente
        }
      where RemetenteEmail remetente = getAppConfig @RemetenteEmail

    html RecuperarSenhaMail { .. } = [hsx|
        <p>Olá, {user.name}!</p>
        <p>Recebemos um pedido para redefinir a senha da sua conta no {nomeDoSistema}.</p>
        <p><a href={link}>Clique aqui para criar uma nova senha</a></p>
        <p>Se o botão não funcionar, copie e cole este endereço no navegador:<br/>{link}</p>
        <p>O link vale por 1 hora e só pode ser usado uma vez.</p>
        <p>Se não foi você que pediu, ignore este e-mail: a sua senha atual continua valendo.</p>
    |]

    text RecuperarSenhaMail { .. } = Text.unlines
        [ "Olá, " <> user.name <> "!"
        , ""
        , "Recebemos um pedido para redefinir a senha da sua conta no " <> nomeDoSistema <> "."
        , "Para criar uma nova senha, abra o endereço abaixo:"
        , ""
        , link
        , ""
        , "O link vale por 1 hora e só pode ser usado uma vez."
        , "Se não foi você que pediu, ignore este e-mail: a sua senha atual continua valendo."
        ]
