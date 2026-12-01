module Web.Controller.PasswordResets where

import Web.Controller.Prelude
import Web.View.PasswordResets.New
import Web.View.PasswordResets.Edit
import Application.UseCase.RecuperarSenha
import Web.Mail.PasswordResets.RecuperarSenha
import IHP.Mail (sendMail)
import Control.Exception (try, SomeException, displayException)

-- Recuperação de senha ("Esqueci minha senha"). Aberto a visitantes: quem
-- esqueceu a senha não está logado. As regras ficam no caso de uso
-- RecuperarSenha; aqui só são ligadas as portas ao banco, ao relógio e ao log.
instance Controller PasswordResetsController where
    action NewPasswordResetAction = render NewView { email = "" }

    action CreatePasswordResetAction = do
        let email = param @Text "email"
        let portas = PortasSolicitacao
                { buscarPorEmail = \e -> query @User
                    |> filterWhereCaseInsensitive (#email, e)
                    |> fetchOneOrNothing
                , gerarToken = gerarTokenRecuperacao
                , agora = getCurrentTime
                , salvarToken = \user hash expiraEm -> do
                    user
                        |> set #passwordResetTokenHash (Just hash)
                        |> set #passwordResetExpiresAt (Just expiraEm)
                        |> updateRecord
                    pure ()
                , enviarLink = \user token -> enviarLinkDeRecuperacao user (urlTo EditPasswordResetAction { token })
                }
        resultado <- tentar "recuperacao de senha" (solicitarRecuperacao portas email)
        case resultado of
            Left mensagem -> do
                setErrorMessage mensagem
                render NewView { email }
            Right () -> do
                -- Mesma resposta exista ou não a conta (não revela quais e-mails estão cadastrados).
                logAuthInfo ("recuperação de senha solicitada para " <> email)
                setSuccessMessage "Se existir uma conta com esse e-mail, enviamos um link para criar uma nova senha. O link vale por 1 hora."
                redirectTo NewSessionAction

    action EditPasswordResetAction { token } = do
        resultado <- tentar "recuperacao de senha" (conferirToken portasRedefinicaoSemHash token)
        case resultado of
            Left mensagem -> do
                setErrorMessage mensagem
                redirectTo NewSessionAction
            Right Nothing -> linkInvalido
            Right (Just _) -> render EditView { token }

    action UpdatePasswordResetAction = do
        config <- carregarAuthConfig
        let dados = NovaSenha
                { token       = param "token"
                , senha       = param "password"
                , confirmacao = param "passwordConfirmation"
                }
        let portas = portasRedefinicaoSemHash { gerarHash = gerarHashSenha config }
        resultado <- tentar "recuperacao de senha" (redefinirSenha config portas dados)
        case resultado of
            Left mensagem -> do
                setErrorMessage mensagem
                render EditView { token = dados.token }
            Right (Left TokenInvalidoOuExpirado) -> linkInvalido
            Right (Left erro) -> do
                setErrorMessage (mensagemErroRedefinicao erro)
                render EditView { token = dados.token }
            Right (Right user) -> do
                logAuthInfo ("senha redefinida por recuperação: " <> user.email)
                setSuccessMessage "Senha alterada. Entre com a nova senha."
                redirectTo NewSessionAction

-- Portas da redefinição ligadas ao banco. 'gerarHash' depende da config do
-- bcrypt, então é preenchido na action que grava a senha.
portasRedefinicaoSemHash :: (?modelContext :: ModelContext) => PortasRedefinicao IO
portasRedefinicaoSemHash = PortasRedefinicao
    { buscarPorHashDoToken = \hash -> query @User
        |> filterWhere (#passwordResetTokenHash, Just hash)
        |> fetchOneOrNothing
    , agora = getCurrentTime
    , gerarHash = \_ -> fail "gerarHash não configurado"
    , salvarSenha = \user hash -> user
        |> set #passwordHash hash
        |> set #passwordResetTokenHash Nothing  -- link de uso único
        |> set #passwordResetExpiresAt Nothing
        |> set #failedLoginAttempts 0           -- quem provou ser dono do e-mail
        |> set #lockedAt Nothing                -- tem a conta desbloqueada
        |> updateRecord
    }

linkInvalido :: (?context :: ControllerContext, ?request :: Request, ?respond :: Respond) => IO ResponseReceived
linkInvalido = do
    setErrorMessage (mensagemErroRedefinicao TokenInvalidoOuExpirado)
    redirectTo NewPasswordResetAction

-- Porta de envio do link: manda o e-mail RecuperarSenhaMail pelo servidor SMTP
-- configurado em Config/Config.hs (em desenvolvimento, o sandbox do Mailtrap).
-- Uma falha no envio vai para o log e NÃO muda a resposta da tela: se mudasse,
-- a mensagem de erro só apareceria para e-mails cadastrados e revelaria quais são.
-- O link nunca é escrito no log, porque dá acesso à conta.
enviarLinkDeRecuperacao :: (?context :: ControllerContext) => User -> Text -> IO ()
enviarLinkDeRecuperacao user link = do
    resultado <- try (sendMail RecuperarSenhaMail { user, link })
    case resultado of
        Right () -> logAuthInfo ("e-mail de recuperação de senha enviado para " <> user.email)
        Left (erro :: SomeException) ->
            logAuthError ("falha ao enviar o e-mail de recuperação para " <> user.email <> ": " <> cs (displayException erro))
