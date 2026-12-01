{-# LANGUAGE NoFieldSelectors #-}
-- Recuperação de senha em duas etapas:
--
--   1. solicitarRecuperacao: o usuário informa o e-mail; se houver conta, gera
--      um token de uso único, guarda o hash dele com validade e envia o link.
--   2. redefinirSenha: o usuário abre o link e escolhe a nova senha; o token é
--      conferido (existe e não expirou), a senha passa pela política e o token
--      é descartado junto com o desbloqueio da conta.
--
-- Como em CadastrarAluno, os efeitos (banco, relógio, aleatoriedade, envio do
-- link) entram como um record de funções ("portas"), então o fluxo é testável
-- com portas falsas em State, sem banco.
module Application.UseCase.RecuperarSenha
    ( PortasSolicitacao (..)
    , solicitarRecuperacao
    , PortasRedefinicao (..)
    , NovaSenha (..)
    , ErroRedefinicao (..)
    , conferirToken
    , redefinirSenha
    , mensagemErroRedefinicao
    , validadeDoToken
    , expiracaoDoToken
    , tokenAindaValido
    ) where

import IHP.Prelude
import Generated.Types
import Application.Security (AuthConfig, ErroSenha, avaliarForcaSenha, mensagemDaSenha, hashDoToken)
import Data.Time.Clock (NominalDiffTime, addUTCTime)
import qualified Data.Text as Text

-- ---------------------------------------------------------------------------
-- Regras puras de validade do token
-- ---------------------------------------------------------------------------

-- O link vale por 1 hora.
validadeDoToken :: NominalDiffTime
validadeDoToken = 60 * 60

expiracaoDoToken :: UTCTime -> UTCTime
expiracaoDoToken = addUTCTime validadeDoToken

-- O token só vale se houver data de expiração e ela ainda estiver no futuro.
tokenAindaValido :: UTCTime -> User -> Bool
tokenAindaValido agora user = maybe False (agora <) user.passwordResetExpiresAt


-- ---------------------------------------------------------------------------
-- Etapa 1: pedir o link
-- ---------------------------------------------------------------------------

data PortasSolicitacao m = PortasSolicitacao
    { buscarPorEmail :: Text -> m (Maybe User)
    , gerarToken     :: m Text
    , agora          :: m UTCTime
    , salvarToken    :: User -> Text -> UTCTime -> m ()  -- usuário, hash do token, expira em
    , enviarLink     :: User -> Text -> m ()             -- usuário, token em texto puro
    }

-- Não devolve se o e-mail existe: o controller mostra sempre a mesma mensagem,
-- para que a tela não sirva para descobrir quais e-mails têm conta.
-- Um novo pedido substitui o token anterior (só o último link vale).
solicitarRecuperacao :: Monad m => PortasSolicitacao m -> Text -> m ()
solicitarRecuperacao portas email = do
    encontrado <- portas.buscarPorEmail (Text.strip email)
    forM_ encontrado \user -> do
        token    <- portas.gerarToken
        instante <- portas.agora
        portas.salvarToken user (hashDoToken token) (expiracaoDoToken instante)
        portas.enviarLink user token


-- ---------------------------------------------------------------------------
-- Etapa 2: definir a nova senha
-- ---------------------------------------------------------------------------

data NovaSenha = NovaSenha
    { token       :: Text
    , senha       :: Text
    , confirmacao :: Text
    } deriving (Eq, Show)

data ErroRedefinicao
    = TokenInvalidoOuExpirado
    | SenhasDiferentes
    | SenhaFraca ErroSenha
    deriving (Eq, Show)

data PortasRedefinicao m = PortasRedefinicao
    { buscarPorHashDoToken :: Text -> m (Maybe User)
    , agora                :: m UTCTime
    , gerarHash            :: Text -> m Text
    , salvarSenha          :: User -> Text -> m User  -- grava o hash, descarta o token e desbloqueia
    }

-- Usuário dono do token, se o token existir e ainda estiver no prazo.
-- Usado também para decidir se a tela de nova senha pode ser exibida.
conferirToken :: Monad m => PortasRedefinicao m -> Text -> m (Maybe User)
conferirToken portas token
    | Text.null (Text.strip token) = pure Nothing
    | otherwise = do
        encontrado <- portas.buscarPorHashDoToken (hashDoToken token)
        instante   <- portas.agora
        pure (find (tokenAindaValido instante) encontrado)

-- Confere o token primeiro (um link inválido não deve nem avaliar a senha),
-- depois a confirmação e a política de senha; só então grava.
redefinirSenha
    :: Monad m
    => AuthConfig
    -> PortasRedefinicao m
    -> NovaSenha
    -> m (Either ErroRedefinicao User)
redefinirSenha config portas dados = do
    dono <- conferirToken portas dados.token
    case dono of
        Nothing -> pure (Left TokenInvalidoOuExpirado)
        Just user -> case validarNovaSenha config dados of
            Left erro -> pure (Left erro)
            Right ()  -> do
                hash <- portas.gerarHash dados.senha
                Right <$> portas.salvarSenha user hash

validarNovaSenha :: AuthConfig -> NovaSenha -> Either ErroRedefinicao ()
validarNovaSenha config dados
    | dados.senha /= dados.confirmacao = Left SenhasDiferentes
    | otherwise = either (Left . SenhaFraca) Right (avaliarForcaSenha config dados.senha)

mensagemErroRedefinicao :: ErroRedefinicao -> Text
mensagemErroRedefinicao erro = case erro of
    TokenInvalidoOuExpirado -> "Este link de recuperação é inválido ou expirou. Peça um novo."
    SenhasDiferentes        -> "A senha e a confirmação não conferem"
    SenhaFraca erroSenha    -> mensagemDaSenha erroSenha
