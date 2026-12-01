module Web.View.Registrations.New where
import Web.View.Prelude

-- Guarda o que o visitante já digitou (menos a senha) para repreencher em caso de erro.
data NewView = NewView
    { nome  :: Text
    , email :: Text
    , erro  :: Maybe Text
    }

instance View NewView where
    html NewView { .. } = [hsx|
        <div class="sga-auth-panel" id="registrations-new">
                <div class="card shadow-sm">
                    <div class="card-body">
                        <div class="sga-auth-head">
                            <span class="sga-auth-mark">SC</span>
                            <h1 class="h4 mb-1">{"Criar conta no " <> nomeDoSistema}</h1>
                            <p class="sga-auth-sub mb-0">Crie uma conta de aluno para acessar o sistema.</p>
                        </div>
                        {forEach (maybeToList erro) renderError}
                        {renderForm nome email}
                        <p class="text-center text-muted mt-3 mb-0">
                            Já tem conta? <a href={NewSessionAction}>Entrar</a>
                        </p>
                    </div>
                </div>
        </div>
    |]

renderError :: Text -> Html
renderError mensagem = [hsx|<div class="alert alert-danger" role="alert">{mensagem}</div>|]

renderForm :: Text -> Text -> Html
renderForm nome email = [hsx|
    <form method="POST" action={CreateRegistrationAction}>
        <div class="mb-3">
            <label class="form-label" for="name">Nome</label>
            <input id="name" name="name" value={nome} type="text" class="form-control" autocomplete="name" required="required" />
        </div>
        <div class="mb-3">
            <label class="form-label" for="email">E-mail</label>
            <input id="email" name="email" value={email} type="email" class="form-control" autocomplete="email" required="required" />
        </div>
        <div class="mb-3">
            <label class="form-label" for="password">Senha</label>
            <input id="password" name="password" type="password" autocomplete="new-password" aria-describedby="sga-password-help" minlength="8" class="form-control" required="required" />
            <div class="form-text" id="sga-password-help">Mínimo de 8 caracteres, com pelo menos um número e uma letra maiúscula.</div>
        </div>
        <div class="mb-3">
            <label class="form-label" for="passwordConfirmation">Confirmar senha</label>
            <input id="passwordConfirmation" name="passwordConfirmation" type="password" autocomplete="new-password" minlength="8" class="form-control" required="required" />
        </div>
        <button type="submit" class="btn btn-primary w-100">Criar conta</button>
    </form>
|]
