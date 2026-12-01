module Web.View.PasswordResets.New where
import Web.View.Prelude

-- Tela "Esqueci minha senha": pede o e-mail para enviar o link de recuperação.
data NewView = NewView { email :: Text }

instance View NewView where
    html NewView { .. } = [hsx|
        <div class="row justify-content-center mt-5" id="password-resets-new">
            <div class="col-md-5 col-lg-4">
                <div class="card shadow-sm">
                    <div class="card-body p-4">
                        <div class="sga-auth-head">
                            <span class="sga-auth-mark">SC</span>
                            <h1 class="h4 mb-1">Recuperar senha</h1>
                            <p class="sga-auth-sub mb-0">Informe o e-mail da sua conta e enviaremos um link para criar uma nova senha.</p>
                        </div>
                        <form method="POST" action={CreatePasswordResetAction}>
                            <div class="mb-3">
                                <label class="form-label" for="email">E-mail</label>
                                <input id="email" name="email" value={email} type="email" class="form-control" required="required" autofocus="autofocus" />
                            </div>
                            <button type="submit" class="btn btn-primary w-100">Enviar link</button>
                        </form>
                        <p class="text-center text-muted mt-3 mb-0">
                            Lembrou a senha? <a href={NewSessionAction}>Entrar</a>
                        </p>
                    </div>
                </div>
            </div>
        </div>
    |]
