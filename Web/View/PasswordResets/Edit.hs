module Web.View.PasswordResets.Edit where
import Web.View.Prelude

-- Tela aberta pelo link de recuperação: define a nova senha.
-- O token segue num campo oculto e é conferido de novo ao salvar.
data EditView = EditView { token :: Text }

instance View EditView where
    html EditView { .. } = [hsx|
        <div class="row justify-content-center mt-5" id="password-resets-edit">
            <div class="col-md-5 col-lg-4">
                <div class="card shadow-sm">
                    <div class="card-body p-4">
                        <div class="sga-auth-head">
                            <span class="sga-auth-mark">SC</span>
                            <h1 class="h4 mb-1">Criar nova senha</h1>
                            <p class="sga-auth-sub mb-0">Escolha a nova senha da sua conta.</p>
                        </div>
                        <form method="POST" action={UpdatePasswordResetAction}>
                            <input type="hidden" name="token" value={token} />
                            <div class="mb-3">
                                <label class="form-label" for="password">Nova senha</label>
                                <input id="password" name="password" type="password" class="form-control" required="required" autofocus="autofocus" autocomplete="new-password" />
                                <div class="form-text">Mínimo de 8 caracteres, com pelo menos um número e uma letra maiúscula.</div>
                            </div>
                            <div class="mb-3">
                                <label class="form-label" for="passwordConfirmation">Confirmar nova senha</label>
                                <input id="passwordConfirmation" name="passwordConfirmation" type="password" class="form-control" required="required" autocomplete="new-password" />
                            </div>
                            <button type="submit" class="btn btn-primary w-100">Salvar nova senha</button>
                        </form>
                    </div>
                </div>
            </div>
        </div>
    |]
