-- Início da Sprint 4 — estrutura das telas e navegação.
module Web.View.Layout (defaultLayout, Html) where

import IHP.ViewPrelude
import IHP.Environment
import Generated.Types
import Web.Types
import Web.Routes
import Application.Helper.View
import Application.Domain

defaultLayout :: Html -> Html
defaultLayout inner = [hsx|
<!DOCTYPE html>
<html lang="pt-BR">
    <head>
        {metaTags}

        {stylesheets}
        {scripts}

        <title>{pageTitleOrDefault nomeDoSistema}</title>
    </head>
    <body>
        <a class="sga-skip-link" href="#conteudo">Pular para o conteúdo</a>
        {navbar}
        <main class="container sga-main" id="conteudo" tabindex="-1">
            {renderFlashMessages}
            {inner}
        </main>
    </body>
</html>
|]

-- O menu mostra só as áreas que o papel do usuário logado pode visualizar.
navbar :: Html
navbar = [hsx|
    <nav class="navbar sga-navbar" aria-label="Navegação principal">
        <div class="container">
            <a class="navbar-brand" href="/">
                <span class="sga-brand-mark">SC</span>
                <span>{nomeDoSistema}</span>
            </a>
            <div class="navbar-nav sga-menu" hidden={null recursos}>
                {forEach recursos (linkDoMenu papel)}
            </div>
            {usuarioLogado}
        </div>
    </nav>
|]
    where
        papel = maybe Aluno (.userRole) (currentUserOrNothing @User)
        recursos = maybe [] (\usuario -> recursosVisiveis usuario.userRole) (currentUserOrNothing @User)

        usuarioLogado = case currentUserOrNothing @User of
            Just usuario -> [hsx|
                <div class="navbar-nav sga-account">
                    <span class="navbar-text sga-account-name">
                        <span class="sga-account-label" title={usuario.name}>{usuario.name}</span><span class="badge bg-secondary">{nomeDoPapel usuario.userRole}</span>
                    </span>
                    <a class="nav-link js-delete js-delete-no-confirm" href={DeleteSessionAction}>Sair</a>
                </div>
            |]
            Nothing -> [hsx|
                <div class="navbar-nav sga-guest-actions">
                    <a class="nav-link" href={NewSessionAction}>Entrar</a>
                    <a class="nav-link" href={NewRegistrationAction}>Criar conta</a>
                </div>
            |]

linkDoMenu :: UserRole -> Recurso -> Html
linkDoMenu papel recurso = [hsx|<a class="nav-link" aria-current={(if isActivePath destino then "page" else "false") :: Text} href={destino}>{nomeDoRecurso papel recurso}</a>|]
    where
        destino :: Text
        destino = case recurso of
            Estudantes  -> pathTo StudentsAction
            Cursos      -> pathTo CoursesAction
            Disciplinas -> pathTo SubjectsAction
            Matriculas  -> pathTo EnrollmentsAction
            Notas       -> pathTo GradesAction
            Relatorios  -> pathTo ReportsAction
            Boletim     -> pathTo MeuBoletimAction
            Usuarios    -> pathTo UsersAction

-- The 'assetPath' function used below appends a `?v=SOME_VERSION` to the static assets in production
-- This is useful to avoid users having old CSS and JS files in their browser cache once a new version is deployed
-- See https://ihp.digitallyinduced.com/Guide/assets.html for more details

stylesheets :: Html
stylesheets = [hsx|
        <link rel="preconnect" href="https://fonts.googleapis.com"/>
        <link rel="preconnect" href="https://fonts.gstatic.com" crossorigin="crossorigin"/>
        <link rel="stylesheet" href="https://fonts.googleapis.com/css2?family=Inter:wght@400;500;600&family=Poppins:wght@500;600;700&display=swap"/>
        <link rel="stylesheet" href={assetPath "/vendor/bootstrap-5.3.8/bootstrap.min.css"}/>
        <link rel="stylesheet" href={assetPath "/vendor/flatpickr.min.css"}/>
        <link rel="stylesheet" href={assetPath "/app.css"}/>
    |]

scripts :: Html
scripts = [hsx|
        {when isDevelopment devScripts}
        <script src={assetPath "/vendor/jquery-4.0.0.slim.min.js"}></script>
        <script src={assetPath "/vendor/timeago.js"}></script>
        <script src={assetPath "/vendor/popper-2.11.6.min.js"}></script>
        <script src={assetPath "/vendor/bootstrap-5.3.8/bootstrap.min.js"}></script>
        <script src={assetPath "/vendor/flatpickr.js"}></script>
        <script src={assetPath "/vendor/morphdom-umd.min.js"}></script>
        <script src={assetPath "/vendor/turbolinks.js"}></script>
        <script src={assetPath "/vendor/turbolinksInstantClick.js"}></script>
        <script src={assetPath "/vendor/turbolinksMorphdom.js"}></script>
        <script src={assetPath "/helpers.js"}></script>
        <script src={assetPath "/ihp-auto-refresh.js"}></script>
        <script src={assetPath "/app.js"}></script>
    |]

devScripts :: Html
devScripts = [hsx|
        <script id="livereload-script" src={assetPath "/livereload.js"} data-ws={liveReloadWebsocketUrl}></script>
    |]

metaTags :: Html
metaTags = [hsx|
    <meta charset="utf-8"/>
    <meta name="viewport" content="width=device-width, initial-scale=1, shrink-to-fit=no"/>
    <meta property="og:title" content={nomeDoSistema}/>
    <meta property="og:type" content="website"/>
    <meta property="og:url" content="TODO"/>
    <meta property="og:description" content="TODO"/>
    {autoRefreshMeta}
|]
-- Fim da Sprint 4.
