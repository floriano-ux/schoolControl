module Web.Controller.Enrollments where

import Web.Controller.Prelude
import Web.View.Enrollments.Index
import Web.View.Enrollments.New
import Web.View.Enrollments.Show
import Web.View.Enrollments.Edit

instance Controller EnrollmentsController where
    beforeAction = exigirPermissao Visualizar Matriculas

    action EnrollmentsAction = do
        matriculas <- matriculasVisiveisPara currentUser
        render IndexView { .. }

    action ShowEnrollmentAction { enrollmentId } = do
        detalhe <- buscarMatriculaDetalhada enrollmentId
        exigirMatriculaVisivel currentUser detalhe
        render ShowView { .. }

    action NewEnrollmentAction = do
        exigirPermissao Gerenciar Matriculas
        let enrollment = newRecord @Enrollment
        students    <- buscarAlunos
        disciplinas <- buscarDisciplinasComCurso
        render NewView { .. }

    action CreateEnrollmentAction = do
        exigirPermissao Gerenciar Matriculas
        users       <- query @User |> fetch
        subjects    <- query @Subject |> fetch
        existentes  <- query @Enrollment |> fetch
        students    <- buscarAlunos
        disciplinas <- buscarDisciplinasComCurso

        let enrollment = newRecord @Enrollment
                |> fill @'["studentId", "subjectId", "status"]

        pipelineMatriculaCPS enrollment users subjects existentes
            (\erro -> do
                let campo = case erro of
                        AlunoNaoEncontrado      -> attachFailure #studentId
                        UsuarioNaoEhAluno       -> attachFailure #studentId
                        DisciplinaNaoEncontrada -> attachFailure #subjectId
                        MatriculaDuplicada      -> attachFailure #subjectId
                render NewView { enrollment = enrollment |> campo (mensagemErroMatricula erro), students, disciplinas }
            )
            (\matriculaValida -> do
                -- A gravação roda no monad AppM: se outra requisição criar a mesma
                -- matrícula entre a validação e o INSERT, a UNIQUE (student_id, course_id)
                -- do banco dispara e 'capturarInfra' traduz para 'Conflito' (sem erro 500).
                resultado <- executarApp (capturarInfra "matricula" (createRecord matriculaValida))
                case resultado of
                    Right _ -> do
                        setSuccessMessage "Matrícula criada"
                        redirectTo EnrollmentsAction
                    Left erro -> do
                        let enrollmentComErro = enrollment |> attachFailure #courseId (mensagemAppError erro)
                        render NewView { enrollment = enrollmentComErro, students, courses }
            )

    action EditEnrollmentAction { enrollmentId } = do
        exigirPermissao Gerenciar Matriculas
        detalhe <- buscarMatriculaDetalhada enrollmentId
        render EditView { .. }

    -- Na edição só o status muda (aluno e disciplina definem a matrícula).
    action UpdateEnrollmentAction { enrollmentId } = do
        exigirPermissao Gerenciar Matriculas
        enrollment <- fetch enrollmentId
        resultado <- executarApp do
            capturarInfra "matricula/atualizar" (enrollment |> fill @'["status"] |> updateRecord)
        responderComMensagem resultado "Matrícula atualizada"

    action DeleteEnrollmentAction { enrollmentId } = do
        exigirPermissao Gerenciar Matriculas
        -- Fluxo monádico: buscar (pode não existir) -> excluir (pode falhar no banco).
        resultado <- executarApp do
            talvez <- capturarInfra "matricula/excluir" (fetchOneOrNothing enrollmentId)
            matricula <- exigirJust (NaoEncontrado "Matrícula") talvez
            capturarInfra "matricula/excluir" (deleteRecord matricula)
        responderComMensagem resultado "Matrícula excluída"

-- Converte o resultado de um fluxo AppM em mensagem flash + redirecionamento.
responderComMensagem resultado mensagemDeSucesso = do
    case resultado of
        Right _   -> setSuccessMessage mensagemDeSucesso
        Left erro -> setErrorMessage (mensagemAppError erro)
    redirectTo EnrollmentsAction
