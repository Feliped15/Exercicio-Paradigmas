(ns trabalho.integrador
  (:gen-class))

(def NOTA-MINIMA-APROVAÇÃO 7.0)

(defn calcular-status
  "Recebe uma nota e retorna 'Aprovado' ou 'Reprovado'."
  [nota]
  (if (>= nota NOTA-MINIMA-APROVAÇÃO)
    "Aprovado"
    "Reprovado"))

(defn adicionar-status
  "Recebe um mapa de aluno e adiciona o campo :status."
  [aluno]
  (assoc aluno :status (calcular-status (:nota aluno))))

(defn obter-notas
  "Extrai apenas a lista de notas do vetor de alunos."
  [alunos]
  (map :nota alunos)) ;

(defn calcular-media
  "Calcula a média geral da turma."
  [alunos]
  (if (empty? alunos)
    0.0
    (let [notas (obter-notas alunos)]
      (/ (reduce + notas) (count notas)))))

(defn cadastrar-alunos
  "Recebe o vetor de alunos atual e retorna um NOVO vetor com os alunos adicionados."
  [alunos-atuais]
  (println "\n--- 1. Cadastro de Alunos ---")

  (loop [alunos alunos-atuais]
    (println "Digite o nome (ou deixe em branco para voltar ao menu):")
    (let [nome (read-line)]

      (if (empty? nome)
        alunos
        (let [
              proximo-vetor-alunos
              (try
                (println (str "Digite a nota de " nome ":"))
                (let [nota (Double/parseDouble (read-line))
                      novo-aluno {:nome nome :nota nota}]

                  (println (str "Aluno " nome " cadastrado com sucesso!"))
                  (conj alunos novo-aluno))

                (catch NumberFormatException e
                  (println "Nota inválida! Digite um número (ex: 8.5). Tente novamente.")
                  alunos))]
          (recur proximo-vetor-alunos))))))

(defn relatorio-notas
  "Exibe os alunos aprovados e a média geral."
  [alunos]
  (println "\n--- 2. Relatório de Notas ---")
  (if (empty? alunos)
    (println "Nenhum aluno cadastrado.")
    (let [
          alunos-com-status (map adicionar-status alunos)
          aprovados (filter #(= (:status %) "Aprovado") alunos-com-status)
          media-geral (calcular-media alunos)]

      (println "Alunos Aprovados:")
      (if (empty? aprovados)
        (println "Nenhum aluno aprovado.")
        (doseq [aluno aprovados]
          (println (str "\tNome: " (:nome aluno) ", Nota: " (:nota aluno)))))

      (println "-----------------------------------")
      (println (format "Média Geral da Turma: %.2f" media-geral)))))

(defn estatisticas-gerais
  "Exibe várias estatísticas da turma."
  [alunos]
  (println "\n--- 3. Estatísticas Gerais ---")
  (if (empty? alunos)
    (println "Nenhum aluno cadastrado.")
    (let [
          total-alunos (count alunos)
          alunos-com-status (map adicionar-status alunos)
          num-aprovados (count (filter #(= (:status %) "Aprovado") alunos-com-status))
          num-reprovados (- total-alunos num-aprovados)
          notas (obter-notas alunos)
          media-geral (calcular-media alunos)]

      (println (str "Total de alunos cadastrados: " total-alunos))
      (println (str "Número de aprovados: " num-aprovados))
      (println (str "Número de reprovados: " num-reprovados))

      (if (not (empty? notas))
        (do
          (println (str "Maior nota: " (apply max notas)))
          (println (str "Menor nota: " (apply min notas)))))

      (println (format "Média Geral da Turma: %.2f" media-geral)))))

(defn buscar-aluno
  "Busca um aluno específico pelo nome e exibe nota e status."
  [alunos]
  (println "\n--- 4. Buscar Aluno (Desafio) ---")
  (if (empty? alunos)
    (println "Nenhum aluno cadastrado.")
    (do
      (println "Digite o nome do aluno a buscar:")
      (let [nome-busca (read-line)
            aluno-encontrado (some #(if (= (:nome %) nome-busca) % nil) alunos)]

        (if aluno-encontrado
          (let [aluno-com-status (adicionar-status aluno-encontrado)]
            (println "Aluno encontrado:")
            (println (str "\tNome: " (:nome aluno-com-status)))
            (println (str "\tNota: " (:nota aluno-com-status)))
            (println (str "\tStatus: " (:status aluno-com-status))))

          (println (str "Aluno com nome '" nome-busca "' não encontrado.")))))))


(defn exibir-menu
  "Imprime o menu principal na tela."
  []
  (println "\n=== MENU PRINCIPAL ===")
  (println "1 - Cadastrar Alunos")
  (println "2 - Relatório de Notas")
  (println "3 - Estatísticas Gerais")
  (println "4 - Buscar Aluno (Desafio)")
  (println "0 - Sair")
  (print "Escolha uma opção: "))

(defn -main
  "Função principal que gerencia o menu e o estado (vetor de alunos)."
  [& args]
  (loop [alunos []]
    (exibir-menu)
    (let [opcao (read-line)]
      (cond
        (= opcao "1")
        (recur (cadastrar-alunos alunos))

        (= opcao "2")
        (do
          (relatorio-notas alunos)
          (recur alunos))

        (= opcao "3")
        (do
          (estatisticas-gerais alunos)
          (recur alunos))

        (= opcao "4") ; Desafio
        (do
          (buscar-aluno alunos)
          (recur alunos))

        (= opcao "0")
        (println "Saindo do sistema...")
        :else
        (do
          (println "Opção inválida! Tente novamente.")
          (recur alunos))))))
