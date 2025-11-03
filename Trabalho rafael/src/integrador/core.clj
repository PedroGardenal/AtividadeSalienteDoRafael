(ns integrador.core
  (:gen-class))

(defn cadastrar-alunos []
  (loop [alunos []]
    (println "Digite o nome do aluno (ou pressione ENTER para sair):")
    (let [nome (read-line)]
      (if (empty? nome)
        alunos
        (do
          (println "Digite a nota do aluno:")
          (let [nota (Double/parseDouble (read-line))
                aluno {:nome nome :nota nota}]
            (recur (conj alunos aluno))))))))

(defn calcular-status [aluno]
  (assoc aluno :status (if (>= (:nota aluno) 6) "Aprovado" "Reprovado")))

(defn relatorio-notas [alunos]
  (if (empty? alunos)
    (println "Nenhum aluno cadastrado.")
    (let [alunos-status (map calcular-status alunos)
          aprovados (filter #(= (:status %) "Aprovado") alunos-status)
          reprovados (filter #(= (:status %) "Reprovado") alunos-status)
          media (/ (reduce + (map :nota alunos)) (count alunos))]
      (println "\n=== RELATÓRIO DE NOTAS ===")

      (println "\nAprovados:")
      (if (empty? aprovados)
        (println "Nenhum aluno aprovado.")
        (doseq [a aprovados]
          (println (:nome a) "- Nota:" (:nota a) "- Status:" (:status a))))

      (println "\nReprovados:")
      (if (empty? reprovados)
        (println "Nenhum aluno reprovado.")
        (doseq [a reprovados]
          (println (:nome a) "- Nota:" (:nota a) "- Status:" (:status a))))

      (println "\nMédia geral da turma:" (format "%.2f" media)))))


(defn estatisticas-gerais [alunos]
  (if (empty? alunos)
    (println "Nenhum aluno cadastrado.")
    (let [alunos-status (map calcular-status alunos)
          total (count alunos)
          aprovados (count (filter #(= (:status %) "Aprovado") alunos-status))
          reprovados (- total aprovados)
          notas (map :nota alunos)
          maior (apply max notas)
          menor (apply min notas)
          media (/ (reduce + notas) total)]
      (println "\n=== ESTATÍSTICAS GERAIS ===")
      (println "Total de alunos:" total)
      (println "Aprovados:" aprovados)
      (println "Reprovados:" reprovados)
      (println "Maior nota:" maior)
      (println "Menor nota:" menor)
      (println "Média geral:" (format "%.2f" media)))))

(defn buscar-aluno [alunos]
  (if (empty? alunos)
    (println "Nenhum aluno cadastrado.")
    (do
      (println "Digite o nome do aluno para buscar:")
      (let [nome (read-line)
            aluno (some #(when (= (:nome %) nome) %) alunos)]
        (if aluno
          (let [a (calcular-status aluno)]
            (println "\nAluno encontrado:")
            (println "Nome:" (:nome a))
            (println "Nota:" (:nota a))
            (println "Status:" (:status a)))
          (println "Aluno não encontrado."))))))


(defn print-header [titulo]
  (println "\n====================================")
  (println "         " titulo)
  (println "===================================="))

(defn print-menu []
  (print-header "MENU PRINCIPAL")
  (println "1 - Cadastrar Alunos")
  (println "2 - Relatório de Notas")
  (println "3 - Estatísticas Gerais")
  (println "4 - Buscar Aluno (extra)")
  (println "0 - Sair")
  (print "\nEscolha uma opção: ")
  (flush))

(defn -main []
  (loop [alunos []]
    (print-menu)
    (let [opcao (read-line)]
      (cond
        (= opcao "1") (recur (cadastrar-alunos))
        (= opcao "2") (do (relatorio-notas alunos) (recur alunos))
        (= opcao "3") (do (estatisticas-gerais alunos) (recur alunos))
        (= opcao "4") (do (buscar-aluno alunos) (recur alunos))
        (= opcao "0") (println "\nSaindo do sistema... Até logo!")
        :else (do (println "\n\033[31mOpção inválida! Tente novamente.\033[0m") ; vermelho
                  (recur alunos))))))
