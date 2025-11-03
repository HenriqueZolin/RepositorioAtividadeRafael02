(ns atividades.integrador)

(def listaAlunos (atom []))

(defn cadastrarAluno []
  (loop [alunos @listaAlunos]
    (println "Digite o nome do aluno (ou pressione ENTER para sair):")
    (let [nome (read-line)]
      (if (empty? nome)
        (do
          (reset! listaAlunos alunos)
          (println "Cadastro finalizado!")
          alunos)
        (do
          (println "Digite a nota:")
          (flush)
          (let [nota (Double/parseDouble (read-line))
                aluno {:nome nome :nota nota}]
            (recur (conj alunos aluno))))))))

(defn relatorioNotas []
  (let [alunos @listaAlunos
        alunos-com-status (map #(assoc % :status (if (>= (:nota %) 6) "Aprovado" "Reprovado")) alunos)
        aprovados (filter #(= "Aprovado" (:status %)) alunos-com-status)
        media (if (seq alunos)
                (/ (reduce + (map :nota alunos)) (count alunos))
                0)]
    (println "\n--- RELATÓRIO DE NOTAS ---")
    (if (empty? alunos)
      (println "Nenhum aluno cadastrado.")
      (do
        (println "\nAlunos cadastrados:")
        (doseq [a alunos-com-status]
          (println (:nome a) "-" (:nota a) "-" (:status a)))
        (println "\nAprovados:")
        (doseq [a aprovados]
          (println (:nome a) "-" (:nota a)))
        (println "\nMédia geral da turma:" (format "%.2f" media))))))

(defn estatisticasGerais []
  (let [alunos @listaAlunos
        total (count alunos)
        notas (map :nota alunos)
        media (if (seq notas) (/ (reduce + notas) (count notas)) 0)
        maior (if (seq notas) (apply max notas) 0)
        menor (if (seq notas) (apply min notas) 0)
        aprovados (count (filter #(>= (:nota %) 6) alunos))
        reprovados (- total aprovados)]
    (println "\n--- ESTATÍSTICAS GERAIS ---")
    (if (empty? alunos)
      (println "Nenhum aluno cadastrado.")
      (do
        (println "Total de alunos:" total)
        (println "Aprovados:" aprovados)
        (println "Reprovados:" reprovados)
        (println "Maior nota:" maior)
        (println "Menor nota:" menor)
        (println "Média geral:" (format "%.2f" media))))))

(defn -main []
  (loop []
    (println "\n=== MENU PRINCIPAL ===")
    (println "1 - Cadastrar Alunos")
    (println "2 - Relatório de Notas")
    (println "3 - Estatísticas Gerais")
    (println "0 - Sair")
    (print "Escolha uma opção: ") (flush)
    (let [opcao (Integer/parseInt (read-line))]
      (case opcao
        1 (cadastrarAluno)
        2 (relatorioNotas)
        3 (estatisticasGerais)
        0 (do (println "Saindo...") (System/exit 0))
        (println "Opção inválida.")))
    (recur)))
