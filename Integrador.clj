(ns atividades.integrador
  (:gen-class))

(defn ler-numero [mensagem]
  (println mensagem)
  (try
    (Double/parseDouble (read-line))
    (catch Exception e
      (println "Nota inválida! Tente novamente.")
      (ler-numero mensagem))))

(defn cadastrar-aluno []
  (println "\n--- Cadastrar Aluno ---")
  (println "Nome (deixe em branco para finalizar):")
  (let [nome (read-line)]
    (if (empty? nome)
      nil
      (let [nota (ler-numero "Nota:")]
        {:nome nome :nota nota}))))

(defn cadastrar-alunos [alunos]
  (println "\n=== CADASTRAR ALUNOS ===")
  (loop [lista-alunos alunos]
    (let [aluno (cadastrar-aluno)]
      (if (nil? aluno)
        (do
          (println (str "\nTotal de alunos cadastrados: " (count lista-alunos)))
          lista-alunos)
        (recur (conj lista-alunos aluno))))))

(defn adicionar-status [aluno]
  (assoc aluno :status (if (>= (:nota aluno) 6.0) "Aprovado" "Reprovado")))

(defn calcular-media [alunos]
  (if (empty? alunos)
    0.0
    (/ (reduce + (map :nota alunos)) (count alunos))))

(defn relatorio-notas [alunos]
  (println "\n=== RELATÓRIO DE NOTAS ===")
  (if (empty? alunos)
    (println "Nenhum aluno cadastrado.")
    (let [alunos-com-status (map adicionar-status alunos)
          aprovados (filter #(= (:status %) "Aprovado") alunos-com-status)
          media (calcular-media alunos)]
      
      (println "\n--- Todos os Alunos ---")
      (doseq [aluno alunos-com-status]
        (println (format "Nome: %-20s | Nota: %.2f | Status: %s"
                        (:nome aluno)
                        (:nota aluno)
                        (:status aluno))))
      
      (println "\n--- Alunos Aprovados ---")
      (if (empty? aprovados)
        (println "Nenhum aluno aprovado.")
        (doseq [aluno aprovados]
          (println (format "Nome: %-20s | Nota: %.2f"
                          (:nome aluno)
                          (:nota aluno)))))
      
      (println (format "\nMédia geral da turma: %.2f" media))))
  alunos)

(defn estatisticas-gerais [alunos]
  (println "\n=== ESTATÍSTICAS GERAIS ===")
  (if (empty? alunos)
    (println "Nenhum aluno cadastrado.")
    (let [alunos-com-status (map adicionar-status alunos)
          total (count alunos)
          aprovados (count (filter #(= (:status %) "Aprovado") alunos-com-status))
          reprovados (count (filter #(= (:status %) "Reprovado") alunos-com-status))
          notas (map :nota alunos)
          maior-nota (apply max notas)
          menor-nota (apply min notas)
          media (calcular-media alunos)]
      
      (println (format "Total de alunos: %d" total))
      (println (format "Aprovados: %d" aprovados))
      (println (format "Reprovados: %d" reprovados))
      (println (format "Maior nota: %.2f" maior-nota))
      (println (format "Menor nota: %.2f" menor-nota))
      (println (format "Média geral: %.2f" media))))
  alunos)

(defn buscar-aluno [alunos]
  (println "\n=== BUSCAR ALUNO ===")
  (if (empty? alunos)
    (println "Nenhum aluno cadastrado.")
    (do
      (println "Digite o nome do aluno:")
      (let [nome-busca (read-line)
            alunos-com-status (map adicionar-status alunos)
            aluno-encontrado (first (filter #(= (clojure.string/lower-case (:nome %))
                                               (clojure.string/lower-case nome-busca))
                                           alunos-com-status))]
        (if aluno-encontrado
          (do
            (println "\n--- Aluno Encontrado ---")
            (println (format "Nome: %s" (:nome aluno-encontrado)))
            (println (format "Nota: %.2f" (:nota aluno-encontrado)))
            (println (format "Status: %s" (:status aluno-encontrado))))
          (println (format "Aluno '%s' não encontrado." nome-busca))))))
  alunos)

(defn exibir-menu []
  (println "\n=== MENU PRINCIPAL ===")
  (println "1 - Cadastrar Alunos")
  (println "2 - Relatório de Notas")
  (println "3 - Estatísticas Gerais")
  (println "4 - Buscar aluno pelo nome")
  (println "0 - Sair")
  (print "Escolha uma opção: ")
  (flush))

(defn menu-principal []
  (loop [alunos []]
    (exibir-menu)
    (let [opcao (read-line)]
      (cond
        (= opcao "1") (recur (cadastrar-alunos alunos))
        (= opcao "2") (recur (relatorio-notas alunos))
        (= opcao "3") (recur (estatisticas-gerais alunos))
        (= opcao "4") (recur (buscar-aluno alunos))
        (= opcao "0") (println "\nEncerrando o programa. Até logo!")
        :else (do
                (println "Opção inválida! Tente novamente.")
                (recur alunos))))))

(defn -main [& args]
  (println "╔════════════════════════════════════════╗")
  (println "║  SISTEMA DE GERENCIAMENTO DE ALUNOS   ║")
  (println "╔════════════════════════════════════════╗")
  (menu-principal))
