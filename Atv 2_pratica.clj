(ns integrador.core
  (:gen-class))

(def alunos (atom []))

(defn- ler-opcao []
  (try
    (print "Escolha uma opção: ")
    (flush)
    (Integer/parseInt (read-line))
    (catch Exception e -1)))

(defn- ler-string [prompt]
  (print prompt)
  (flush)
  (read-line))

(defn- ler-nota [prompt]
  (try
    (Double/parseDouble (ler-string prompt))
    (catch Exception e -1.0)))

(defn- exibir-menu []
  (println "\n=== MENU PRINCIPAL ===")
  (println "1 - Cadastrar Alunos")
  (println "2 - Relatório de Notas")
  (println "3 - Estatísticas Gerais")
  (println "4 - Buscar aluno pelo nome (Desafio Extra)")
  (println "0 - Sair")
  (println "----------------------"))

(def ^:const nota-corte 7.0)

(defn- adicionar-status [aluno]
  (assoc aluno :status (if (>= (:nota aluno) nota-corte)
                         "Aprovado"
                         "Reprovado")))

(defn- calcular-media [lista-alunos]
  (if (empty? lista-alunos)
    0.0
    (/ (apply + (map :nota lista-alunos)) (count lista-alunos))))

(defn- formatar-aluno [aluno]
  (format "Nome: %-20s | Nota: %5.2f | Status: %s"
          (:nome aluno)
          (:nota aluno)
          (:status aluno)))

(defn cadastrar-alunos []
  (println "\n--- Cadastro de Alunos ---")
  (loop [alunos-temp []]
    (let [nome (ler-string "Nome do aluno (deixe em branco para parar): ")
          alunos-atualizados (if (not-empty nome)
                               (let [nota (ler-nota "Nota do aluno: ")]
                                 (if (>= nota 0.0)
                                   (conj alunos-temp {:nome nome :nota nota})
                                   (do (println "Nota inválida. Tente novamente.")
                                       alunos-temp)))
                               alunos-temp)]
      (if (not-empty nome)
        (recur alunos-atualizados)
        (do
          (swap! alunos into alunos-atualizados)
          (println (str (count alunos-atualizados) " aluno(s) cadastrado(s) com sucesso.")))))))

(defn relatorio-notas []
  (println "\n--- Relatório de Notas (Apenas Aprovados) ---")
  (let [todos-alunos @alunos
        alunos-com-status (map adicionar-status todos-alunos)
        aprovados (filter #(= (:status %) "Aprovado") alunos-com-status)
        media (calcular-media todos-alunos)]

    (if (empty? todos-alunos)
      (println "Nenhum aluno cadastrado.")
      (do
        (if (empty? aprovados)
          (println "Nenhum aluno aprovado.")
          (do
            (println "Alunos Aprovados:")
            (doseq [aluno aprovados]
              (println (formatar-aluno aluno)))))

        (println (format "\nMédia Geral da Turma: %.2f" media))))))

(defn estatisticas-gerais []
  (println "\n--- Estatísticas Gerais ---")
  (let [todos-alunos @alunos
        num-alunos (count todos-alunos)
        alunos-com-status (map adicionar-status todos-alunos)
        aprovados (filter #(= (:status %) "Aprovado") alunos-com-status)
        reprovados (filter #(= (:status %) "Reprovado") alunos-com-status)
        num-aprovados (count aprovados)
        num-reprovados (count reprovados)
        notas (map :nota todos-alunos)
        maior-nota (if (empty? notas) 0.0 (apply max notas))
        menor-nota (if (empty? notas) 0.0 (apply min notas))
        media (calcular-media todos-alunos)]

    (if (zero? num-alunos)
      (println "Nenhum aluno cadastrado.")
      (do
        (println (format "Total de Alunos Cadastrados: %d" num-alunos))
        (println (format "Número de Aprovados: %d" num-aprovados))
        (println (format "Número de Reprovados: %d" num-reprovados))
        (println (format "Maior Nota: %.2f" maior-nota))
        (println (format "Menor Nota: %.2f" menor-nota))
        (println (format "Média Geral da Turma: %.2f" media))))))

(defn buscar-aluno []
  (println "\n--- Buscar Aluno pelo Nome ---")
  (let [nome-busca (ler-string "Digite o nome do aluno para buscar: ")
        todos-alunos @alunos
        alunos-com-status (map adicionar-status todos-alunos)
        aluno-encontrado (first (filter #(= (:nome %) nome-busca) alunos-com-status))]

    (if aluno-encontrado
      (do
        (println (format "Aluno encontrado: %s" (:nome aluno-encontrado)))
        (println (format "Nota: %.2f" (:nota aluno-encontrado)))
        (println (format "Status: %s" (:status aluno-encontrado))))
      (println (format "Aluno com nome '%s' não encontrado." nome-busca)))))

(defn main-loop []
  (loop [opcao (ler-opcao)]
    (when (not= opcao 0)
      (case opcao
        1 (cadastrar-alunos)
        2 (relatorio-notas)
        3 (estatisticas-gerais)
        4 (buscar-aluno)
        (println "Opção inválida. Tente novamente."))

      (exibir-menu)
      (recur (ler-opcao)))))

(defn -main
  [& args]
  (println "Iniciando Sistema de Gerenciamento de Alunos em Clojure.")
  (exibir-menu)
  (main-loop)
  (println "Saindo do sistema. Até logo!"))