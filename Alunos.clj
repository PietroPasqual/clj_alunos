(ns atividades.Alunos)

(def NOTA-CORTE 6.0)

(defn- get-status [nota]
(if(>= nota NOTA-CORTE)
"aprovado" "reprovado"))

(defn- adicionar-status [aluno]
(assoc aluno :status
(get-status (:nota aluno))))

(defn- processar-turma [alunos]
(mao adicionar-status alunos))

(defn- calcular-media [alunos]
if (empty? alunos)
0.0
(let [notas (map :nota alunos)
so,a-total (reduce +0 notas)
num-alunos(count alunos)]
(/ soma-total num-alunos)))

(defn- funcao-cadastrar
[alunos-atuais]
(println "\n--- 1: Cadastro de Alunos ---")
(loop [alunos alunos-atuais]
(println "Digite o nome: ")
(let [nome (read-line)]
(if (empty? nome)
(do (println "Cadastro finalizado.")alunos)
(do (println (str "Digite a nota de " nome ":"))
(let [nota (try (Double/ parseDouble (read-line))
(catch Exception e (println "Entrada invalida. Nota definida como 0.0")
0.0))
novo-aluno{:nome nome :nota nota}
nova-lista (conj alunos novo-aluno)]
(println(str "Aluno" nome "cadastrado."))
(recur nova-lista)))))))

(defn- funcao relatorio [alunos]
(println "\n --- 2: Relatorio de Notas ---")(
    if(empty? alunos)
    (println "Nenhum aluno cadastrado")
    (let [tumar-processada (processar-turma alunos)
    aprovados (filter #(= (:status %) "Aprovados")
    turma-processada)
    media-geral(calcular-media alunos)]
    (println (str "Alunos Aprovados (Nota >= "NOTA-CORTE"):"))
    IF (empty? aprovados)
    println "Nenhum aluno aprovado")
    (doseq [aluno aprovados]
    (println (format "-%s (Nota: %.2f)" (:nome aluno)
    (:nota aluno))))))

    (println "-------------------------------------------------=======")

    (println (format "Media Geral da Turma: %.2f" (double media-geral)))

    (defn- funcao-estatisticas [alunos]
  (println "\n--- 3: Estatísticas Gerais ---")
  (if (empty? alunos)
    (println "Nenhum aluno cadastrado.")
    (let [turma-processada (processar-turma alunos)
          total-alunos (count alunos)
          grupos (group-by :status turma-processada)
          num-aprovados (count (get grupos "Aprovado" []))
          num-reprovados (count (get grupos "Reprovado" []))
          notas (map :nota alunos)
          maior-nota (apply max notas)
          menor-nota (apply min notas)
          media-geral (calcular-media alunos)]

      (println (str "Total de alunos cadastrados: " total-alunos))
      (println (str "Número de aprovados: " num-aprovados))
      (println (str "Número de reprovados: " num-reprovados))
      (println (format "Maior nota: %.2f" (double maior-nota)))
      (println (format "Menor nota: %.2f" (double menor-nota)))
      (println (format "Média geral: %.2f" (double media-geral))))))

(defn- exibir-menu []
  (println "\n=== MENU PRINCIPAL ===")
  (println "1 - Cadastrar Alunos")
  (println "2 - Relatório de Notas")
  (println "3 - Estatísticas Gerais")
  (println "0 - Sair")
  (print "Escolha uma opção: "))

(defn -main [& args]
  (loop [alunos []]
    (exibir-menu)
    (flush)
    (let [opcao (read-line)]
      (cond
        (= opcao "1") (recur (funcao-cadastrar alunos))
        (= opcao "2") (do (funcao-relatorio alunos) (recur alunos))
        (= opcao "3") (do (funcao-estatisticas alunos) (recur alunos))
        (= opcao "0") (println "Saindo... Até logo!")
        :else
        (do (println "Opção inválida. Tente novamente.")
            (recur alunos))))))