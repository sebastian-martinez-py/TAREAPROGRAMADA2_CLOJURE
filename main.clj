(ns tarea-clojure.core
  (:require [clojure.string :as str]))



(def ^:private a-z
  "Secuencia de letras ASCII a..z"
  (map char (range (int \a) (inc (int \z)))))

(defn- solo-az
  "Mantiene únicamente caracteres a..z (insensible a mayúsculas)."
  [s]
  (->> s
       str/lower-case
       (filter #(<= (int \a) (int %) (int \z)))))

(defn- palabras
  "Tokeniza respetando letras con acentos y eñe. Retorna palabras en minúscula."
  [texto]
  (let [re #"[A-Za-zÁÉÍÓÚÜÑáéíóúüñ]+"]     
    (->> (re-seq re texto)
         (map str/lower-case))))

(defn- oraciones
  "Separa por ., !, ?; recorta espacios y elimina vacíos."
  [texto]
  (->> (str/split texto #"[\.!\?]+")
       (map str/trim)
       (remove str/blank?)))

(defn- as-list
  "Convierte cualquier colección en una lista (list)."
  [coll] (apply list coll))


;; Primera parte


(defn cuentaLetras
  "Cuenta solo letras presentes en el texto. Retorna:
   (\"Pares letra→conteo\" ( (\\a 8) (\\b 2) ... ))"
  [s]
  (let [freq (frequencies (solo-az s))
        ordered (sort-by key freq)
        pares (map (fn [[ch n]] (list ch n)) ordered)]
    (as-list ["Pares letra→conteo" (as-list pares)])))

(defn cuentaLetrasTodas
  "Cuenta todas las letras a..z (incluidas las de conteo 0). Retorna:
   (\"a..z con ceros\" ( (\\a 8) (\\b 2) (\\c 0) ... ))"
  [s]
  (let [freq (frequencies (solo-az s))
        pares (for [ch a-z] (list ch (get freq ch 0)))]
    (as-list ["a..z con ceros" (as-list pares)])))


;; Segunda parte


(defn conteo-palabras
  "Total de palabras (ignorando puntuación). Retorna:
   (\"Total de palabras\" N)"
  [texto]
  (as-list ["Total de palabras" (count (palabras texto))]))

(defn palabras-unicas
  "Lista de palabras únicas, ordenadas alfabéticamente. Retorna:
   (\"Únicas (ordenadas)\" (w1 w2 ...))"
  [texto]
  (->> (palabras texto)
       set
       (sort compare)
       as-list
       (vector "Únicas (ordenadas)")
       as-list))

(defn top10-frecuencias
  "Top 10 palabras por frecuencia (desc), desempatando por palabra asc.
   Retorna: (\"Top10 (palabra conteo)\" ((\"la\" 12) (\"de\" 10) ...))"
  [texto]
  (let [freqs (frequencies (palabras texto))
        sorted (sort-by (fn [[w n]] [(- n) w]) freqs)
        top10  (->> sorted (take 10)
                    (map (fn [[w n]] (list w n))) as-list)]
    (as-list ["Top10 (palabra conteo)" top10])))

(defn promedio-longitud-palabra
  "Promedio de longitud de palabra (double). Retorna:
   (\"Promedio longitud\" 4.37)"
  [texto]
  (let [ws (palabras texto)
        avg (if (seq ws)
              (/ (reduce + (map count ws)) (double (count ws)))
              0.0)]
    (as-list ["Promedio longitud" avg])))

(defn cantidad-oraciones
  "Cantidad de oraciones separadas por ., ! o ?. Retorna:
   (\"Total de oraciones\" N)"
  [texto]
  (as-list ["Total de oraciones" (count (oraciones texto))]))

(defn top5-palabras-mas-largas
  "Top 5 de palabras más largas (únicas); desempata alfabéticamente.
   Retorna: (\"Top5 más largas\" (w1 w2 w3 w4 w5))"
  [texto]
  (->> (palabras texto)
       set
       (sort-by (fn [w] [(- (count w)) w]))
       (take 5)
       as-list
       (vector "Top5 más largas")
       as-list))

(defn histograma-longitud-palabra
  "Frecuencia por longitud de palabra. Retorna:
   (\"Histograma len→freq\" ((1 3) (2 10) (3 7) ...))"
  [texto]
  (let [ws (palabras texto)
        h  (frequencies (map count ws))
        pares (->> h
                   (sort-by key)
                   (map (fn [[k v]] (list k v)))
                   as-list)]
    (as-list ["Histograma len→freq" pares])))

(defn oraciones-con-patron
  "Oraciones donde aparece el patrón (string o regex).
   - Si es string, hace búsqueda insensible a mayúsculas.
   Retorna: (\"Oraciones que contienen <p>\" (..lista de oraciones..))"
  [texto patron]
  (let [ors (oraciones texto)
        re  (cond
              (instance? java.util.regex.Pattern patron) patron
              (string? patron) (re-pattern (str "(?i)" (java.util.regex.Pattern/quote patron)))
              :else (throw (ex-info "patrón debe ser string o regex" {:patron patron})))
        hits (->> ors (filter #(re-find re %)) as-list)]
    (as-list [(format "Oraciones que contienen «%s»" (if (string? patron) patron (str patron)))
              hits])))

;;Texto de Harry Potter

(def hp-text
  "En la penumbra de la sala común de Gryffindor, el fuego crepitaba en la chimenea, arrojando destellos dorados sobre las paredes de piedra. Harry observaba el retrato de la Dama Gorda, preguntándose cuántos secretos habría escuchado a lo largo de los años. Afuera, la lluvia golpeaba las ventanas con insistencia, y el castillo entero parecía contener la respiración.

En la biblioteca, Hermione hojeaba un libro antiguo que olía a polvo y magia. Sus dedos recorrían las líneas como si cada palabra fuera una llave para abrir un misterio oculto. A su lado, Ron intentaba mantenerse despierto, pero sus párpados caían pesadamente mientras el reloj marcaba la medianoche.

En lo alto de la torre de astronomía, una lechuza blanca esperaba pacientemente sobre el alféizar, agitando las alas con impaciencia. Traía un sobre sellado con cera roja y el escudo de Hogwarts. Nadie sabía aún para quién estaba dirigido, pero el mensaje que contenía podría cambiar el rumbo de muchas cosas.

Cerca del Gran Comedor, un grupo de estudiantes de primer año susurraba emocionado. Habían escuchado que, esa noche, los pasillos estarían patrullados por Filch y su gata, la señora Norris. Algunos planeaban esconderse bajo la capa de invisibilidad de un misterioso estudiante de séptimo año, mientras otros preferían no arriesgarse.

A lo lejos, en el Bosque Prohibido, algo se movía entre los árboles. Un destello plateado iluminó la oscuridad antes de desaparecer, como si una criatura mágica se hubiera dejado ver solo por un instante. El viento trajo consigo un murmullo que parecía un hechizo, y el eco resonó hasta llegar a las torres más altas del castillo.")



(defn -main
  [& _]
  (println "PARTE 1")
  (println "cuentaLetras:"          (cuentaLetras "dabale arroz a la zorra el abad"))
  (println "cuentaLetrasTodas:"     (cuentaLetrasTodas "dabale arroz a la zorra el abad"))
  (println)
  (println "PARTE 2 con hp-text:")
  (println "conteo-palabras:"             (conteo-palabras hp-text))
  (println "palabras-unicas (primeras 20):" (as-list (take 20 (second (palabras-unicas hp-text)))) "...")
  (println "top10-frecuencias:"           (top10-frecuencias hp-text))
  (println "promedio-longitud-palabra:"   (promedio-longitud-palabra hp-text))
  (println "cantidad-oraciones:"          (cantidad-oraciones hp-text))
  (println "top5-palabras-mas-largas:"    (top5-palabras-mas-largas hp-text))
  (println "histograma-longitud-palabra:" (histograma-longitud-palabra hp-text))
  (println "oraciones-con-patron 'hogwarts':" (oraciones-con-patron hp-text "hogwarts")))
