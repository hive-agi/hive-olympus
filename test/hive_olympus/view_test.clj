(ns hive-olympus.view-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-olympus.model :as model]
            [hive-olympus.schema :as s]
            [hive-olympus.view :as view]
            [hive-schemas.test :as hst]
            [hive-test.mutation :as mut]
            [hive-vessel.schema :as vs]
            [malli.core :as m]
            [malli.generator :as mg]))

(def roster
  [{:agent/id "a1" :agent/name "alpha" :agent/status :working :agent/task "port layout"}
   {:agent/id "a2" :agent/name "beta" :agent/status :working}
   {:agent/id "a3" :agent/name "gamma" :agent/status :blocked}
   {:agent/id "a4" :agent/name "" :agent/status :idle}
   {:agent/id "a5" :agent/name "epsilon" :agent/status :idle}])

(defn- render [agents state]
  (view/panels (model/grid-model agents state)))

(deftest one-panel-per-tab-with-counted-titles
  (let [[p1 p2 :as panels] (render roster {:active-tab 0 :focus "a5"})]
    (is (= 2 (count panels)))
    (is (= ["olympus/tab-1" "olympus/tab-2"] (mapv :panel/id panels)))
    (is (= "Olympus  tab 1/2  (5 agents: 2 working, 1 blocked, 0 error, 2 idle)"
           (get-in p1 [:doc :doc/title])))
    (is (str/starts-with? (get-in p2 [:doc :doc/title]) "Olympus  tab 2/2"))
    (testing "tab activity leads a tabbed panel"
      (is (= {:block/type :para :text "active tab" :tone :info} (first (get-in p1 [:doc :doc/blocks]))))
      (is (= {:block/type :para :text "inactive tab" :tone :muted} (first (get-in p2 [:doc :doc/blocks])))))
    (testing "a cell is heading, toned status, fields"
      (is (= [{:block/type :heading :level 2 :text "alpha"}
              {:block/type :para :text "working" :tone :info}
              {:block/type :fields :fields [["id" "a1"] ["task" "port layout"] ["cell" "row 1, col 1"]]}]
             (subvec (get-in p1 [:doc :doc/blocks]) 1 4))))
    (testing "the focused cell is marked and a blank name falls back to the id"
      (is (= "> epsilon" (:text (second (get-in p2 [:doc :doc/blocks])))))
      (is (some #(= "a4" (:text %)) (get-in p1 [:doc :doc/blocks]))))))

(deftest an-observed-agent-shows-what-the-roster-knows
  (let [agents [{:agent/id "l1" :agent/name "scout" :agent/status :working :agent/kind :ling
                 :agent/provider "venice" :agent/model "deepseek-v4-flash" :agent/mode "hive-agent"
                 :agent/project "hive-olympus" :agent/drones 1 :agent/done 2
                 :agent/task "read layout" :agent/activity "turn 3: tool_calls=[read_file]"
                 :agent/seen "<1m ago"}
                {:agent/id "d1" :agent/name "d1" :agent/status :error :agent/kind :drone
                 :agent/parent "l1" :agent/model "glm-5.3" :agent/provider "axon" :agent/done 0}
                {:agent/id "l2" :agent/name "helper" :agent/status :idle :agent/kind :ling
                 :agent/provider "venice" :agent/model "deepseek-v4-flash"}]
        [panel] (render agents model/initial-state)
        blocks (get-in panel [:doc :doc/blocks])]
    (testing "the tab opens with the swarm's routes, most used first"
      (is (= {:block/type :para :text "routes: venice/deepseek-v4-flash x2, axon/glm-5.3" :tone :muted}
             (first blocks))))
    (testing "every known fact of a ling is a field, in reading order"
      (is (= [["id" "l1"] ["model" "venice/deepseek-v4-flash"] ["mode" "hive-agent"]
              ["project" "hive-olympus"] ["drones" "1"] ["done" "2"] ["task" "read layout"]
              ["activity" "turn 3: tool_calls=[read_file]"] ["seen" "<1m ago"] ["cell" "row 1, col 1"]]
             (:fields (nth blocks 3)))))
    (testing "a drone is labelled, names its ling, and a zero done count is omitted"
      (is (= {:block/type :heading :level 2 :text "d1  (drone)"} (nth blocks 4)))
      (is (= [["id" "d1"] ["model" "axon/glm-5.3"] ["ling" "l1"] ["cell" "row 1, col 2"]]
             (:fields (nth blocks 6)))))
    (testing "renders stay hive-vessel ops"
      (is (m/validate vs/ShowPanel panel)))))

(deftest an-exited-agent-says-so-under-its-final-status
  (let [[panel] (render [{:agent/id "x" :agent/name "scout" :agent/status :error :agent/exited? true
                          :agent/activity "Loop failed: axon API error: 402"}]
                        model/initial-state)
        blocks (get-in panel [:doc :doc/blocks])]
    (is (= {:block/type :para :text "error  (exited)" :tone :error} (second blocks)))
    (is (= [["id" "x"] ["activity" "Loop failed: axon API error: 402"] ["cell" "row 1, col 1"]]
           (:fields (nth blocks 2))))))

(deftest a-cell-shows-plan-progress-as-a-bar-and-spend-as-a-field
  (let [[panel] (render [{:agent/id "l1" :agent/name "scout" :agent/status :working
                          :agent/progress {:done 3 :total 5} :agent/cost-usd 0.01234}
                         {:agent/id "l2" :agent/name "done" :agent/status :idle
                          :agent/progress {:done 4 :total 4} :agent/cost-usd 12.5}
                         {:agent/id "l3" :agent/name "plain" :agent/status :idle}]
                        model/initial-state)
        blocks (get-in panel [:doc :doc/blocks])]
    (testing "the bar sits between the status and the fields"
      (is (= {:block/type :para :text "[######----] 3/5" :tone :info} (nth blocks 2)))
      (is (= [["id" "l1"] ["progress" "3/5 (60%)"] ["cost" "$0.0123"] ["cell" "row 1, col 1"]]
             (:fields (nth blocks 3)))))
    (testing "a finished plan reads as success; dollars round to cents from one up"
      (is (= {:block/type :para :text "[##########] 4/4" :tone :success} (nth blocks 6)))
      (is (some #{["cost" "$12.50"]} (:fields (nth blocks 7)))))
    (testing "an agent without a plan gets no bar"
      (is (= [:heading :para :fields] (mapv :block/type (subvec blocks 8)))))
    (is (m/validate vs/ShowPanel panel))))

(hst/deftrifecta-from-schema progress-bar
  hive-olympus.view/progress-bar
  {:in s/Progress
   :out :string
   :rel (fn [{:keys [done total]} out]
          (let [bar (subs out 1 (inc view/bar-width))
                filled (count (filter #{\#} bar))]
            (and (str/ends-with? out (str "] " done "/" total))
                 (= view/bar-width (count bar))
                 (= (= done total) (= filled view/bar-width))
                 (<= (* filled total) (* view/bar-width done) (* (inc filled) total)))))
   :classify (fn [{:keys [done total]} _] (if (= done total) :complete :partial))
   :classify-domain #{:complete :partial}
   :classify-floor 2
   :num-tests 60})

(deftest the-empty-roster-still-shows-a-panel
  (is (= [{:op :ui/show-panel
           :panel/id "olympus/tab-1"
           :doc {:doc/title "Olympus  tab 1/1  (0 agents: 0 working, 0 blocked, 0 error, 0 idle)"
                 :doc/blocks [{:block/type :para :text "No active agents" :tone :muted}]}}]
         (render [] model/initial-state))))

(deftest the-focus-panel-zooms-into-one-agent
  (let [grid (model/grid-model roster {:active-tab 0 :focus "a1"})
        lens-doc {:doc/title "Carto Flow" :doc/blocks [{:block/type :list :items ["#1 OK write-form"]}]}
        sections [{:lens/id "carto-flow" :lens/status :ok :doc lens-doc}
                  {:lens/id :quiet :lens/status :empty}
                  {:lens/id :broken :lens/status :error :error "boom"}]]
    (testing "nothing focused, no panel"
      (is (nil? (view/focus-panel (model/grid-model roster model/initial-state) sections))))
    (testing "the focused agent's cell leads, then its activity, then each lens under its own heading"
      (let [panel (view/focus-panel grid sections)
            blocks (get-in panel [:doc :doc/blocks])]
        (is (= "olympus/focus" (:panel/id panel)))
        (is (= "Olympus  focus  alpha" (get-in panel [:doc :doc/title])))
        (is (= {:block/type :heading :level 2 :text "> alpha"} (first blocks)))
        (is (= [{:block/type :heading :level 2 :text "Activity"}
                {:block/type :para :tone :muted :text "No activity recorded for this agent"}
                {:block/type :heading :level 2 :text "Carto Flow"}
                {:block/type :list :items ["#1 OK write-form"]}
                {:block/type :heading :level 2 :text "lens broken"}
                {:block/type :para :tone :error :text "lens failed: boom"}]
               (subvec blocks 3)))
        (is (m/validate vs/ShowPanel panel))))
    (testing "an agent that has said things shows its log, newest first"
      (let [logged (mapv (fn [a] (cond-> a
                                   (= "a1" (:agent/id a))
                                   (assoc :agent/recent ["<1m ago  progress: turn 13"
                                                         "2m ago  progress: turn 12"])))
                         roster)
            panel (view/focus-panel (model/grid-model logged {:active-tab 0 :focus "a1"}) sections)
            blocks (get-in panel [:doc :doc/blocks])]
        (is (= [{:block/type :heading :level 2 :text "Activity (2)"}
                {:block/type :list :items ["<1m ago  progress: turn 13"
                                           "2m ago  progress: turn 12"]}]
               (subvec blocks 3 5)))
        (is (m/validate vs/ShowPanel panel))
        (testing "and the grid cell stays compact -- the log is the zoom's alone"
          (is (not-any? #(= :list (:block/type %))
                        (mapcat view/cell-blocks (:tab/cells (first (:grid/tabs (model/grid-model logged {:active-tab 0 :focus "a1"}))))))))))
    (testing "an empty lens is silent, and so is an empty seat"
      (is (some #(= "No lens has anything on this agent" (:text %))
                (get-in (view/focus-panel grid [(second sections)]) [:doc :doc/blocks])))
      (is (some #(= "No lenses registered" (:text %))
                (get-in (view/focus-panel grid []) [:doc :doc/blocks]))))
    (testing "the zoom closes in the delta when focus clears"
      (let [with-focus (conj (view/panels grid) (view/focus-panel grid sections))]
        (is (= [{:op :ui/close-panel :panel/id "olympus/focus"}]
               (view/delta with-focus (view/panels grid))))))))

(deftest the-transcript-panel-shows-what-a-subagent-actually-said
  (testing "nothing asked, nothing painted"
    (is (nil? (view/transcript-panel nil))))
  (let [panel (view/transcript-panel
               {:agent-id "vd-ops-a" :count 2 :total 9 :truncated? true
                :exchanges [{:turn 9 :role "assistant" :text "the repaint is unconditional"
                             :tools ["carto search" "read-form"]}
                            {:turn 8 :role "user" :text "find the flicker"}]})
        blocks (get-in panel [:doc :doc/blocks])]
    (is (= "olympus/transcript" (:panel/id panel)))
    (is (= :ui/show-panel (:op panel)) "no new primitive: every vessel already paints this")
    (is (str/includes? (get-in panel [:doc :doc/title]) "vd-ops-a"))
    (testing "the observer is told what was left out"
      (is (some #(and (= :para (:block/type %))
                      (str/includes? (:text %) "2 of 9")
                      (str/includes? (:text %) "raise the limit"))
                blocks)))
    (testing "each turn names its speaker and the tools it called"
      (is (some #(= "turn 9  assistant" (:text %)) blocks))
      (is (some #(= [["tools" "carto search, read-form"]] (:fields %)) blocks))
      (is (some #(= "find the flicker" (:text %)) blocks))))
  (testing "a ranked hit shows its score"
    (is (some #(= "turn 2  assistant  score 0.91" (:text %))
              (get-in (view/transcript-panel
                       {:agent-id "a" :count 1 :total 1
                        :exchanges [{:turn 2 :role "assistant" :text "x" :score 0.91}]})
                      [:doc :doc/blocks]))))
  (testing "an error is painted, not swallowed: asking and seeing nothing is the worst answer"
    (let [blocks (get-in (view/transcript-panel {:agent-id "gone" :error "no transcript store for gone"})
                         [:doc :doc/blocks])]
      (is (some #(and (= :error (:tone %)) (str/includes? (:text %) "no transcript store")) blocks))))
  (testing "an empty transcript reads as empty, not as a failure"
    (let [blocks (get-in (view/transcript-panel {:agent-id "quiet" :count 0 :total 0
                                                 :exchanges [] :note "no transcript recorded for this agent"})
                         [:doc :doc/blocks])]
      (is (some #(= "no transcript recorded for this agent" (:text %)) blocks))
      (is (not-any? #(= :error (:tone %)) blocks)))))

(def ^:private one-turn
  "One full turn of a loop, as hive-agent.flow pushes it."
  (let [e (fn [kind extra] (merge {:flow/agent-id "ling-1" :flow/run-id "r1" :flow/turn 1
                                   :flow/at 1789900000000 :flow/kind kind}
                                  extra))]
    [(e :turn-started {})
     (e :llm-request {})
     (e :llm-response {:flow/text "reading the panel code" :flow/chars 22 :flow/tools ["read_file" "bash"]})
     (e :tool-requested {:flow/tool "read_file" :flow/args {:path "src/a.clj"}})
     (e :tool-completed {:flow/tool "read_file" :flow/chars 6 :flow/text "(ns a)" :flow/error? false})
     (e :tool-requested {:flow/tool "bash" :flow/args {:command "make" :token "<redacted>"}})
     (e :tool-completed {:flow/tool "bash" :flow/chars 6 :flow/text "exit 2" :flow/error? true})
     (e :message-in {:flow/from "coordinator" :flow/text "wrap up"})
     (e :outcome {:flow/status :completed})]))

(deftest the-flow-panel-reads-one-turn-top-to-bottom
  (is (nil? (view/flow-panel nil)) "nothing followed, nothing painted")
  (let [panel (view/flow-panel {:agent-id "ling-1" :events one-turn :dropped 0})]
    (is (= {:op :ui/show-panel
            :panel/id "olympus/flow"
            :doc {:doc/title "Olympus  flow  ling-1"
                  :doc/blocks
                  [{:block/type :heading :level 1 :text "Live loop  ling-1"}
                   {:block/type :heading :level 2 :text "turn 1"}
                   {:block/type :para :tone :muted :text "asking the model"}
                   {:block/type :para :text "reading the panel code"}
                   {:block/type :para :tone :muted :text "calls read_file, bash"}
                   {:block/type :fields :fields [["tool" "read_file"] ["args" "{:path \"src/a.clj\"}"]]}
                   {:block/type :para :tone :muted :text "read_file answered, 6 characters"}
                   {:block/type :code :text "(ns a)"}
                   {:block/type :fields :fields [["tool" "bash"] ["args" "{:command \"make\", :token \"<redacted>\"}"]]}
                   {:block/type :para :tone :warn :text "bash failed, 6 characters"}
                   {:block/type :code :text "exit 2"}
                   {:block/type :para :tone :info :text "message from coordinator: wrap up  (queued)"}
                   {:block/type :para :tone :success :text "outcome: completed"}]}}
           panel))
    (is (m/validate vs/ShowPanel panel) "no new primitive: every vessel already paints this")
    (is (m/validate s/ShowPanel panel)))
  (testing "a heading each time the turn changes, newest at the bottom"
    (let [blocks (view/flow-blocks [{:flow/agent-id "a" :flow/kind :turn-started :flow/turn 1}
                                    {:flow/agent-id "a" :flow/kind :llm-response :flow/turn 1 :flow/text "one"}
                                    {:flow/agent-id "a" :flow/kind :turn-started :flow/turn 2}
                                    {:flow/agent-id "a" :flow/kind :llm-response :flow/turn 2 :flow/text "two"}])]
      (is (= ["turn 1" "one" "turn 2" "two"] (mapv :text blocks)))))
  (testing "long text is clipped, and says so"
    (let [long-text (apply str (repeat 2000 "x"))
          blocks (view/flow-blocks [{:flow/agent-id "a" :flow/kind :llm-response :flow/turn 1
                                     :flow/text long-text :flow/chars 9000}])]
      (is (= (inc view/flow-max-text) (count (:text (second blocks)))))
      (is (some #(= "clipped here; 9000 characters in full" (:text %)) blocks))))
  (testing "an error, an empty follow and a refusal all read on screen"
    (let [texts (fn [flow] (mapv (juxt :tone :text) (get-in (view/flow-panel flow) [:doc :doc/blocks])))]
      (is (some #{[:error "flow source unavailable"]}
                (texts {:agent-id "a" :events [] :error "flow source unavailable"})))
      (is (some #{[:muted "no loop events yet; they appear here as the agent runs"]}
                (texts {:agent-id "a" :events []})))
      (is (= [:warn "message not sent: not running"]
             (last (texts {:agent-id "a" :events one-turn :notice "message not sent: not running"})))))))

(deftest the-flow-panel-reads-what-hive-agent-really-emits
  ;; The shapes hive-agent.flow publishes: :flow/args is a redacted JSON
  ;; string, :flow/thinking is optional, :flow/run-id is "unknown" when the
  ;; run has none, and :llm-request may name a model and attempt.
  (let [flow {:agent-id "ling-1"
              :events [{:flow/kind :turn-started :flow/agent-id "ling-1"
                        :flow/run-id "unknown" :flow/turn 1 :flow/at 1}
                       {:flow/kind :llm-request :flow/agent-id "ling-1"
                        :flow/run-id "unknown" :flow/turn 1 :flow/at 2
                        :flow/model "claude-opus-4" :flow/attempt 1}
                       {:flow/kind :llm-response :flow/agent-id "ling-1"
                        :flow/run-id "unknown" :flow/turn 1 :flow/at 3
                        :flow/text "reading" :flow/chars 7 :flow/tools ["read_file"]
                        :flow/error? false :flow/thinking "the file is small"}
                       {:flow/kind :tool-requested :flow/agent-id "ling-1"
                        :flow/run-id "unknown" :flow/turn 1 :flow/at 4
                        :flow/tool "read_file" :flow/args "{\"path\":\"<redacted>\"}"
                        :flow/call-id "call-1"}
                       {:flow/kind :outcome :flow/agent-id "ling-1"
                        :flow/run-id "unknown" :flow/turn 1 :flow/at 5
                        :flow/status :outcome/completed :flow/turns 1}]}
        blocks (get-in (view/flow-panel flow) [:doc :doc/blocks])]
    (is (some #(= ["tool" "read_file"] (first (:fields %))) blocks))
    (is (some #(str/includes? (str (:fields %)) "<redacted>") blocks)
        "hive-agent's redacted JSON arguments are shown as they arrive")
    (is (some #(= {:block/type :para :tone :muted :text "calls read_file"} %) blocks))
    (is (some #(= {:block/type :para :tone :success :text "outcome: completed"} %) blocks)
        "a namespaced status reads as its plain word")
    (is (some #(= {:block/type :para :tone :muted :text "asking the model"} %) blocks))
    (is (some #(= {:block/type :para :text "reading"} %) blocks))
    (is (m/validate s/Flow flow) "the published shape is the schema's")))

(hst/deftrifecta-from-schema flow-panel
  hive-olympus.view/flow-panel
  {:in s/Flow
   :out s/ShowPanel
   :rel (fn [flow out]
          (and (= "olympus/flow" (:panel/id out))
               (m/validate vs/ShowPanel out)
               (str/ends-with? (get-in out [:doc :doc/title]) (:agent-id flow))))
   :classify (fn [flow _] (if (seq (:events flow)) :events :empty))
   :classify-domain #{:events :empty}
   :classify-floor 2
   :num-tests 60})

(deftest status-tones
  (is (= {:idle :muted :working :info :blocked :warn :error :error :spawning :muted}
         view/status-tone))
  (is (str/ends-with? (view/summary {:total 1 :working 0 :blocked 0 :error 0 :idle 0 :spawning 1})
                      ", 1 spawning")))

(deftest ops-conform-to-hive-vessel-primitives
  (testing "the local op schemas are faithful to hive-vessel's"
    (doseq [panel (mg/sample s/ShowPanel {:size 8 :seed 7})]
      (is (m/validate vs/ShowPanel panel) (pr-str panel)))
    (doseq [close (mg/sample s/ClosePanel {:size 8 :seed 7})]
      (is (m/validate vs/ClosePanel close))))
  (testing "real renders validate as hive-vessel ops"
    (doseq [n [0 1 3 5 9]
            op (view/delta (render (take 9 (cycle roster)) model/initial-state)
                           (render (take n roster) model/initial-state))]
      (is (m/validate vs/Op op) (pr-str op)))))

(deftest delta-is-minimal
  (let [five (render roster model/initial-state)
        four (render (take 4 roster) model/initial-state)]
    (testing "first delivery is every panel"
      (is (= five (view/delta nil five))))
    (testing "no change, no ops"
      (is (= [] (view/delta five five))))
    (testing "a shrinking tab count closes the vanished panel first"
      (let [ops (view/delta five four)]
        (is (= {:op :ui/close-panel :panel/id "olympus/tab-2"} (first ops)))
        (is (= four (rest ops)))))
    (testing "only changed panels are re-sent"
      (let [moved (render roster {:active-tab 0 :focus "a5"})]
        (is (= ["olympus/tab-2"] (mapv :panel/id (view/delta five moved))))))))

(hst/deftrifecta-from-schema panels
  hive-olympus.view/panels
  {:in s/GridModel
   :out s/Panels
   :rel (fn [grid out]
          (let [n (count (:grid/tabs grid))]
            (and (= n (count out))
                 (= (mapv view/panel-id (range n)) (mapv :panel/id out))
                 (every? #(m/validate vs/ShowPanel %) out)
                 (every? (fn [[i p]] (str/includes? (get-in p [:doc :doc/title]) (str "tab " (inc i) "/" n)))
                         (map-indexed vector out)))))
   :classify (fn [grid _] (if (> (count (:grid/tabs grid)) 1) :tabbed :single))
   :classify-domain #{:tabbed :single}
   :classify-floor 2
   :num-tests 40})

(def ^:private original-panels view/panels)

(mut/deftest-mutations panels-hand-mutants
  hive-olympus.view/panels
  [["zero-based-ids" (fn [g] (mapv #(update % :panel/id (fn [id] (str/replace id #"\d+$" (fn [d] (str (dec (parse-long d)))))))
                                   (original-panels g)))]
   ["drops-last-tab" (fn [g] (vec (butlast (original-panels g))))]
   ["blocked-reads-info" (fn [g] (mapv (fn [p] (update-in p [:doc :doc/blocks]
                                                          (fn [bs] (mapv #(if (= "blocked" (:text %)) (assoc % :tone :info) %) bs))))
                                       (original-panels g)))]]
  (fn []
    (let [ps (render roster model/initial-state)]
      (is (= ["olympus/tab-1" "olympus/tab-2"] (mapv :panel/id ps)))
      (is (some #(= {:block/type :para :text "blocked" :tone :warn} %)
                (get-in (first ps) [:doc :doc/blocks]))))))
