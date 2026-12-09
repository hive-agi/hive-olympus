(ns hive-olympus.schema
  "Malli value objects for Olympus: agents, the canonical layout, positions,
   the navigation state, the grid model, and the two vessel ops the view emits.

   The op schemas restate the hive-vessel primitive SHAPE (:ui/show-panel,
   :ui/close-panel) without depending on hive-vessel; the test suite checks
   them against hive-vessel's own schemas.")

(def Status
  [:enum :idle :working :blocked :error :spawning])

(def AgentId
  [:string {:min 1}])

(def Kind
  [:enum :ling :drone])

(def Progress
  "Plan progress: DONE of TOTAL entries, DONE never above TOTAL."
  [:and
   {:gen/schema [:tuple [:int {:min 0 :max 8}] [:int {:min 1 :max 8}]]
    :gen/fmap (fn [[done total]] {:done (min done total) :total total})}
   [:map [:done nat-int?] [:total pos-int?]]
   [:fn {:error/message "done exceeds total"} (fn [{:keys [done total]}] (<= done total))]])

(def CostUsd
  "Spend so far in US dollars."
  [:double {:min 0.0 :max 1.0e6}])

(def Agent
  "An observed swarm member. Only id, name and status are required; every
   other key is what the roster source could tell, and the view shows only
   what is present. :agent/exited? marks an agent that already left the swarm
   and is still shown with how it ended. :agent/activity is the latest thing
   it said; :agent/recent is its recent log, newest first, shown only in the
   focus zoom so the grid cells stay one screen. :agent/progress is its plan
   progress and :agent/cost-usd what it has spent."
  [:map
   [:agent/id AgentId]
   [:agent/name :string]
   [:agent/status Status]
   [:agent/task {:optional true} [:maybe :string]]
   [:agent/kind {:optional true} Kind]
   [:agent/parent {:optional true} AgentId]
   [:agent/model {:optional true} :string]
   [:agent/provider {:optional true} :string]
   [:agent/mode {:optional true} :string]
   [:agent/project {:optional true} :string]
   [:agent/activity {:optional true} :string]
   [:agent/recent {:optional true} [:vector :string]]
   [:agent/seen {:optional true} :string]
   [:agent/done {:optional true} nat-int?]
   [:agent/drones {:optional true} nat-int?]
   [:agent/progress {:optional true} Progress]
   [:agent/cost-usd {:optional true} CostUsd]
   [:agent/exited? {:optional true} :boolean]])

(def Roster
  [:vector {:gen/max 12} Agent])

(def Cell
  [:tuple nat-int? nat-int?])

(def GridLayout
  [:map
   [:rows nat-int?]
   [:cols nat-int?]
   [:empty-cells {:optional true} [:set Cell]]])

(def TabbedLayout
  [:map
   [:tabs pos-int?]
   [:per-tab pos-int?]])

(def Layout
  [:or TabbedLayout GridLayout])

(def Position
  [:map
   [:row nat-int?]
   [:col nat-int?]
   [:tab [:maybe nat-int?]]])

(def Positions
  [:map-of AgentId Position])

(def OlympusState
  [:map
   [:active-tab nat-int?]
   [:focus [:maybe AgentId]]])

(def GridCell
  [:map
   [:cell/row nat-int?]
   [:cell/col nat-int?]
   [:cell/agent Agent]
   [:cell/focused? :boolean]])

(def Tab
  [:map
   [:tab/index nat-int?]
   [:tab/active? :boolean]
   [:tab/cells [:vector {:gen/max 4} GridCell]]])

(def Counts
  [:map
   [:total nat-int?]
   [:working nat-int?]
   [:blocked nat-int?]
   [:error nat-int?]
   [:idle nat-int?]
   [:spawning nat-int?]])

(def GridModel
  [:map
   [:grid/layout Layout]
   [:grid/tabs [:vector {:min 1 :gen/max 3} Tab]]
   [:grid/active-tab nat-int?]
   [:grid/focus [:maybe AgentId]]
   [:grid/counts Counts]
   [:grid/routes {:optional true} [:vector [:tuple :string pos-int?]]]])

(def Tone
  [:enum :plain :muted :info :success :warn :error])

(def Block
  "The hive-vessel block vocabulary, restated: every block a lens or the
   operator room emits must be one a vessel can paint."
  [:multi {:dispatch :block/type}
   [:heading [:map [:block/type [:= :heading]] [:text :string]
              [:level {:optional true} [:int {:min 1 :max 3}]]]]
   [:para [:map [:block/type [:= :para]] [:text :string] [:tone {:optional true} Tone]]]
   [:fields [:map [:block/type [:= :fields]] [:fields [:vector [:tuple :string :string]]]]]
   [:list [:map [:block/type [:= :list]] [:items [:vector :string]]]]
   [:code [:map [:block/type [:= :code]] [:text :string] [:lang {:optional true} :string]]]
   [:diff [:map [:block/type [:= :diff]]
           [:text {:optional true} :string]
           [:lines {:optional true} [:vector [:map
                                              [:line/kind [:enum :context :added :removed :hunk]]
                                              [:line/text :string]]]]]]
   [:link [:map [:block/type [:= :link]] [:text :string] [:file [:string {:min 1}]]
           [:line {:optional true} [:int {:min 1}]]]]])

(def Doc
  [:map
   [:doc/title :string]
   [:doc/blocks [:vector Block]]])

(def PanelId
  "A grid tab, the focus zoom, the transcript, the live flow of one agent,
   or the operator room."
  [:re {:gen/schema [:int {:min 1 :max 99}]
        :gen/fmap #(str "olympus/tab-" %)}
   #"^olympus/(tab-[1-9][0-9]*|focus|transcript|flow|operator)$"])

(def ShowPanel
  [:map
   [:op [:= :ui/show-panel]]
   [:panel/id PanelId]
   [:doc Doc]])

(def ClosePanel
  [:map
   [:op [:= :ui/close-panel]]
   [:panel/id PanelId]])

(def Op
  [:multi {:dispatch :op}
   [:ui/show-panel ShowPanel]
   [:ui/close-panel ClosePanel]])

(def Ops
  [:vector Op])

(def Panels
  [:vector {:min 1} ShowPanel])

(def LensId
  [:or :keyword [:string {:min 1}]])

(def LensStatus
  "What a lens answered for the focused agent: a document, nothing, or a
   failure."
  [:enum :ok :empty :error])

(def LensSection
  [:map
   [:lens/id LensId]
   [:lens/status LensStatus]
   [:doc {:optional true} Doc]
   [:error {:optional true} :string]])

(def LensSections
  [:vector {:gen/max 4} LensSection])

(def FlowKind
  "What happened in the loop. The kinds are hive-agent.flow's, restated
   without depending on hive-agent. OPEN on purpose: hive-agent may add a
   kind, and an instrumented render must tolerate one rather than throw and
   stop every panel (M6). The known kinds are the ones this view renders by
   name; anything else is shown as a plain row."
  [:or
   [:enum :turn-started :llm-request :llm-response :tool-requested :tool-completed
    :message-in :message-delivered :message-dropped :outcome]
   :keyword])

(def FlowEvent
  "One loop fact of one agent, as hive-agent.flow pushes it. Open on purpose
   (M6): a kind's own fields ride beside the common ones, the view reads only
   what it knows, and a key hive-agent adds does not fail the schema.
   :flow/pending? marks a message Olympus sent and painted before the loop
   echoed it. :flow/successor-id names the run that continues a parked one
   (M4)."
  [:map {:closed false}
   [:flow/agent-id AgentId]
   [:flow/kind FlowKind]
   [:flow/run-id {:optional true} [:maybe :string]]
   [:flow/model {:optional true} [:maybe :string]]
   [:flow/attempt {:optional true} [:maybe nat-int?]]
   [:flow/call-id {:optional true} [:maybe :string]]
   [:flow/thinking {:optional true} [:maybe :string]]
   [:flow/turn {:optional true} [:maybe nat-int?]]
   [:flow/at {:optional true} [:maybe nat-int?]]
   [:flow/text {:optional true} [:maybe :string]]
   [:flow/chars {:optional true} [:maybe nat-int?]]
   [:flow/tool {:optional true} [:maybe :string]]
   [:flow/tools {:optional true} [:maybe [:sequential :string]]]
   [:flow/args {:optional true} [:maybe :string]]
   [:flow/error? {:optional true} [:maybe :boolean]]
   [:flow/from {:optional true} [:maybe [:or :string :keyword]]]
   [:flow/status {:optional true} :any]
   [:flow/successor-id {:optional true} [:maybe :string]]
   [:flow/pending? {:optional true} :boolean]])

(def Flow
  "What the flow panel shows: the followed agent, its bounded events oldest
   first, how many were dropped to stay in bound, the last error the port
   answered and the last notice (a refused message), if any."
  [:map
   [:agent-id AgentId]
   [:events [:vector {:gen/max 6} FlowEvent]]
   [:dropped {:optional true} nat-int?]
   [:error {:optional true} [:maybe :string]]
   [:notice {:optional true} [:maybe :string]]])
