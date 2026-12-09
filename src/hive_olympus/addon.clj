(ns hive-olympus.addon
  "hive.olympus IAddon: polls the roster, renders the canonical grid as panels,
   and delivers the delta to every presenter registered on its seat.

   Config (manifest :addon/config merged with runtime config):
     :olympus/refresh-ms  poll period in ms (default 2000; <= 0 disables the loop)
     :olympus/roster-fn   0-arity fn -> seq of Agent, or a qualified symbol
                          naming one (default: the live swarm adapter)
     :olympus/linger-ms   how long the live adapter keeps an agent that left
                          the swarm, showing how it ended (default 120000; 0 off)

   Hooks (active only):
     :olympus/register-presenter!    (fn [id target]) -> id | nil
     :olympus/unregister-presenter!  (fn [id]) -> id | nil
     :olympus/state                  (fn []) -> OlympusState
     :olympus/model                  (fn []) -> GridModel
     :olympus/panels                 (fn []) -> current :ui/show-panel ops
     :olympus/presenters             (fn []) -> presenter id -> delivery status
     :olympus/refresh!               (fn []) -> presenter status map
     :olympus/focus!                 (fn [agent-id-or-nil]) -> OlympusState
     :olympus/next-tab!              (fn []) -> OlympusState
     :olympus/prev-tab!              (fn []) -> OlympusState
     :olympus/follow!                (fn [agent-id]) -> follow answer (paints olympus/flow)
     :olympus/unfollow!              (fn []) -> closes olympus/flow
     :olympus/say!                   (fn [{:agent-id :text :origin :allow-cross-project?}]) -> {:sent? ...}
                                     ORIGIN is stamped by the vessel layer
                                     (the operator path is :human), never read
                                     from caller text.

   Flow config:
     :olympus/flow-port        map of {:subscribe! :unsubscribe! :recent :say!},
                               a 0-arity fn, or a symbol naming one (default:
                               the live hive-agent.flow adapter)
     :olympus/flow-max-events  events kept for the followed agent (default 200)
     :olympus/flow-debounce-ms flow repaint coalescing window (default 250)"
  (:require [clojure.string :as str]
            [hive-addon.protocol :as addon]
            [hive-olympus.flow :as flow]
            [hive-olympus.model :as model]
            [hive-olympus.origin :as origin]
            [hive-spi.log.ports :as log]
            [hive-olympus.presenter :as presenter]
            [hive-olympus.roster :as roster]
            [hive-olympus.view :as view]
            [hive-olympus.operator :as operator]
            [hive-spi.vessel :as render-port]
            [hive-spi.notify :as notify]
            [hive-vessel.renderer :as renderer]
            [hive-olympus.lens :as lens]
            [hive-olympus.tool :as olympus-tool]
            [hive-olympus.transcript :as transcript]
            [hive-olympus.changes :as changes])
  (:import (java.util.concurrent Executors ScheduledExecutorService ThreadFactory TimeUnit)))

(def addon-id-value "hive.olympus")

(def default-refresh-ms 2000)

(defn- roster-fn-of [config on-warning]
  (let [f (:olympus/roster-fn config)]
    (cond
      (fn? f) f
      (symbol? f) (let [v (requiring-resolve f)] (fn [] (v)))
      (string? f) (let [v (requiring-resolve (symbol f))] (fn [] (v)))
      :else (roster/live-roster-fn on-warning nil nil (:olympus/linger-ms config)))))

(defn- transcript-port-of
  "The transcript port from CONFIG: an explicit map of ops, a 0-arity fn, a
   symbol or string naming one, or the live hive-agent adapter."
  [config]
  (let [p (:olympus/transcript-port config)]
    (cond
      (map? p) p
      (fn? p) (p)
      (symbol? p) ((requiring-resolve p))
      (string? p) ((requiring-resolve (symbol p)))
      :else (transcript/live-transcript-port))))

(defn- flow-port-of
  "The flow port from CONFIG: an explicit map of ops, a 0-arity fn, a symbol
   or string naming one, or the live hive-agent.flow adapter."
  [config]
  (let [p (:olympus/flow-port config)]
    (cond
      (map? p) p
      (fn? p) (p)
      (symbol? p) ((requiring-resolve p))
      (string? p) ((requiring-resolve (symbol p)))
      :else (flow/live-flow-port))))

(defn- refresh-renderers! [state]
  (let [{:keys [renderer-source registered-renderers seat panels]} @state
        current (if renderer-source @renderer-source {})]
    (doseq [id (keys registered-renderers) :when (not (contains? current id))]
      (presenter/unregister! seat id))
    (doseq [[id target] current
            :when (not (identical? target (get registered-renderers id)))]
      (presenter/register! seat id
        (fn [ops]
          (let [result (render-port/render! target ops)]
            (when (:error result)
              (throw (ex-info "Vessel rendering failed" (:error result))))
            result))
        panels))
    (swap! state assoc :registered-renderers current)))

(defn- render-locked!
  "Render the panels from STATE's current observations and broadcast the
   delta. Caller holds the state lock. A flow event repaints through this
   alone: it must not cost a roster poll."
  [state]
  (let [{:keys [seat olympus operator-room lenses roster operator-snapshot operator-error
                transcript flow]} @state
        grid (model/grid-model roster @olympus)
        sections (when-let [cell (model/focused-cell grid)]
                   (lens/observe (if lenses @lenses {}) (:cell/agent cell)))
        current (cond-> (view/panels grid)
                  sections
                  (conj (view/focus-panel grid sections))
                  transcript
                  (conj (view/transcript-panel transcript))
                  flow
                  (conj (view/flow-panel flow))
                  operator-room
                  (conj (operator/panel
                         (cond-> (or operator-snapshot {:requests [] :events []})
                           operator-error (update :unavailable (fnil conj []) :snapshot)))))]
    (swap! state assoc :model grid :panels current :lens-sections sections)
    (refresh-renderers! state)
    (presenter/broadcast! seat current)
    (presenter/status seat)))

(defn- refresh-locked!
  "Refresh independent observations, render and broadcast. Caller holds the state lock."
  [state]
  (let [{:keys [roster-fn operator-room]} @state]
    (try
      (let [agents (vec (roster-fn))]
        (swap! state assoc :roster agents :roster-error nil))
      (catch Throwable t
        (swap! state assoc :roster-error (or (ex-message t) (str t)))))
    (when operator-room
      (try
        (swap! state assoc :operator-snapshot ((:snapshot operator-room)) :operator-error nil)
        (catch Throwable t
          (swap! state assoc :operator-error (or (ex-message t) (str t))))))
    (render-locked! state)))

(defn- navigate! [state f]
  (locking state
    (when (= :active (:lifecycle @state))
      (let [{:keys [olympus roster]} @state]
        (swap! olympus f roster)
        (refresh-locked! state)
        @olympus))))

(defn- show-transcript!
  "Ask the transcript port's OP with PARAMS, keep the answer as what the
   transcript panel shows, and repaint. The port is called outside the lock:
   a store read must not stall the refresh loop. Returns the answer, so a
   caller is told exactly what the panel was given."
  [state op params]
  (let [port (:transcript-port @state)
        answer (if-let [f (get port op)]
                 (try (f params) (catch Throwable t {:error (or (ex-message t) (str t))}))
                 {:error "no transcript port configured"})]
    (locking state
      (swap! state assoc :transcript answer)
      (when (= :active (:lifecycle @state))
        (refresh-locked! state)))
    answer))

(defn- close-transcript!
  "Drop the transcript panel. It vanishes from the panel list, which the
   presenter delta turns into a close."
  [state]
  (locking state
    (swap! state dissoc :transcript)
    (when (= :active (:lifecycle @state))
      (refresh-locked! state)))
  nil)

(defn- request-flow-repaint!
  "Queue one flow repaint the flow debounce from now. Events arriving while
   one is queued are absorbed by it, so a burst of loop facts is one
   delivery. Only the panels are rendered again: the roster is not polled."
  [state]
  (let [{:keys [executor flow-pending flow-debounce-ms]} @state]
    (when (and executor flow-pending (compare-and-set! flow-pending false true))
      (try
        (.schedule ^ScheduledExecutorService executor
                   ^Runnable (fn []
                               (reset! flow-pending false)
                               (try
                                 (locking state
                                   (when (and (= :active (:lifecycle @state))
                                              (identical? executor (:executor @state)))
                                     (render-locked! state)))
                                 (catch Throwable _ nil)))
                   (long (or flow-debounce-ms flow/default-debounce-ms)) TimeUnit/MILLISECONDS)
        (catch java.util.concurrent.RejectedExecutionException _
          (reset! flow-pending false))))))

(defn- update-flow!
  "Apply F to the follow of generation GEN, when it is still the current
   one: an event from a follow that was replaced or closed is dropped."
  [state gen f]
  (swap! state (fn [s]
                 (if (and (= :active (:lifecycle s)) (= gen (get-in s [:flow :gen])))
                   (update s :flow f)
                   s))))

(defn- append-flow-event!
  "Append EVENT to the follow of generation GEN when it is still the current
   one and the event belongs to the followed agent. Answers true only when
   the follow actually changed, so a foreign agent's event costs no repaint
   (M5). Never takes the state lock."
  [state gen event]
  (let [changed? (volatile! false)]
    (swap! state (fn [s]
                   (if (and (= :active (:lifecycle s)) (= gen (get-in s [:flow :gen])))
                     (let [f (:flow s)
                           f' (flow/append f event)]
                       (when (not= f f') (vreset! changed? true))
                       (assoc s :flow f'))
                     s)))
    @changed?))

(defn- on-flow-event!
  "The subscriber handed to the flow port for the follow of generation GEN.
   It never throws into the loop and never takes the state lock: it records
   the event and, only when the follow changed, asks for a coalesced repaint
   (M5)."
  [state gen event]
  (try
    (when (append-flow-event! state gen event)
      (request-flow-repaint! state))
    (catch Throwable _ nil))
  nil)

(defn- flow-key
  "Subscription key of the follow of generation GEN on STATE."
  [state gen]
  (keyword "hive-olympus.addon" (str "flow-" (System/identityHashCode state) "-" gen)))

(defn- release-follow!
  "Unsubscribe the current follow, if any. Returns the port's answer or nil."
  [state]
  (let [{:keys [flow flow-port]} @state]
    (when flow
      (when-let [unsub (:unsubscribe! flow-port)]
        (try (unsub (flow-key state (:gen flow)))
             (catch Throwable t {:error (or (ex-message t) (str t))}))))))

(defn- repaint!
  "Render now under the lock, when active."
  [state]
  (locking state
    (when (= :active (:lifecycle @state))
      (render-locked! state))))

(defn- follow!
  "Follow AGENT-ID: subscribe to its loop, seed the panel from its recent
   ring, and paint olympus/flow. Replaces a follow already open. Every
   failure is painted in the panel and answered as {:error ...}. Holds the
   state lock so two follows cannot interleave; the subscriber itself never
   takes it."
  [state agent-id]
  (cond
    (str/blank? (str agent-id)) {:error "name an agent to follow"}
    (not= :active (:lifecycle @state)) {:error "olympus is not running"}
    :else
    (locking state
      (release-follow! state)
      (let [{:keys [flow-port flow-max-events] gen :flow-gen} (swap! state update :flow-gen (fnil inc 0))
            fresh (flow/follow-state agent-id gen flow-max-events)
            missing (or (flow/port-error flow-port :subscribe!) (flow/port-error flow-port :recent))
            ask (fn [f] (try (f) (catch Throwable t {:error (or (ex-message t) (str t))})))]
        (swap! state assoc :flow (cond-> fresh missing (assoc :error missing)))
        (if missing
          (do (repaint! state) {:error missing :following agent-id :panel view/flow-panel-id})
          (let [sub (ask #((:subscribe! flow-port) (flow-key state gen)
                                                   (fn [e] (on-flow-event! state gen e))))
                recent (when-not (:error sub) (ask #((:recent flow-port) agent-id flow-max-events)))
                error (or (:error sub) (when (map? recent) (:error recent)))]
            (update-flow! state gen (fn [f]
                                      (cond-> f
                                        (sequential? recent) (flow/seed recent)
                                        error (assoc :error error))))
            (repaint! state)
            (cond-> {:following agent-id
                     :panel view/flow-panel-id
                     :subscribed? (not (:error sub))
                     :events (count (get-in @state [:flow :events]))}
              error (assoc :error error))))))))

(defn- unfollow!
  "Stop following: unsubscribe and close olympus/flow."
  [state]
  (let [was (get-in @state [:flow :agent-id])
        answer (release-follow! state)]
    (swap! state dissoc :flow)
    (repaint! state)
    (cond-> {:unfollowed was :panel view/flow-panel-id :closed? true}
      (:error answer) (assoc :error (:error answer)))))

(defn- roster-project
  "The project the roster places AGENT-ID in, or nil when the roster does not
   place it. Read from the last observed roster, so it needs no extra call."
  [state agent-id]
  (some (fn [a] (when (= agent-id (:agent/id a)) (:agent/project a)))
        (:roster @state)))

(defn- caller-project
  "The project the roster places ORIGIN's principal in, or nil. Only an
   :agent caller is scoped; a coordinator or a human is unscoped."
  [state origin]
  (when (= :agent (:origin/kind origin))
    (roster-project state (:origin/principal origin))))

(defn- audit-say!
  "One audit line per say: who, to whom, how many characters, and the result.
   Best-effort -- an audit that failed must never fail the say."
  [origin agent-id chars result]
  (try
    (log/info "olympus-say"
              {:origin (:origin/kind origin)
               :principal (:origin/principal origin)
               :target agent-id
               :chars chars
               :sent? (boolean (:sent? result))
               :reason (:reason result)})
    (catch Throwable _ nil))
  nil)

(defn- say!
  "Send TEXT to AGENT-ID's running loop through the flow port, attributed to
   ORIGIN, a structured {:origin/kind :human|:agent|:coordinator
   :origin/principal str} STAMPED BY THE CALLER'S LAYER (the MCP handler reads
   the host caller; the vessel layer names itself) and never read from caller
   text. The addressed agent becomes the followed one, so the reply is on
   screen, and the sent message is painted at once, pending the loop's own
   echo. A refusal is painted too and answered as {:sent? false}.

   Scope (H1e): the target must lie in the caller's project (an agent
   principal) or the caller must be unscoped (a coordinator or a human);
   ALLOW-CROSS-PROJECT? lifts that, and is honoured only for a :human origin,
   so no agent can reach past its own project. One audit line per say."
  [state {:keys [agent-id text origin allow-cross-project?]}]
  (let [text (some-> text str str/trim)
        chars (count (str text))
        cross? (and allow-cross-project? (= :human (:origin/kind origin)))
        refuse (fn [r] (audit-say! origin agent-id chars r) r)]
    (cond
      (str/blank? (str agent-id))
      (refuse {:sent? false :reason :no-agent :error "name an agent to speak to"})

      (str/blank? text)
      (refuse {:sent? false :reason :blank-text :error "say what: the message is blank"})

      (not (origin/valid-origin? origin))
      (refuse {:sent? false :reason :no-origin
               :error "say needs a host-stamped origin; this caller carries none"})

      (and (not cross?)
           (not (origin/in-scope? (caller-project state origin)
                                  (roster-project state agent-id))))
      (refuse {:sent? false :reason :out-of-scope
               :error (str "target " agent-id " is outside the caller's project; "
                           "only a human may set :cross-project")})

      :else
      (do
        (when-not (= agent-id (get-in @state [:flow :agent-id]))
          (follow! state agent-id))
        (let [port (:flow-port @state)
              ;; Read the generation BEFORE the send (L3): a concurrent focus
              ;; that moves the follow mid-send bumps it, so the sent line is
              ;; dropped rather than painted into another agent's panel.
              gen (get-in @state [:flow :gen])
              from (:origin/principal origin)
              at (System/currentTimeMillis)
              answer (if-let [missing (flow/port-error port :say!)]
                       {:sent? false :error missing}
                       (try ((:say! port) {:agent-id agent-id :text text :origin origin})
                            (catch Throwable t {:sent? false :error (or (ex-message t) (str t))})))
              answer (if (and (map? answer) (contains? answer :sent?))
                       answer
                       (assoc (if (map? answer) answer {}) :sent? false))]
          (update-flow! state gen
                        (fn [f]
                          (if (:sent? answer)
                            (-> (flow/sent f text from at) (dissoc :notice))
                            (assoc f :notice (flow/refusal-text answer)))))
          (repaint! state)
          (refuse (assoc answer :agent-id agent-id :from from :panel view/flow-panel-id)))))))

(defn- daemon-factory []
  (reify ThreadFactory
    (newThread [_ r]
      (doto (Thread. ^Runnable r "hive-olympus-refresh")
        (.setDaemon true)))))

(defn- start-loop [state refresh-ms]
  (let [executor (Executors/newSingleThreadScheduledExecutor (daemon-factory))]
    (when (pos? refresh-ms)
      (.scheduleWithFixedDelay
       executor
       (fn [] (try (locking state
                     (when (= :active (:lifecycle @state))
                       (refresh-locked! state)))
                   (catch Throwable _ nil)))
       (long refresh-ms) (long refresh-ms) TimeUnit/MILLISECONDS))
    executor))

(defn- request-refresh!
  "Queue one repaint `changes/debounce-ms` from now. Requests arriving while
   one is queued are absorbed by it, so a burst costs one refresh."
  [state]
  (let [{:keys [executor refresh-pending]} @state]
    (when (and executor refresh-pending (compare-and-set! refresh-pending false true))
      (try
        (.schedule ^ScheduledExecutorService executor
                   ^Runnable (fn []
                               (reset! refresh-pending false)
                               (locking state
                                 (when (and (= :active (:lifecycle @state))
                                            (identical? executor (:executor @state)))
                                   (refresh-locked! state))))
                   (long changes/debounce-ms) TimeUnit/MILLISECONDS)
        (catch java.util.concurrent.RejectedExecutionException _
          (reset! refresh-pending false))))))

(defn- subscribe-changes!
  "Push subscription for STATE's repaints: CONFIG's :olympus/subscribe-fn
   (fn [key on-change] -> close fn), else the host swarm's change source
   when the roster is the live adapter. Returns the close fn or nil (poll)."
  [state config]
  (let [key (keyword "hive-olympus.addon" (str "refresh-" (System/identityHashCode state)))
        on-change (fn [] (request-refresh! state))]
    (if-let [f (:olympus/subscribe-fn config)]
      (f key on-change)
      (when-not (contains? config :olympus/roster-fn)
        (changes/subscribe! key on-change)))))

(defn- start! [state seed runtime-config]
  (locking state
    (if (= :active (:lifecycle @state))
      {:success? true :already-initialized? true}
      (try
        (let [config (merge seed runtime-config)
              poll-ms (long (or (:olympus/refresh-ms config) default-refresh-ms))
              warn! (fn [msg] (swap! state assoc :roster-warning msg))
              renderer-source (or (:vessel/renderers config) renderer/renderers)
              renderer-watch (Object.)
              seat (presenter/create)]
          (reset! state {:lifecycle :active
                         :roster-fn (roster-fn-of config warn!)
                         :transcript-port (transcript-port-of config)
                         :flow-port (flow-port-of config)
                         :flow-max-events (long (or (:olympus/flow-max-events config)
                                                    flow/default-max-events))
                         :flow-debounce-ms (long (or (:olympus/flow-debounce-ms config)
                                                     flow/default-debounce-ms))
                         :flow-pending (atom false)
                         :olympus (atom model/initial-state)
                         :seat seat
                         :lenses (lens/create)
                         :refresh-pending (atom false)
                         :renderer-source renderer-source
                         :renderer-watch renderer-watch
                         :registered-renderers {}
                         :roster []
                         :panels (view/panels (model/grid-model [] model/initial-state))})
          (let [close-push (subscribe-changes! state config)
                refresh-ms (changes/tick-ms config (some? close-push) poll-ms)]
            (swap! state assoc :close-push close-push :pushed? (some? close-push)
                   :refresh-ms refresh-ms :executor (start-loop state refresh-ms)))
          (when (get config :olympus/operator-room?
                     (or (contains? config :olympus/operator-sources)
                         (not (contains? config :olympus/roster-fn))))
            (swap! state assoc :operator-room
                   (operator/open config (fn [] (request-refresh! state)))))
          (add-watch renderer-source renderer-watch
                     (fn [_ _ before after]
                       (when (not= before after) (request-refresh! state))))
          (refresh-locked! state)
          {:success? true :metadata {:refresh-ms (:refresh-ms @state)
                                     :pushed? (:pushed? @state)
                                     :agents (count (:roster @state))}})
        (catch Throwable t
          (when-let [source (:renderer-source @state)]
            (remove-watch source (:renderer-watch @state)))
          (when-let [close (:close-push @state)] (close))
          (when-let [close (get-in @state [:operator-room :close])] (close))
          (when-let [executor (:executor @state)]
            (.shutdownNow ^ScheduledExecutorService executor))
          (reset! state {:lifecycle :failed :last-error (or (ex-message t) (str t))})
          {:success? false :errors [(or (ex-message t) (str t))]})))))

(defn- stop! [state]
  (let [^ScheduledExecutorService executor (:executor @state)]
    (release-follow! state)
    (when-let [close (:close-push @state)] (close))
    (when-let [source (:renderer-source @state)]
      (remove-watch source (:renderer-watch @state)))
    (when executor
      (.shutdownNow executor)
      (.awaitTermination executor 2 TimeUnit/SECONDS))
    (locking state
      (when-let [close (get-in @state [:operator-room :close])] (close))
      (when-let [close (some-> (:roster-fn @state) meta :olympus/close)]
        (try (close) (catch Throwable _best-effort-close nil)))
      (reset! state {:lifecycle :stopped})
      nil)))

(defn- register-presenter! [state id target]
  (locking state
    (when (= :active (:lifecycle @state))
      (presenter/register! (:seat @state) id target (:panels @state)))))

(defn- unregister-presenter! [state id]
  (locking state
    (when-let [seat (:seat @state)]
      (presenter/unregister! seat id))))

(defn- register-lens!
  "Register LENS under ID and re-render, so a focused agent shows it at once."
  [state id lens]
  (locking state
    (when (= :active (:lifecycle @state))
      (when-let [registered (lens/register! (:lenses @state) id lens)]
        (refresh-locked! state)
        registered))))

(defn- unregister-lens!
  [state id]
  (locking state
    (when-let [lenses (:lenses @state)]
      (when-let [removed (lens/unregister! lenses id)]
        (when (= :active (:lifecycle @state)) (refresh-locked! state))
        removed))))

(defn- lens-status
  "id -> status of every registered lens: its last observation, or :idle
   while no agent is focused."
  [{:keys [lenses lens-sections]}]
  (let [observed (lens/status (or lens-sections []))]
    (into {} (map (fn [id] [id (get observed id :idle)])) (if lenses (lens/ids lenses) []))))

(defn- tab-count [state]
  (count (get-in @state [:model :grid/tabs] [nil])))

(defn- viewport-ops
  "The observer's own operations on STATE: move the focus, move the tab,
   re-poll, open and close the transcript, follow and unfollow one agent's
   live loop. Both the hooks and the `olympus` tool are built from this one
   map, so the two surfaces cannot drift apart. Focusing another agent while
   one is followed moves the follow with it."
  [state]
  {:focus! (fn [agent-id]
             (let [st (navigate! state (fn [st agents] (model/focus st agents agent-id)))
                   followed (get-in @state [:flow :agent-id])
                   focused (:focus st)]
               (when (and followed focused (not= followed focused))
                 (follow! state focused))
               st))
   :follow! (fn [agent-id] (follow! state agent-id))
   :unfollow! (fn [] (unfollow! state))
   :next-tab! (fn [] (navigate! state (fn [st _] (model/next-tab st (tab-count state)))))
   :prev-tab! (fn [] (navigate! state (fn [st _] (model/prev-tab st (tab-count state)))))
   :refresh! (fn [] (locking state
                      (when (= :active (:lifecycle @state))
                        (refresh-locked! state))))
   :transcript! (fn [params] (show-transcript! state :conversation params))
   :search! (fn [params] (show-transcript! state :search params))
   :close-transcript! (fn [] (close-transcript! state))})

(defn- speak-ops
  "The one write an observer may make: a message into an agent's running
   loop. Kept apart from `viewport-ops` so the read-only `olympus` tool can
   never reach it; the `olympus-say` tool and the :olympus/say! hook are
   built from this map. MSG carries a host-stamped :origin, never a free
   :from: a caller that names none is refused."
  [state]
  {:say! (fn [msg] (say! state msg))})

(defrecord OlympusAddon [state seed]
  notify/INotify
  (notify-id [_] :olympus)
  (backend-available? [_] (and (= :active (:lifecycle @state))
                              (some? (:operator-room @state))))
  (accepts? [_ event-type] (qualified-keyword? event-type))
  (notify! [_ notification]
    (try
      (let [observe (get-in @state [:operator-room :observe!])
            delivered? (boolean
                        (when observe
                          (observe (assoc notification
                                          :message (or (:summary notification) (:body notification))))))]
        {:delivered? delivered? :backend :olympus
         :detail (if delivered? {} {:reason :unavailable})})
      (catch Throwable t
        {:delivered? false :backend :olympus
         :detail {:reason :observation-failed :message (ex-message t)}})))
  addon/IAddon
  (addon-id [_] addon-id-value)
  (addon-type [_] :native)
  (capabilities [_] #{:olympus :presenter-seat :lens-seat :health-reporting})
  (initialize! [_ runtime-config] (start! state seed runtime-config))
  (shutdown! [_] (stop! state))
  (tools [_]
    (if (= :active (:lifecycle @state))
      [(olympus-tool/tool state (viewport-ops state))
       (olympus-tool/say-tool state (speak-ops state))]
      []))
  (schema-extensions [_] [])
  (health [_]
    (let [{:keys [lifecycle seat model refresh-ms roster-error roster-warning operator-error operator-snapshot last-error] :as s} @state
          presenters (if seat (presenter/status seat) {})
          lenses (lens-status s)
          degraded? (or roster-error roster-warning operator-error (seq (:unavailable operator-snapshot))
                        (some #(= :degraded (:status %)) (vals presenters))
                        (some #(= :error %) (vals lenses)))]
      {:status (case lifecycle
                 :active (if degraded? :degraded :ok)
                 :failed :down
                 :degraded)
       :details (cond-> {:lifecycle lifecycle}
                  (= :active lifecycle)
                  (assoc :refresh-ms refresh-ms
                         :agents (get-in model [:grid/counts :total] 0)
                         :tabs (count (:grid/tabs model))
                         :layout (:grid/layout model)
                         :focus (:grid/focus model)
                         :presenters presenters
                         :lenses lenses
                         :operator-room (when operator-snapshot
                                          {:pending (count (:requests operator-snapshot))
                                           :events (count (:events operator-snapshot))
                                           :unavailable (:unavailable operator-snapshot)}))
                  operator-error (assoc :operator-error operator-error)
                  roster-error (assoc :roster-error roster-error)
                  roster-warning (assoc :roster-warning roster-warning)
                  last-error (assoc :last-error last-error))}))
  (excluded-tools [_] #{})
  (hooks [_]
    (if (= :active (:lifecycle @state))
      (let [{:keys [focus! next-tab! prev-tab! refresh! follow! unfollow!]} (viewport-ops state)
            {:keys [say!]} (speak-ops state)]
        {:olympus/register-presenter! (fn [id target] (register-presenter! state id target))
         :olympus/unregister-presenter! (fn [id] (unregister-presenter! state id))
         :olympus/register-lens! (fn [id lens] (register-lens! state id lens))
         :olympus/unregister-lens! (fn [id] (unregister-lens! state id))
         :olympus/lenses (fn [] (lens-status @state))
         :olympus/operator-snapshot (fn [] (:operator-snapshot @state))
         :olympus/observe! (fn [event]
                             (when-let [observe (get-in @state [:operator-room :observe!])]
                               (observe event)))
         :olympus/state (fn [] (some-> (:olympus @state) deref))
         :olympus/model (fn [] (:model @state))
         :olympus/panels (fn [] (:panels @state))
         :olympus/presenters (fn [] (presenter/status (:seat @state)))
         :olympus/refresh! refresh!
         :olympus/focus! focus!
         :olympus/next-tab! next-tab!
         :olympus/prev-tab! prev-tab!
         :olympus/follow! follow!
         :olympus/unfollow! unfollow!
         :olympus/say! say!})
      {})))

(defn addon-ctor
  "Pure constructor resolved from the mount manifest."
  [config]
  (->OlympusAddon (atom {:lifecycle :created}) (or config {})))