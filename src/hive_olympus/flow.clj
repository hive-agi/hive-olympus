(ns hive-olympus.flow
  "The flow port: one agent's loop as it runs, and the one write an observer
   may make, a message into it.

   The transcript port answers what an agent said after the fact. hive-agent
   also pushes every loop fact as it happens (turn started, model asked and
   answered, tool requested and completed, message in, outcome) through
   `hive-agent.flow`, and queues a message for a running loop with its
   `say!`. This is the adapter over that namespace, resolved lazily at call
   time like the transcript store, so Olympus keeps no compile-time
   dependency on hive-agent and answers {:error ...} while it is absent.

   A port is a map of four fns:
     :subscribe!   (fn [key f]) -> {:subscribed? true} | {:error ..}
     :unsubscribe! (fn [key]) -> {:unsubscribed? true} | {:error ..}
     :recent       (fn [agent-id limit]) -> [FlowEvent] | {:error ..}
     :say!         (fn [{:agent-id :text :origin}]) -> {:sent? bool :reason kw?} | {:error ..}
                    ORIGIN is {:origin/kind :human|:agent|:coordinator
                    :origin/principal str}, stamped by the caller's layer;
                    hive-agent refuses a call that names none.

   The follow state (`follow-state`, `append`, `seed`, `sent`) is pure, so the
   panel and its bound are tested against a stub port with no agent in the
   loop."
  (:require [clojure.string :as str]
            [hive-spi.resolve :as soft]))

(def subscribe-source
  "Qualified symbol of hive-agent's (fn [key f]) flow subscription."
  'hive-agent.flow/subscribe!)

(def unsubscribe-source
  "Qualified symbol of the matching (fn [key]) unsubscribe."
  'hive-agent.flow/unsubscribe!)

(def recent-source
  "Qualified symbol of hive-agent's (fn [agent-id limit]) recent-events ring."
  'hive-agent.flow/recent)

(def say-source
  "Qualified symbol of hive-agent's (fn [{:agent-id :text :from}]) say!."
  'hive-agent.flow/say!)

(def default-max-events
  "How many events the followed agent keeps; older ones are dropped and
   counted, so the panel says what it left out."
  200)

(def default-debounce-ms
  "How long an event waits before the flow repaint, so a burst of loop facts
   costs one delivery."
  250)

(def default-from
  "Origin of a message an observer sends through Olympus."
  "human")

(defn- error-of
  "T as an {:error ...} answer."
  [t]
  {:error (or (ex-message t) (str t))})

(defn- error-answer?
  [x]
  (and (map? x) (some? (:error x))))

(defn- soft-lookup
  "SYM as {:var v}, or {:error ...} telling an absent hive-agent from a
   present one that is broken."
  [sym]
  (let [res (soft/soft-resolve sym)]
    (cond
      (contains? res :ok) {:var (:ok res)}
      (soft/absent? res) {:error (str "flow source " sym " unavailable: hive-agent is not loaded")}
      :else {:error (soft/describe-failure res)})))

(defn- lookup-of
  "A lookup (fn [sym] -> {:var v} | {:error ..}) over RESOLVE, a
   (fn [sym] -> var or nil) injected by tests; the soft resolver otherwise."
  [resolve]
  (if resolve
    (fn [sym]
      (if-let [v (resolve sym)]
        {:var v}
        {:error (str "flow source " sym " unavailable: hive-agent is not loaded")}))
    soft-lookup))

(defn live-flow-port
  "The flow port over hive-agent.flow. RESOLVE is (fn [sym] -> var or nil);
   omitted, `hive-spi.resolve/soft-resolve` is used. Every op resolves its
   source at call time, so hive-agent loaded after Olympus is picked up, and
   every failure is an {:error ...} answer: an observer's question never
   throws into the vessel."
  ([] (live-flow-port nil))
  ([resolve]
   (let [lookup (lookup-of resolve)
         call (fn [sym f]
                (let [{v :var :as found} (lookup sym)]
                  (if v
                    (try (f v) (catch Throwable t (error-of t)))
                    found)))]
     {:subscribe!
      (fn [key f]
        (call subscribe-source
              (fn [sub]
                (let [r (sub key f)]
                  (if (error-answer? r) r {:subscribed? true :key key})))))

      :unsubscribe!
      (fn [key]
        (call unsubscribe-source
              (fn [unsub]
                (let [r (unsub key)]
                  (if (error-answer? r) r {:unsubscribed? true :key key})))))

      :recent
      (fn [agent-id limit]
        (call recent-source
              (fn [recent]
                (let [r (recent agent-id limit)]
                  (cond
                    (error-answer? r) r
                    (nil? r) []
                    (sequential? r) (vec r)
                    :else {:error (str "recent answered " (type r) ", not a list of events")})))))

      :say!
      (fn [msg]
        (call say-source
              (fn [say]
                (let [r (say msg)]
                  (cond
                    (error-answer? r) r
                    (and (map? r) (contains? r :sent?)) r
                    :else {:sent? false :reason :no-answer})))))})))

(defn port-error
  "Why PORT cannot serve OP, or nil when it can."
  [port op]
  (when-not (fn? (get port op))
    (str "no flow port configured (" (name op) " missing)")))

;; ---------------------------------------------------------------------------
;; Follow state: pure

(defn follow-state
  "A fresh follow of AGENT-ID under generation GEN, keeping at most MAX-EVENTS."
  [agent-id gen max-events]
  {:agent-id agent-id
   :gen gen
   :max (max 1 (long (or max-events default-max-events)))
   :events []
   :dropped 0})

(defn- bound
  "FLOW with its events cut to its :max, the cut counted under :dropped."
  [{:keys [events max] :as flow}]
  (let [events (vec events)
        over (- (count events) max)]
    (if (pos? over)
      (-> flow
          (assoc :events (subvec events over))
          (update :dropped + over))
      (assoc flow :events events))))

(defn event-for?
  "Whether EVENT belongs to the agent FLOW follows."
  [flow event]
  (and (map? event)
       (some? (:agent-id flow))
       (= (:agent-id flow) (:flow/agent-id event))))

(defn- same-text?
  "Whether the loop's ECHOED text is SENT, allowing for the loop having
   clipped a long message (a prefix, with or without a trailing ellipsis)."
  [echoed sent]
  (let [echoed (some-> echoed str str/trim)
        sent (some-> sent str str/trim)]
    (and (not (str/blank? echoed))
         (not (str/blank? sent))
         (or (= echoed sent)
             (let [stem (str/replace echoed #"(…|\.\.\.)$" "")]
               (and (< (count stem) (count sent))
                    (pos? (count stem))
                    (str/starts-with? sent stem)))))))

(defn- echoes?
  "Whether a loop EVENT is the echo of PENDING, a message painted locally at
   send time: hive-agent emits a :message-in for every say!, so the local
   copy is replaced by it rather than shown twice."
  [event pending]
  (and (= :message-in (:flow/kind event))
       (:flow/pending? pending)
       (same-text? (:flow/text event) (:flow/text pending))
       (= (str (or (:flow/from event) default-from))
          (str (or (:flow/from pending) default-from)))))

(defn append
  "FLOW with EVENT appended when it belongs to the followed agent, bounded.
   A :message-in that echoes a message painted at send time replaces it."
  [flow event]
  (if-not (event-for? flow event)
    flow
    (let [events (:events flow)
          echo (first (keep-indexed (fn [i e] (when (echoes? event e) i)) events))
          events (if echo
                   (into (subvec events 0 echo) (subvec events (inc echo)))
                   events)]
      (bound (assoc flow :events (conj events event))))))

(defn seed
  "FLOW seeded with RECENT, the agent's ring at follow time, ahead of any
   event already pushed since subscribing; an event in both is kept once."
  [flow recent]
  (let [recent (filterv #(event-for? flow %) recent)
        seen (set recent)
        live (remove seen (:events flow))]
    (bound (assoc flow :events (into recent live)))))

(defn last-turn
  "The turn of FLOW's newest event that names one, or nil."
  [flow]
  (some :flow/turn (rseq (:events flow))))

(defn sent
  "FLOW with the message TEXT from FROM painted as sent at AT, pending the
   loop's own :message-in echo."
  [flow text from at]
  (let [turn (last-turn flow)]
    (bound (update flow :events conj
                   (cond-> {:flow/agent-id (:agent-id flow)
                            :flow/kind :message-in
                            :flow/at at
                            :flow/from from
                            :flow/text text
                            :flow/pending? true}
                     turn (assoc :flow/turn turn))))))

(defn refusal-text
  "One line saying why a message was not sent; ANSWER is the port's reply."
  [{:keys [error reason]}]
  (str "message not sent: "
       (cond
         error error
         (keyword? reason) (str/replace (name reason) "-" " ")
         reason (str reason)
         :else "no reason given")))
