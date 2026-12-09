(ns hive-olympus.origin
  "Who a say came from.

   An origin is {:origin/kind :human|:agent|:coordinator
                 :origin/principal str}, stamped by the layer that knows the
   caller and NEVER read out of caller text. Two layers stamp one:

     - the MCP path: `current-caller-origin` reads the host's authenticated
       caller id through hive-spi's IAgentCallContext (its ICallerIdContext
       extension). A ling caller is {:origin/kind :agent :origin/principal
       <agent-id>}; a coordinator session is :coordinator. This path is NEVER
       :human, and a context that carries no identity answers nil so the
       caller refuses with a named error.
     - the vessel path: a key an operator typed. The vessel layer names
       itself, `human-origin` renders it, and the principal is validated.

   A principal must match `principal-pattern`, so a newline or a ']' cannot
   forge a second header line (the same shape hive-agent.flow enforces).

   No hive-mcp require and no compile dependency on hive-agent: the host read
   is hive-spi's, which is a leaf library."
  (:require [clojure.string :as str]
            [hive-spi.swarm.ports.agent-context :as agent-context]))

(def principal-pattern
  "The shape an origin's principal must have: a short token of word
   characters, '@', '.', ':' or '-'. A newline or a ']' cannot pass."
  #"^[\w@.:-]{1,64}$")

(def kinds
  "Every origin kind."
  #{:human :agent :coordinator})

(defn valid-origin?
  "True when ORIGIN is a well-formed origin: a map whose :origin/kind is one
   of :human, :agent, :coordinator and whose :origin/principal matches
   `principal-pattern`."
  [origin]
  (and (map? origin)
       (contains? kinds (:origin/kind origin))
       (let [p (:origin/principal origin)]
         (and (string? p) (boolean (re-matches principal-pattern p))))))

(defn human-origin
  "The origin of a message a person sends through a vessel: kind :human,
   principal PRINCIPAL (default \"human\")."
  ([] (human-origin "human"))
  ([principal] {:origin/kind :human :origin/principal (str (or principal "human"))}))

(defn agent-origin
  "The origin of a message an agent sends: kind :agent, principal PRINCIPAL."
  [principal] {:origin/kind :agent :origin/principal (str principal)})

(def coordinator-origin
  "The origin of a coordinator session."
  {:origin/kind :coordinator :origin/principal "coordinator"})

(defn coordinator-id?
  "True when CALLER-ID names a coordinator session."
  [caller-id]
  (boolean (and (string? caller-id) (str/starts-with? caller-id "coordinator"))))

(defn origin-of-caller
  "The origin of a host caller id CALLER-ID: nil when there is none (or it is
   unusable), the coordinator origin for a coordinator session, else an agent
   origin. NEVER :human on this path."
  [caller-id]
  (when-let [id (some-> caller-id str str/trim not-empty)]
    (cond
      (coordinator-id? id) coordinator-origin
      (re-matches principal-pattern id) (agent-origin id)
      :else nil)))

(defn current-caller-id
  "The caller id of the tool call in flight, read through the host's agent
   context. nil when no context is installed, or it carries no identity."
  []
  (agent-context/current-caller-id))

(defn current-caller-origin
  "The origin of the tool call in flight: `origin-of-caller` over the host's
   caller id. nil when the context carries no usable identity, so the caller
   refuses with a named error."
  []
  (origin-of-caller (current-caller-id)))

(defn in-scope?
  "True when a target in TARGET-PROJECT may be addressed by a caller whose
   project is CALLER-PROJECT. A caller with no known project (a coordinator, a
   human, or an agent the roster does not place) is unscoped; a target the
   roster does not place is reachable from anywhere."
  [caller-project target-project]
  (or (nil? caller-project) (nil? target-project) (= caller-project target-project)))
