(ns bare-edit.handlers
  "How a listener written as data turns a DOM event into the event to dispatch.
  A listener may be written, see [[bare-edit.render]], as:
  
  - an event vector, dispatched as it is;
  - `{:event event :value? true}`, whose `event` gets the element's value added last;
  - `{:keys bindings}` for a keydown, each binding `{:key :event}` with `:shift?`, `:empty?`
    and `:value?` as conditions. The first binding that matches is taken, and the browser's
    own handling of that key is stopped.
  
  The DOM event comes as a map, `{:key :shift? :value}`.")

(defn- with-value
  "The event of the listener data `data`, with `value` added last when `:value?` says so."
  [{:keys [event value?]} value]
  (cond-> event value? (conj value)))

(defn- matches?
  "Whether the key binding `binding` matches the DOM event `dom`."
  [{:keys [key shift? empty?]} dom]
  (and (= key (:key dom))
       (or (nil? shift?) (= shift? (:shift? dom)))
       (or (not empty?) (= "" (:value dom)))))

(defn handled
  "What the listener data `data` does with the DOM event `dom`, or `nil` when it does nothing.
  It is `{:event :prevent?}`: the event to dispatch, and whether to stop the browser's own
  handling. `dom` is `{:key :shift? :value}`."
  [data dom]
  (cond
    (vector? data) {:event data :prevent? false}
    (:keys data)   (some #(when (matches? % dom) {:event (with-value % (:value dom)) :prevent? true})
                         (:keys data))
    (:event data)  {:event (with-value data (:value dom)) :prevent? false}))
