(ns bare-edit.handlers
  "How a listener written as data turns a DOM event into the event to dispatch, as data.
  The page may write a listener as data, see [[bare-edit.render]], in one of three shapes:

  - an event vector, which is dispatched as it is;
  - `{:event event :value? true}`, whose `event` gets the value of the element the DOM
    event happened on, added last, when `:value?` says so;
  - `{:keys bindings}` for a keydown, where each binding is `{:key :event}`, with
    `:shift?` when the Shift key must be down or up, `:empty?` when the element's value
    must be empty, and `:value?` as above. The first binding that matches the key is
    taken, and the browser's own handling of that key is stopped. Any other key goes on.

  The DOM event comes as a map, `{:key :shift? :value}`, so these rules are functions of
  data, and the page's only code that touches the DOM event makes that map.")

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
  handling of the DOM event, which only a key binding does. `dom` is
  `{:key :shift? :value}`, see this namespace's docstring."
  [data dom]
  (cond
    (vector? data) {:event data :prevent? false}
    (:keys data)   (some #(when (matches? % dom) {:event (with-value % (:value dom)) :prevent? true})
                         (:keys data))
    (:event data)  {:event (with-value data (:value dom)) :prevent? false}))
