(ns bare-edit.app
  "The browser shell: the state atom, the effects, the editor view and the wiring.
  All state lives in one atom. Every event goes through [[dispatch!]], which asks
  [[bare-edit.steps/advance]] for the new state and the effects, stores the state once, so the
  page renders once, and then runs the effects."
  (:require [bare-edit.editor :as editor]
            [bare-edit.handlers :as handlers]
            [bare-edit.keys :as keys]
            [bare-edit.page :as page]
            [bare-edit.protocol :as p]
            [bare-edit.render :as render]
            [bare-edit.spar.pane :as pane]
            [bare-edit.spar-host]
            [bare-edit.steps :as steps]
            [baredom.exports.x-button :as x-button]
            [baredom.exports.x-checkbox :as x-checkbox]
            [baredom.exports.x-code :as x-code]
            [baredom.exports.x-command-palette :as x-command-palette]
            [baredom.exports.x-form-field :as x-form-field]
            [baredom.exports.x-spinner :as x-spinner]
            [baredom.exports.x-text-area :as x-text-area]
            [baredom.exports.x-modal :as x-modal]
            [baredom.exports.x-search-field :as x-search-field]
            [baredom.exports.x-split-pane :as x-split-pane]
            [baredom.exports.x-tab :as x-tab]
            [baredom.exports.x-tabs :as x-tabs]
            [baredom.exports.x-theme :as x-theme]
            [baredom.exports.x-toast :as x-toast]
            [baredom.exports.x-toaster :as x-toaster]
            [baredom.exports.x-tree :as x-tree]))

(defonce ^{:doc "The app's state, the only place it lives. Only [[dispatch!]] changes it."}
  state
  (atom steps/initial-state))

(defonce ^{:doc "The CodeMirror `EditorView` and the buffer it shows, as `{:view :shown}`.
  `:shown` is the id of the buffer whose state the view was last given. Only
  [[sync-view!]] changes it."}
  editor-view
  (atom {:view nil :shown nil}))

(defonce ^{:doc "The function that sends a request, as EDN text, to the BareEdit server.
  [[start!]] gets it from its `connect`."}
  send-text
  (atom nil))

(defonce ^{:doc "The `connect` that [[start!]] was given, or `nil` before it runs.
  A try to connect again calls it once more, see the `:reconnect` effect."}
  connector
  (atom nil))

(defonce ^{:doc "The editor's completion requests that wait for their answer.
  `:waiting` maps a token to the `resolve` function of the request's Promise, and `:last`
  is the last token given out. Functions stay here, out of the state."}
  completions
  (atom {:last 0 :waiting {}}))

;; ── Effects ─────────────────────────────────────────────────────────────────

(defmulti run-effect!
  "Carries out the `effect` a step returned, dispatched on its first element.
  There is one method for each kind in [[bare-edit.steps/effect-kinds]]."
  (fn [effect] (first effect)))

(defmethod run-effect! :send [[_ req]]
  (when-let [send @send-text]
    (send (p/encode req))))

(declare dispatch!)

(defmethod run-effect! :reconnect [[_ ms]]
  (when-let [connect @connector]
    (js/setTimeout #(reset! send-text (connect dispatch!)) ms)))

(defmethod run-effect! :focus-editor [_]
  (some-> ^js (:view @editor-view) .focus))

(defmethod run-effect! :focus-assistant [_]
  ;; the text area is inside the component, so the focus goes to it there
  (let [^js box (js/document.querySelector (str "." pane/input-class))]
    (if-let [^js area (some-> box .-shadowRoot (.querySelector "textarea"))]
      (.focus area)
      (some-> box .focus))))

(defmethod run-effect! :edit [[_ id]]
  (some-> ^js (:view @editor-view) (editor/run-command! id)))

(declare sync-view!)

(defmethod run-effect! :goto [[_ line]]
  ;; the view shows the active buffer first, since the step may have just switched to it
  (sync-view! @state)
  (when-let [^js v (:view @editor-view)]
    (let [doc (.. v -state -doc)
          pos (.-from (.line doc (max 1 (min line (.-lines doc)))))]
      (.dispatch v #js {:selection #js {:anchor pos} :scrollIntoView true})
      (.focus v))))

(defmethod run-effect! :completed [[_ token candidates]]
  (when-let [resolve (get-in @completions [:waiting token])]
    (swap! completions update :waiting dissoc token)
    (resolve candidates)))

(defmethod run-effect! :find-in-editor [[_ id q replacement]]
  (some-> ^js (:view @editor-view) (editor/run-find! id q replacement)))

(defmethod run-effect! :reveal-hit [_]
  (some-> (js/document.querySelector ".hit.at") (.scrollIntoView #js {:block "nearest"})))

(defmethod run-effect! :focus-find [_]
  ;; the field's own input holds the focus, inside its shadow root
  (when-let [^js input (some-> (js/document.getElementById "find-query") .-shadowRoot (.querySelector "input"))]
    (.focus input)
    (.select input)))

(defmethod run-effect! :toast [[_ type message]]
  (when-let [^js t (js/document.getElementById "toaster")]
    (.toast t #js {:type (name type) :message message :timeoutMs 6000})))


(defn- complete!
  "Asks for the completions of `prefix` and returns a Promise of the candidates or `nil`.
  The request runs as a `:complete` event in a microtask, because CodeMirror may ask
  while it updates the view, and an event must not run inside that update."
  [prefix]
  (js/Promise.
   (fn [resolve _reject]
     (let [token (:last (swap! completions update :last inc))]
       (swap! completions assoc-in [:waiting token] resolve)
       (js/queueMicrotask #(dispatch! [:complete {:prefix prefix :token token}]))))))

(defn dispatch!
  "Runs `event` through [[bare-edit.steps/advance]].
  The new state is stored once, which renders the page, and the effects run in order.
  Last, the view is given the active buffer's editor state, even when the state did not
  change: an edit no buffer took leaves the view holding a state of its own, and this puts
  the buffer's back. Syncing comes last because it can start the next event, as when
  restoring the scroll position, and that event must not run inside this one. It syncs
  with the state as it is then, not as this event left it, because an effect such as
  `[:edit id]` runs an event of its own on the way. The effects of
  [[bare-edit.steps/after-sync]] run after syncing, since syncing to a new buffer gives
  the editor the focus."
  [event]
  (let [{s :state fx :fx} (steps/advance (steps/result @state) event)
        later? #(steps/after-sync (first %))]
    (when-not (identical? s @state) (reset! state s))
    (run! run-effect! (remove later? fx))
    (sync-view! @state)
    (run! run-effect! (filter later? fx))))

(defn- dom-event
  "The DOM event `e` as the data [[bare-edit.handlers/handled]] reads, `{:key :shift? :value}`.
  `:value` is the value of the element the event happened on: an input event's own value,
  or else the value of the element that listens."
  [^js e]
  {:key    (.-key e)
   :shift? (boolean (.-shiftKey e))
   :value  (or (some-> e .-detail .-value) (some-> e .-currentTarget .-value))})

(defn- on-data!
  "Handles the DOM event `e` for a listener the page wrote as `data`, see [[bare-edit.handlers]].
  It stops the browser's own handling when the rules say so, and dispatches the event they
  give, if any, see [[dispatch!]]."
  [data ^js e]
  (when-let [{:keys [event prevent?]} (handlers/handled data (dom-event e))]
    (when prevent? (.preventDefault e))
    (dispatch! event)))

;; ── Keys ───────────────────────────────────────────────────────────────────

(def mac?
  "Whether this is macOS or iOS, where `Mod` means Cmd and Alt changes characters."
  (boolean (re-find #"Mac|iPhone|iPad" js/navigator.platform)))

(def key-index
  "The commands by their canonical key, for matching key events."
  (keys/key-index mac? steps/commands))

(defn on-keydown
  "Runs the command bound to the key event `e`, if any, and stops the browser handling it.
  The page listens in the bubble phase, so the editor's own keys go first; an event it
  handled is skipped. Nothing runs while a dialog is open. A command with `:scope :editor`
  runs from its key only while the focus is in the editor, its search panel included, so
  elsewhere the key keeps its usual meaning."
  [^js e]
  (when-not (or (.-defaultPrevented e) (steps/blocked? @state))
    (when-let [c (key-index (keys/event->key mac? {:key (.-key e) :code (.-code e) :alt (.-altKey e)
                                                   :ctrl (.-ctrlKey e) :meta (.-metaKey e)
                                                   :shift (.-shiftKey e)}))]
      (when (or (not= :editor (:scope c))
                (some-> ^js (:view @editor-view) .-dom (.contains js/document.activeElement)))
        (.preventDefault e)
        (dispatch! [:command c])))))

;; ── View ────────────────────────────────────────────────────────────────────

(defn sync-root!
  "Gives the page's root the font size of the look and feel in the state `s`, when it differs.
  The root is outside the rendered page, so it is set here, see
  [[bare-edit.page/root-font-size]]."
  [s]
  (let [style (.. js/document -documentElement -style)
        size  (page/root-font-size (:config s))]
    (when (not= size (.-fontSize style))
      (set! (.-fontSize style) size))))

(defn- stick!
  "Marks the transcript of the scroll event `e` as following while it is at the bottom.
  A scroll up so stops the following, and a scroll back to the bottom resumes it. The page
  listens for scrolls in the capture phase, since a scroll does not bubble, and this
  takes only those of BareSpar's transcript."
  [^js e]
  (let [^js el (.-target e)]
    (when (some-> el .-classList (.contains pane/transcript-class))
      (set! (.-stick el) (< (- (.-scrollHeight el) (.-scrollTop el) (.-clientHeight el)) 8)))))

(defn follow-transcript!
  "Scrolls the assistant pane's transcript in `app` to its newest text.
  It does so unless the developer scrolled up: the transcript is marked as following
  while it is scrolled to the bottom, see [[stick!]]."
  [^js app]
  (when-let [^js t (.querySelector app (str "." pane/transcript-class))]
    (when-not (false? (.-stick t))
      (set! (.-scrollTop t) (.-scrollHeight t)))))

(defn show!
  "Renders the page for the state `s` into the element `app`, then sets the root's size.
  The root is outside the page, see [[sync-root!]]. The transcript then follows its newest
  text, see [[follow-transcript!]]."
  [app s]
  (render/render! app #(page/page s dispatch!) on-data!)
  (sync-root! s)
  (follow-transcript! app))

(defn sync-view!
  "Gives the view the `EditorState` of the active buffer in the state `s`, when it differs.
  Switching buffers focuses the editor. A new state for the buffer already shown, such as a
  reload from disk, keeps the scroll position. Restoring it is a CodeMirror transaction,
  so it reaches [[dispatch!]] as an `:editor-state` event of its own. So is giving the
  view the find bar's query to mark, see [[bare-edit.steps/find-query]], when it differs
  from the one the view marks. The marks are all the editor takes from that copy: each
  find command gets its query in its effect. The same goes for the suggestions of the
  assistant's session in the file of the active tab, see
  [[bare-edit.spar.pane/marks]]: the view is given them when they differ from
  those it shows."
  [s]
  (let [{^js v :view shown :shown} @editor-view
        id (:active s)
        st (get-in s [:buffers id :state])]
    (when (and v st (not (identical? st (.-state v))))
      (swap! editor-view assoc :shown id)
      (if (= id shown)
        (let [snapshot (.scrollSnapshot v)]
          (.setState v st)
          (.dispatch v #js {:effects snapshot}))
        (do (.setState v st)
            (.focus v))))
    (when v
      (let [q (steps/find-query s)]
        (when (not= q (editor/find-of (.-state v)))
          (.dispatch v #js {:effects (editor/find-effect q)})))
      (let [marks (pane/marks (:spar s) (get-in s [:buffers id :path]))]
        (when (not= marks (editor/suggestions-of (.-state v)))
          (.dispatch v #js {:effects (editor/suggestions-effect marks)}))))))

;; ── Start ───────────────────────────────────────────────────────────────────

(defn- register-components!
  "Defines the BareDOM custom elements the page uses."
  []
  (doseq [init [x-theme/init x-split-pane/init x-tree/init x-tabs/init x-tab/init
                x-modal/init x-button/init x-toast/init x-toaster/init
                x-command-palette/init x-form-field/init x-search-field/init x-checkbox/init
                x-text-area/init x-spinner/init x-code/init]]
    (init)))

(defn connect
  "Opens the WebSocket to the server and returns the function that sends on it.
  It connects with the startup token from the page URL, and passes the socket's events
  to `dispatch`."
  [dispatch]
  (let [token (.get (js/URLSearchParams. (.. js/window -location -search)) "token")
        ws (js/WebSocket. (str "ws://" (.. js/window -location -host) "/ws?token=" token))]
    (set! (.-onopen ws) #(dispatch [:connected]))
    (set! (.-onclose ws) #(dispatch [:disconnected]))
    (set! (.-onmessage ws) (fn [e] (dispatch [:message (.-data e)])))
    (fn [text] (.send ws text))))

(defn- page-config
  "The look and feel the server put on the page's `html` element, or `nil` when there is none."
  []
  (let [cfg (some-> (.getAttribute js/document.documentElement "data-config") p/decode)]
    (when (map? cfg) cfg)))

(defn start!
  "Starts the app and connects it with `connect`.
  `connect` takes [[dispatch!]] and returns a function that sends a request, as EDN text.
  It passes `[:connected]`, `[:disconnected]` and each incoming
  `[:message text]` to the function it was given, and runs again for each new try to
  connect, see [[connector]]. The app takes the look and feel from the
  page, so the first render already shows it, see [[page-config]]. It registers the
  components, renders the page, mounts the editor and renders again on every state change.
  It listens for keys, for scrolls of BareSpar's transcript, see [[stick!]], for window
  focus, and for leaving the page, which warns while a
  buffer has unsaved changes. An effect kind without a method is reported on the console."
  [connect]
  (doseq [k steps/effect-kinds :when (nil? (get-method run-effect! k))]
    (js/console.error "run-effect! has no method for" (str k)))
  (register-components!)
  (when-let [cfg (page-config)] (dispatch! [:page-config cfg]))
  (let [app (js/document.getElementById "app")]
    (show! app @state)
    (swap! editor-view assoc :view (editor/mount! (js/document.getElementById "editor")
                                                  (fn [old new] (dispatch! [:editor-state old new]))
                                                  complete!))
    (add-watch state ::render (fn [_ _ _ s] (show! app s)))
    (.addEventListener app "scroll" stick! true))
  (.addEventListener js/window "keydown" on-keydown)
  (.addEventListener js/window "focus" #(dispatch! [:focus]))
  (.addEventListener js/window "beforeunload"
                     (fn [^js e] (when (some steps/unsaved? (vals (:buffers @state)))
                                   (.preventDefault e)
                                   (set! (.-returnValue e) ""))))
  (reset! connector connect)
  (reset! send-text (connect dispatch!)))

(defn init
  "Starts the app, connected to the BareEdit server through a WebSocket."
  []
  (start! connect))
