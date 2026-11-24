(ns bare-edit.assistant.pane
  "The exploration pane and its bar, as hiccup, from the session and how the pane shows.
  The transcript is a pure function of the session's facts: [[transcript]] merges them by
  `:t` into rows, and each row has a view. The pane holds no state of its own. How it
  shows, the draft and the folds are in `:assistant-pane` of the page state."
  (:require [bare-edit.assistant.notes :as notes]
            [bare-edit.assistant.talk :as talk]
            [bare-edit.editor :as editor]
            [clojure.string :as str]))

;; ── The rows of the transcript ─────────────────────────────────────────

(defn- move-suggestions
  "The ids of the suggestions that the move of the call `call-id` made in the session `a`."
  [a call-id]
  (vec (for [s (:suggestions a) :when (and (= call-id (:call s)) (= :move (:source s)))] (:id s))))

(defn- cut-row
  "The row of the cut line in the session `a`, or `nil` when every turn is still sent.
  The line goes just before the developer's turn of the first talk call that is sent."
  [a]
  (let [talk-calls (filter #(= :talk (:recipe %)) (:calls a))
        from (:from (last talk-calls))]
    (when (and from (not= from (:id (first talk-calls))))
      (when-let [turn (first (filter #(and (= :developer (:role %)) (= from (:call %))) (:talk a)))]
        {:row :cut :t (:t turn) :order -1}))))

(defn transcript
  "The rows of the transcript of the session `a`, in the order of their `:t`. A row is:

  - `{:row :said :text}`, the developer's message
  - `{:row :reply :call :move :text :suggestions :stopped?}`, a reply that ended, with the
    ids of the suggestions its move made
  - `{:row :reply :call :move :text :suggestions :streaming? true :follows?}`, the reply
    that arrives now, from the call's scratch, where `:follows?` says a suggestion is
    on its way
  - `{:row :note :note}`, a note of the editor
  - `{:row :cut}`, the line above which turns are no longer sent

  Every row holds the `:t` it is placed by. A reply, running or ended, is placed by its
  call, with `:order` 1, so it comes right after the message that started it, and what
  arrived while it ran comes after it. The cut line is placed by the turn it comes before,
  with `:order` -1 to come first. The rows are
  sorted by `[t order]`, where `order` is 0 unless a row says otherwise."
  [a]
  (let [running (talk/running a)
        stopped? #(:stopped (talk/reply-of a %))
        call-t (into {} (map (juxt :id :t)) (:calls a))]
    (sort-by (juxt :t #(:order % 0))
             (concat
              (for [{:keys [role call text move t]} (:talk a)]
                (if (= :developer role)
                  {:row :said :t t :text text}
                  {:row :reply :t (get call-t call t) :order 1 :call call :move move :text text
                   :suggestions (move-suggestions a call) :stopped? (boolean (stopped? call))}))
              (when (and running (= :talk (:recipe running)))
                (let [{:keys [move text follows?]} (get-in a [:scratch (:id running)])]
                  [{:row :reply :t (:t running) :order 1 :call (:id running) :move move :text (or text "")
                    :suggestions (move-suggestions a (:id running))
                    :streaming? true :follows? (boolean follows?)}]))
              (for [n (:notes a)]
                {:row :note :t (:t n) :note n})
              (some-> (cut-row a) vector)))))

;; ── Views ──────────────────────────────────────────────────────────────

(def fold-lines
  "How many lines of a suggestion's text show before it is unfolded."
  4)

(def ^:private op-words
  "The words before the section's name in a suggestion line, by operation."
  {:add "Add to" :replace "Replace in" :delete "Delete in"})

(def ^:private status-words
  "What a suggestion line shows on its right for each status other than pending."
  {:accepted "accepted" :rejected "rejected" :stale "stale" :conflicting "conflict" :unplaced "not placed"})

(defn- markdown-view
  "The Markdown text `text`, highlighted, in an element of `tag` and `class`.
  `more` are children that follow the text."
  [tag class text & more]
  (into [tag {:class class}
         (for [[piece cls] (editor/highlighted text :markdown)]
           (if cls [:span {:class cls} piece] piece))]
        more))

(defn- folded-text
  "The text `text` in a `div` of `class`, cut to [[fold-lines]] lines unless `unfolded?`.
  Returns the view and whether lines were left out, as `[view cut?]`."
  [class text unfolded?]
  (let [lines (str/split-lines (str text))
        cut? (and (not unfolded?) (> (count lines) fold-lines))]
    [[:div {:class class} (if cut? (str (str/join "\n" (take fold-lines lines)) " …") text)]
     cut?]))

(defn suggestion-view
  "The line of the suggestion `s` in the session `a`, with the whole change under it.
  An add shows its new text, a replace the old text struck through and then the new text,
  and a delete the old text struck through. Long text is folded unless `unfolded?`. A
  click on the id calls `dispatch` with `[:assistant-goto id]`, and on the fold with
  `[:assistant-unfold id]`."
  [a {:keys [id op section find text] :as s} unfolded? dispatch]
  (let [status (:status (talk/suggestion-status a s))
        [old old-cut?] (folded-text "old" find unfolded?)
        [new new-cut?] (folded-text "new" text unfolded?)]
    [:div {:class (str "suggestion " (name status))}
     [:div {:class "suggestion-head"}
      [:span {:class "id" :title "Show it in the document" :on-click (fn [_] (dispatch [:assistant-goto id]))}
       (str "#" id)]
      [:span (str (op-words op) " " section)]
      [:span {:class "fill"}]
      [:span {:class "answer"} (if (= :pending status) "(yes/no)" (status-words status))]]
     (when (#{:replace :delete} op) old)
     (when (#{:add :replace} op) new)
     (when (or old-cut? new-cut? unfolded?)
       [:span {:class "fold" :on-click (fn [_] (dispatch [:assistant-unfold id]))}
        (if unfolded? "Show less" "Show all")])]))

(defn- request-view
  "The request body of the call `call`, as indented JSON, from `last-sent`, `{:call :body}`.
  It is folded to [[fold-lines]] lines unless `unfolded?`, and a click on the fold calls
  `dispatch` with `[:assistant-unfold [:request call]]`. Only the latest request is kept,
  so for an earlier call it says so instead."
  [last-sent call unfolded? dispatch]
  (if (= call (:call last-sent))
    (let [[view cut?] (folded-text "request" (js/JSON.stringify (clj->js (:body last-sent)) nil 2) unfolded?)]
      [:div
       view
       (when (or cut? unfolded?)
         [:span {:class "fold" :on-click (fn [_] (dispatch [:assistant-unfold [:request call]]))}
          (if unfolded? "Show less" "Show all")])])
    [:div {:class "request"} "The request of that call is no longer kept."]))

(defn- row-view
  "The view of the transcript row `r` of the session `a`, with the pane's `unfolded` ids.
  Its controls call `dispatch`."
  [a unfolded dispatch {:keys [row] :as r}]
  (case row
    :said  [:div {:class "said"} [:span {:class "prompt"} "> "] (:text r)]
    :reply [:div {:class "reply"}
            (when-let [move (:move r)] [:div {:class "move"} (str/upper-case (name move))])
            (markdown-view :div "text" (:text r)
                           (when (:streaming? r) [:span {:class "cursor"} "▌"])
                           (when (:stopped? r) [:span {:class "muted"} " (stopped)"]))
            (when (and (:follows? r) (empty? (:suggestions r)))
              [:div {:class "follows"} "suggestion follows …"])
            (for [id (:suggestions r)
                  :let [s (first (filter #(= id (:id %)) (:suggestions a)))]]
              (suggestion-view a s (contains? unfolded id) dispatch))]
    :note  (let [n (:note r)]
             [:div {:class (str "note " (name (notes/tone n)))}
              (when (= :accepted (:kind n)) "✓ ")
              (notes/text n)
              (when (= :request (:kind n))
                (request-view (:last-sent a) (:call n) (contains? unfolded [:request (:call n)]) dispatch))])
    :cut   [:div {:class "cut"} "Turns above this line are no longer sent to the LLM."]))

(def max-rows
  "The most lines the input box grows to before it scrolls."
  5)

(defn- stick!
  "Marks the transcript of the scroll event `e` as following while it is at the bottom.
  A scroll up so stops the following, and a scroll back to the bottom resumes it."
  [^js e]
  (let [el (.-currentTarget e)]
    (set! (.-stick el) (< (- (.-scrollHeight el) (.-scrollTop el) (.-clientHeight el)) 8))))

(defn- on-input-key
  "Handles the key event `e` in the input box of the session `a`, whose draft is `draft`.
  `Enter` submits the draft, and `Shift-Enter` adds a line. `Esc` stops a running reply.
  `↑` in an empty box brings back the last message. Each key it handles calls `dispatch`
  and goes no further, so the page's commands do not see it."
  [^js e a draft dispatch]
  (let [k (.-key e)]
    (cond
      (and (= "Enter" k) (not (.-shiftKey e)))
      (do (.preventDefault e) (dispatch [:assistant-submit]))

      (and (= "Escape" k) (talk/running a))
      (do (.preventDefault e) (dispatch [:assistant-stop]))

      (and (= "ArrowUp" k) (= "" draft))
      (do (.preventDefault e) (dispatch [:assistant-recall])))))

(defn pane-view
  "The pane for the state `s`: the transcript, a waiting message, and the input box.
  Its controls call `dispatch`."
  [{a :assistant {:keys [draft unfolded]} :assistant-pane} dispatch]
  [:div {:class "assistant"}
   [:div {:class "transcript" :on-scroll stick!}
    (for [r (transcript a)] (row-view a (or unfolded #{}) dispatch r))
    (when-let [queued (:queued a)]
      [:div {:class "said queued"} [:span {:class "prompt"} "> "] queued
       [:span {:class "muted"} "  sends when the reply ends"]])]
   [:div {:class "input"}
    [:span {:class "prompt"} ">"]
    [:x-text-area {:class "input-box" :value (or draft "") :resize "none"
                   :rows (max 1 (min max-rows (count (str/split (or draft "") #"\n" -1))))
                   :placeholder "Type to talk · yes/no to answer"
                   :on-x-text-area-input (fn [^js e] (dispatch [:assistant-draft (.. e -detail -value)]))
                   :on-keydown (fn [e] (on-input-key e a (or draft "") dispatch))}]]])

(defn bar-view
  "The bar under the pane for the state `s`, the same when the pane is open or minimized.
  On the left the document's path opens its tab. On the right the pending count lists the
  pending suggestions, and the button minimizes or restores the pane. Its controls call
  `dispatch`."
  [{a :assistant {:keys [minimized?]} :assistant-pane} dispatch]
  (let [n (count (talk/pending a))]
    [:div {:class "assistant-bar"}
     [:span {:class "title"} "Exploration"]
     [:span {:class "path" :title "Show the document" :on-click (fn [_] (dispatch [:assistant-document]))}
      (:path a)]
     [:span {:class "fill"}]
     (when (pos? n)
       [:span {:class "pending" :title "List them in the pane"
               :on-click (fn [_] (dispatch [:assistant-do {:control :pending}]))}
        (str n " pending")])
     [:x-button {:variant "ghost" :size "sm" :title (if minimized? "Restore the pane" "Minimize the pane")
                 :on-click (fn [_] (dispatch [:assistant-minimize]))}
      (if minimized? "+" "–")]]))
