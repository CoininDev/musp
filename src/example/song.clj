(ns example.song)


(defn my-song [step]
  (let [beat-count   4
        section-count 4
        beat         (mod step beat-count)
        section      (mod (quot step beat-count) section-count)

        section-notes [60 62 64 67]

        melody-event {:type 0 :pitch (nth section-notes section)}
        kick-event   {:type 1 :pitch 60}]

    {:at step
     :events (cond-> [melody-event]
               (even? beat) (conj kick-event))}))
