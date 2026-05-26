(ns example.main
  (:require [musp.core :as musp]
            [example.song :as song]))

(defn run [{:keys [bpm intruments]
            :or {bpm 120
                 intruments ["samples/piano.wav" "samples/kick.wav"]}}]
  
  (musp/listen bpm intruments song/my-song))
