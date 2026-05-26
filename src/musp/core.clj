(ns musp.core
  (:require [clojure.java.io :as io])
  (:import [javax.sound.sampled
            AudioSystem
            AudioFormat
            AudioFormat$Encoding
            DataLine$Info
            SourceDataLine]))

(def sample-rate 44100.0)
(def channels 1)
(def bytes-per-sample 2)
(def frame-size (* channels bytes-per-sample))

(def output-format
  (AudioFormat.
    AudioFormat$Encoding/PCM_SIGNED
    sample-rate
    16
    channels
    frame-size
    sample-rate
    false)) ; little-endian

(defn open-output-line []
  (let [info (DataLine$Info. SourceDataLine output-format)
        line ^SourceDataLine (AudioSystem/getLine info)]
    (.open line output-format (* 4096 frame-size))
    (.start line)
    line))

(defn write-audio! [^SourceDataLine line ^bytes buffer]
  (.write line buffer 0 (alength buffer)))

(defn byte->u8 [b]
  (bit-and b 0xff))

(defn read-s16le [^bytes bs i]
  (let [lo (byte->u8 (aget bs i))
        hi (byte->u8 (aget bs (inc i)))
        v  (bit-or lo (bit-shift-left hi 8))]
    (if (> v 32767)
      (- v 65536)
      v)))

(defn s16->float [x]
  (/ x 32768.0))

(defn float->s16 [x]
  (let [x (max -1.0 (min 1.0 x))]
    (int (* x 32767.0))))

(defn write-s16le! [^bytes out byte-index sample]
  (let [v (float->s16 sample)]
    (aset-byte out byte-index       (unchecked-byte (bit-and v 0xff)))
    (aset-byte out (inc byte-index) (unchecked-byte (bit-and (bit-shift-right v 8) 0xff)))))

(defn target-format-for [^AudioFormat source-format]
  ;; Para o primeiro protótipo, convertemos para PCM signed 16-bit little-endian,
  ;; mantendo o número original de canais. Depois fazemos downmix para mono manualmente.
  (AudioFormat.
    AudioFormat$Encoding/PCM_SIGNED
    (.getSampleRate source-format)
    16
    (.getChannels source-format)
    (* (.getChannels source-format) 2)
    (.getSampleRate source-format)
    false))

(defn read-all-bytes [stream]
  (.readAllBytes stream))

(defn downmix-pcm16le-to-mono-floats [^bytes bs channel-count]
  (let [source-frame-size (* channel-count 2)
        frame-count       (quot (alength bs) source-frame-size)
        samples           (float-array frame-count)]
    (dotimes [frame frame-count]
      (let [base (* frame source-frame-size)
            summed
            (loop [ch 0
                   acc 0.0]
              (if (< ch channel-count)
                (let [sample (read-s16le bs (+ base (* ch 2)))]
                  (recur (inc ch) (+ acc (s16->float sample))))
                acc))]
        (aset-float samples frame (float (/ summed channel-count)))))
    samples))

(defn load-sample [path]
  (let [file (io/file path)]
    (when-not (.exists file)
      (throw (ex-info "Instrument file not found" {:path path})))

    (with-open [source-ais (AudioSystem/getAudioInputStream file)]
      (let [source-format (.getFormat source-ais)
            target-format (target-format-for source-format)
            converted-ais (AudioSystem/getAudioInputStream target-format source-ais)
            bytes         (read-all-bytes converted-ais)
            channels      (.getChannels target-format)
            rate          (.getSampleRate target-format)]

        (when-not (= (float rate) (float sample-rate))
          (throw
            (ex-info
              "Sample rate diferente do sample-rate da engine. Converta o arquivo para 44100 Hz por enquanto."
              {:path path
               :sample-rate rate
               :engine-sample-rate sample-rate})))

        {:path path
         :samples (downmix-pcm16le-to-mono-floats bytes channels)}))))

(defn load-instruments [paths]
  (mapv load-sample paths))

(defn start-voice [instrument start-offset]
  ;; pos negativo significa: ainda não começou dentro do buffer atual.
  {:samples (:samples instrument)
   :pos (- start-offset)})

(defn mix-voice-sample [voice frame-index]
  (let [pos (+ (:pos voice) frame-index)
        samples ^floats (:samples voice)]
    (if (and (>= pos 0)
             (< pos (alength samples)))
      (aget samples pos)
      0.0)))

(defn advance-voice [voice frames]
  (update voice :pos + frames))

(defn voice-alive? [voice]
  (let [samples ^floats (:samples voice)]
    (< (:pos voice) (alength samples))))

(defn render-buffer! [^bytes out voices frame-count]
  (java.util.Arrays/fill out (byte 0))

  (dotimes [frame frame-count]
    (let [mixed
          (reduce
            (fn [acc voice]
              (+ acc (mix-voice-sample voice frame)))
            0.0
            voices)

          ;; ganho simples para evitar clipping quando vários samples tocam juntos
          mixed (* 0.6 mixed)

          byte-index (* frame 2)]
      (write-s16le! out byte-index mixed))))

(defn events-for-step [song step]
  (:events (song step)))

(defn schedule-events [instruments events start-offset]
  (keep
    (fn [{:keys [type]}]
      (when-let [instrument (get instruments type)]
        (start-voice instrument start-offset)))
    events))

(defn test-tone []
  (let [line (open-output-line)
        seconds 1.0
        freq 440.0
        frame-count (int (* sample-rate seconds))
        out-buffer (byte-array (* frame-count frame-size))]

    (dotimes [i frame-count]
      (let [t (/ i sample-rate)
            s (* 0.3 (Math/sin (* 2 Math/PI freq t)))]
        (write-s16le! out-buffer (* i 2) s)))

    (write-audio! line out-buffer)

    (.drain line)
    (.stop line)
    (.close line)))

(defn listen [bpm instrument-paths song]
  (let [instruments       (load-instruments instrument-paths)
        line              (open-output-line)
        buffer-frames     512
        out-buffer        (byte-array (* buffer-frames frame-size))
        frames-per-step   (/ (* sample-rate 60.0) bpm)
        next-step-frame   (atom 0.0)
        current-frame     (atom 0)
        active-voices     (atom [])]

    (println "musp SourceDataLine engine started")
    (println "bpm:" bpm)
    (println "instruments:" (count instruments))
    (println "frames-per-step:" frames-per-step)

    (try
      (while true
        (let [buffer-start @current-frame
              buffer-end   (+ buffer-start buffer-frames)]

          ;; Agenda todos os steps que caem dentro deste buffer.
          (while (< @next-step-frame buffer-end)
            (let [step         (long (Math/floor (/ @next-step-frame frames-per-step)))
                  start-offset (long (- @next-step-frame buffer-start))
                  events       (events-for-step song step)
                  new-voices   (schedule-events instruments events start-offset)]
              (swap! active-voices into new-voices)
              (swap! next-step-frame + frames-per-step)))

          ;; Renderiza as vozes ativas para o buffer de saída.
          (render-buffer! out-buffer @active-voices buffer-frames)

          ;; Avança e remove vozes que acabaram.
          (swap! active-voices
                 (fn [voices]
                   (->> voices
                        (map #(advance-voice % buffer-frames))
                        (filter voice-alive?)
                        vec)))

          (write-audio! line out-buffer)
          (swap! current-frame + buffer-frames)))

      (finally
        (.drain line)
        (.stop line)
        (.close line)))))
