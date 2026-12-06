(ns metabase.driver.sql-jdbc.connection.tailscale
  "POC: connect to databases through Tailscale via `mb-tsproxy` (design: ~/cases/designs/tailscale-db-connectivity).

  The JVM never talks to the tailnet itself. It starts (managed) or attaches to (attached) `mb-tsproxy`, which listens
  on a Unix socket only. Per database it opens a loopback forwarder: each accepted TCP connection becomes a
  `CONNECT ip:port` on the proxy's socket. The driver sees `localhost:<port>`, as with an SSH tunnel.

  Env (POC subset): MB_TAILSCALE_MODE (disabled|managed|attached), MB_TAILSCALE_PROXY (binary, managed),
  MB_TAILSCALE_SOCKET (required when attached), MB_TAILSCALE_AUTH_KEY, MB_TAILSCALE_TAGS (default tag:metabase),
  MB_TAILSCALE_HOSTNAME."
  (:require
   [clojure.string :as str]
   [metabase.driver.settings :as driver.settings]
   [metabase.util.json :as json]
   [metabase.util.log :as log])
  (:import
   (java.io BufferedReader InputStream InputStreamReader OutputStream)
   (java.net InetAddress InetSocketAddress ServerSocket Socket URLEncoder UnixDomainSocketAddress)
   (java.nio ByteBuffer)
   (java.nio.channels SocketChannel)
   (java.nio.charset StandardCharsets)
   (java.nio.file Files Path)
   (java.nio.file.attribute FileAttribute PosixFilePermissions)
   (java.util.concurrent TimeUnit)))

(set! *warn-on-reflection* true)

(def ^:private supported-drivers
  "POC: only Postgres has been checked to build its URL from `:host`/`:port` alone."
  #{:postgres})

(defn- env [k] (not-empty (System/getenv k)))

(defn mode
  "`:disabled`, `:managed` or `:attached`."
  []
  (keyword (or (env "MB_TAILSCALE_MODE") "disabled")))

(defn- tailscale-error [error-key msg & [cause]]
  (ex-info msg {:tailscale-error error-key :status-code 400} cause))

;;; ------------------------------------------- HTTP over the Unix socket --------------------------------------------

(defn- open-channel ^SocketChannel [^String socket-path]
  (SocketChannel/open (UnixDomainSocketAddress/of socket-path)))

(defn- write-all! [^SocketChannel ch ^bytes bs]
  (let [buf (ByteBuffer/wrap bs)]
    (while (.hasRemaining buf)
      (.write ch buf))))

(defn- read-head
  "Read the response head byte by byte up to the blank line, so no body bytes are consumed. Returns [status head]."
  [^SocketChannel ch]
  (let [one (ByteBuffer/allocate 1)
        sb  (StringBuilder.)]
    (loop []
      (.clear one)
      (when (neg? (.read ch one))
        (throw (tailscale-error :tailscale-not-running "mb-tsproxy closed the connection")))
      (.append sb (char (bit-and 0xff (.get one 0))))
      (when-not (str/ends-with? sb "\r\n\r\n")
        (when (> (.length sb) 16384)
          (throw (tailscale-error :tailscale-not-running "mb-tsproxy sent an oversized response head")))
        (recur)))
    (let [head (str sb)]
      [(parse-long (second (str/split head #" " 3))) head])))

(defn- read-rest ^String [^SocketChannel ch]
  (let [buf (ByteBuffer/allocate 8192)
        out (java.io.ByteArrayOutputStream.)]
    (loop []
      (.clear buf)
      (let [n (.read ch buf)]
        (when (pos? n)
          (.write out (.array buf) 0 n))
        (when-not (neg? n) (recur))))
    (String. (.toByteArray out) StandardCharsets/UTF_8)))

(defn- request
  "One HTTP/1.0 request to mb-tsproxy (1.0, so Go answers without chunked encoding and closes). Returns
  {:status n :body parsed-json-or-string}."
  [socket-path method path & [body]]
  (with-open [ch (open-channel socket-path)]
    (let [payload (some-> body json/encode (.getBytes StandardCharsets/UTF_8))]
      (write-all! ch (.getBytes (str method " " path " HTTP/1.0\r\nHost: mb-tsproxy\r\n"
                                     (when payload
                                       (str "Content-Type: application/json\r\nContent-Length: " (alength ^bytes payload) "\r\n"))
                                     "\r\n")
                                StandardCharsets/UTF_8))
      (when payload (write-all! ch payload))
      (let [[status _] (read-head ch)
            body       (read-rest ch)]
        {:status status
         :body   (try (json/decode+kw body) (catch Throwable _ body))}))))

;;; ------------------------------------------------ Proxy lifecycle ------------------------------------------------

(defonce ^:private proxy-state (atom nil))

(defn- host-dial-policy []
  (name (or (driver.settings/warehouse-allowed-networks) :allow-all)))

(defn- private-socket-path
  "A 0700 directory per JVM; Unix socket paths are limited to ~104 bytes, so keep it short."
  []
  (let [dir (Files/createTempDirectory (Path/of "/tmp" (make-array String 0)) "mbts-"
                                       (into-array FileAttribute [(PosixFilePermissions/asFileAttribute
                                                                   (PosixFilePermissions/fromString "rwx------"))]))]
    (str (.resolve dir "proxy.sock"))))

(defn- pipe-logs! [^Process p]
  (Thread/startVirtualThread
   (fn []
     (with-open [r (BufferedReader. (InputStreamReader. (.getInputStream p) StandardCharsets/UTF_8))]
       (doseq [line (line-seq r)]
         (log/info "mb-tsproxy:" line))))))

(defn- wait-for-socket! [socket-path]
  (loop [tries 100]
    (let [ok? (try (= 200 (:status (request socket-path "GET" "/v1/status"))) (catch Throwable _ false))]
      (cond ok?          true
            (pos? tries) (do (Thread/sleep 100) (recur (dec tries)))
            :else        (throw (tailscale-error :tailscale-not-running "mb-tsproxy did not come up"))))))

(defn- start-proxy! []
  (let [binary (or (env "MB_TAILSCALE_PROXY") "mb-tsproxy")
        sock   (private-socket-path)
        cmd    [binary (str "--socket=" sock) (str "--host-dial=" (host-dial-policy)) "--no-logs"]
        p      (-> (ProcessBuilder. ^java.util.List cmd) (.redirectErrorStream true) (.start))]
    (log/info "Starting mb-tsproxy:" (str/join " " cmd))
    (pipe-logs! p)
    (wait-for-socket! sock)
    {:process p :socket sock}))

(defn- default-hostname []
  (or (env "MB_TAILSCALE_HOSTNAME")
      (str "metabase-poc-" (subs (str (random-uuid)) 0 6))))

(defn- up! [socket-path]
  (let [key (or (env "MB_TAILSCALE_AUTH_KEY")
                (throw (tailscale-error :tailscale-needs-login "MB_TAILSCALE_AUTH_KEY is not set")))
        tags (str/split (or (env "MB_TAILSCALE_TAGS") "tag:metabase") #",")
        {:keys [status body]} (request socket-path "POST" "/v1/up"
                                       {:auth_key key :hostname (default-hostname) :tags tags :ephemeral true})]
    (when-not (= 200 status)
      (throw (tailscale-error :tailscale-needs-login (str "mb-tsproxy up failed: " body))))
    (log/info "Tailscale node is up")))

(defn- logout-and-stop! []
  (when-let [{:keys [^Process process socket]} @proxy-state]
    (try (request socket "POST" "/v1/logout") (catch Throwable _))
    (when process
      (.destroy process)
      (.waitFor process 5 TimeUnit/SECONDS))))

(defonce ^:private shutdown-hook
  (delay (.addShutdownHook (Runtime/getRuntime) (Thread. ^Runnable logout-and-stop!))))

(defn- status [socket-path]
  (:body (request socket-path "GET" "/v1/status")))

(defn ensure-proxy!
  "Return the socket path of a running, logged-in proxy, starting it if needed."
  ^String []
  (locking proxy-state
    (case (mode)
      :disabled (throw (tailscale-error :tailscale-disabled "Tailscale isn't enabled on this Metabase (MB_TAILSCALE_MODE)"))
      :attached (when-not @proxy-state
                  (reset! proxy-state {:socket (or (env "MB_TAILSCALE_SOCKET")
                                                   (throw (tailscale-error :tailscale-disabled "MB_TAILSCALE_SOCKET is required in attached mode")))}))
      ;; managed: in the official image the entrypoint has started the proxy as `mbts` and set MB_TAILSCALE_SOCKET;
      ;; the JVM uses it and still brings it up. Otherwise (JAR) the JVM starts it as a child process.
      :managed  (if-let [sock (env "MB_TAILSCALE_SOCKET")]
                  (when-not @proxy-state
                    (reset! proxy-state {:socket sock}))
                  (let [{:keys [^Process process]} @proxy-state]
                    (when-not (and process (.isAlive process))
                      (reset! proxy-state (start-proxy!))
                      @shutdown-hook))))
    (let [sock (:socket @proxy-state)
          st   (status sock)]
      (when-not (= "Running" (:state st))
        (if (= :managed (mode))
          (up! sock)
          (throw (tailscale-error :tailscale-needs-login (str "mb-tsproxy is " (:state st))))))
      ;; the policy check from design 6.5: the proxy must not be looser than Metabase
      (let [st   (status sock)
            rank {"external-only" 0 "allow-private" 1 "allow-all" 2}]
        (when-not (<= (get rank (:host_dial st) 99) (get rank (host-dial-policy)))
          (throw (tailscale-error :tailscale-unsafe-config
                                  (format "mb-tsproxy host-dial policy %s is looser than warehouse-allowed-networks %s"
                                          (:host_dial st) (host-dial-policy))))))
      sock)))

;;; ---------------------------------------------------- Resolve ----------------------------------------------------

(defn- ip-literal? [^String host]
  (try (InetAddress/ofLiteral host) true (catch IllegalArgumentException _ false)))

(defn resolve-host
  "IP literal as is; otherwise the tailnet's DNS via `/v1/resolve`; on 404 only, the JVM's resolver."
  ^String [socket-path ^String host]
  (if (ip-literal? host)
    host
    (let [{:keys [status body]} (request socket-path "GET" (str "/v1/resolve?name=" (URLEncoder/encode host StandardCharsets/UTF_8)))]
      (case (long status)
        200 (let [addrs (:addrs body)]
              (log/infof "Tailscale: %s -> %s (%s %s)" host addrs (:source body) (or (:resolver body) ""))
              (or (first (filter #(not (str/includes? % ":")) addrs)) (first addrs)))
        404 (let [ip (.getHostAddress (InetAddress/getByName host))]
              (log/infof "Tailscale: %s not in tailnet DNS; JVM resolver gave %s" host ip)
              ip)
        (throw (tailscale-error :tailscale-dns-failed (str "Couldn't resolve " host " through the tailnet: " (or (:error body) body))))))))

;;; --------------------------------------------------- Forwarder ---------------------------------------------------

(defn check-route!
  "Ask the proxy whether a CONNECT to `ip` would be allowed, without dialing. A refused CONNECT can only reach the
  JDBC driver as a closed socket (\"The connection attempt failed\"), so the specific error is raised here, before the
  forwarder opens."
  [socket-path ^String ip]
  (let [{:keys [status body]} (request socket-path "GET" (str "/v1/check?dst=" (URLEncoder/encode ip StandardCharsets/UTF_8)))]
    (when-not (= 200 status)
      (throw (tailscale-error (keyword (or (:error body) "tailscale-dial-failed"))
                              (str "Can't reach " ip " through the tailnet: " (or (:error body) body)
                                   (when-let [why (:reason body)] (str " (" why ")"))))))
    (:via body)))

(defn- connect-through-proxy!
  "Open a CONNECT tunnel to `target` (\"ip:port\"). Returns the channel, positioned after the response head."
  ^SocketChannel [socket-path ^String target]
  (let [ch (open-channel socket-path)]
    (try
      (write-all! ch (.getBytes (str "CONNECT " target " HTTP/1.1\r\nHost: " target "\r\n\r\n") StandardCharsets/UTF_8))
      (let [[status head] (read-head ch)]
        (when-not (= 200 status)
          (throw (tailscale-error (case (long status)
                                    403 :tailscale-host-not-in-tailnet
                                    503 :tailscale-unsafe-config
                                    :tailscale-dial-failed)
                                  (str "mb-tsproxy refused CONNECT " target ": " (str/trim head)))))
        ch)
      (catch Throwable e
        (.close ch)
        (throw e)))))

(defn- pump-tcp->unix [^Socket s ^SocketChannel ch]
  (let [in  (.getInputStream s)
        buf (byte-array 16384)]
    (try
      (loop []
        (let [n (.read ^InputStream in buf)]
          (when (pos? n)
            (let [bb (ByteBuffer/wrap buf 0 n)]
              (while (.hasRemaining bb) (.write ch bb)))
            (recur))))
      (catch Throwable _)
      (finally (try (.shutdownOutput ch) (catch Throwable _))))))

(defn- pump-unix->tcp [^SocketChannel ch ^Socket s]
  (let [out ^OutputStream (.getOutputStream s)
        bb  (ByteBuffer/allocate 16384)]
    (try
      (loop []
        (.clear bb)
        (let [n (.read ch bb)]
          (when (pos? n)
            (.write out (.array bb) 0 n)
            (.flush out)
            (recur))))
      (catch Throwable _)
      (finally (try (.shutdownOutput s) (catch Throwable _))))))

(defn- handle-client! [socket-path target ^Socket client]
  (try
    (let [ch (connect-through-proxy! socket-path target)
          t  (Thread/startVirtualThread #(pump-tcp->unix client ch))]
      (pump-unix->tcp ch client)
      (.join t)
      (.close ch))
    (catch Throwable e
      (log/warn "Tailscale forwarder:" (ex-message e)))
    (finally
      (.close client))))

(defn start-forwarder!
  "Listen on 127.0.0.1:0; each accepted connection is a CONNECT to `target-ip`:`target-port` through the proxy."
  [socket-path target-ip target-port]
  (let [ss     (doto (ServerSocket.) (.bind (InetSocketAddress. "127.0.0.1" 0)))
        target (str (if (str/includes? target-ip ":") (str "[" target-ip "]") target-ip) ":" target-port)]
    (Thread/startVirtualThread
     (fn []
       (while (not (.isClosed ss))
         (try
           (let [c (.accept ss)]
             (Thread/startVirtualThread #(handle-client! socket-path target c)))
           (catch Throwable _)))))
    (log/infof "Tailscale forwarder 127.0.0.1:%d -> %s" (.getLocalPort ss) target)
    {:server-socket ss :port (.getLocalPort ss) :target target}))

(defn close-forwarder!
  "Close the forwarder carried on a pool spec or details map, if any."
  [spec-or-details]
  (when-let [{:keys [^ServerSocket server-socket target]} (:tailscale-forwarder spec-or-details)]
    (log/infof "Closing Tailscale forwarder to %s" target)
    (.close server-socket)))

;;; ----------------------------------------------------- Hooks -----------------------------------------------------

(def internal-keys
  "Keys this namespace adds to details; never passed to a JDBC driver."
  [:tailscale-enabled :tailscale-forwarder :tailscale-orig-host :tailscale-orig-port])

(defn strip-internal-keys
  "Details without the Tailscale keys, for building a JDBC spec."
  [details]
  (apply dissoc details internal-keys))

(defn use-tailscale? [details]
  (boolean (:tailscale-enabled details)))

(defn incorporate-tailscale-details
  "If `details` has `:tailscale-enabled`, point `:host`/`:port` at a new loopback forwarder through the tailnet. Fails
  closed: never falls back to a direct connection."
  [driver details]
  (cond
    (not (use-tailscale? details)) details
    (:tailscale-forwarder details) details
    :else
    (do
      (when-not (contains? supported-drivers driver)
        (throw (tailscale-error :tailscale-disabled (str "Driver " driver " can't connect through Tailscale yet"))))
      (when (:tunnel-enabled details)
        (throw (tailscale-error :tailscale-disabled "An SSH tunnel and Tailscale can't both be on")))
      (let [sock (ensure-proxy!)
            host (:host details)
            port (:port details)
            ip   (resolve-host sock host)
            _    (check-route! sock ip)
            fwd  (start-forwarder! sock ip port)]
        (assoc details
               :host "localhost"
               :port (:port fwd)
               :tailscale-orig-host host
               :tailscale-orig-port port
               :tailscale-forwarder fwd)))))

(defn do-with-tailscale-forward
  "Unpooled: open a forwarder for the duration of `f`."
  [driver details f]
  (if (use-tailscale? details)
    (let [details' (incorporate-tailscale-details driver details)]
      (try (f details')
           (finally (close-forwarder! details'))))
    (f details)))
