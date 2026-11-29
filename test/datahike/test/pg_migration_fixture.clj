(ns datahike.test.pg-migration-fixture
  (:require [datahike.api :as d]
            [datahike.pg.server :as server]))

(defn ensure-pg-schema!
  "Exercise schema migration independently of connection admission."
  [conn]
  (let [prepare #'server/prepare-pg-schema-tx]
    (when (seq (prepare (d/db conn)))
      (#'server/transact-recorded! conn [[:db.fn/call @prepare]]))))
