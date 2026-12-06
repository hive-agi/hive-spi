(ns hive-spi.resolve-fixture
  "A namespace that resolve-test unloads and then reaches by symbol, to pin
   that loaded-var never loads. Nothing requires it statically.")

;; SPDX-License-Identifier: MIT

(def answer 42)
