(ns sim.vision
  "Fog of war: what a player observes about the ENEMY.
  PHASE 1 PLACEHOLDER: `observe` returns no contacts. Sensors, noise and contact IDs
  (CLAUDE.md 4.5) are implemented in Phase 2; the signature stays the same.")

(defn observe
  "Observation of `player`: {:t seconds :contacts [...]}. Contacts are always empty for now."
  [world _player]
  {:t (* (double (:tick world)) (double (:dt world)))
   :contacts []})
