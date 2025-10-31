{:bpm 120
 :events
 [0 {:osc.1.freq :A#5 ; osc.1.gate 1 = implicit if freq is set
     :osc.1.wave.sqr 1 :filter.osc.1 1
     :filter.freq 5000 :duration 0.5} ; duration = gate off after X (ppqn)
  1 {}
  2 {}
  3 {:osc.1.freq :D-4} ; gate = 1 implicit

  4 {}
  5 {:osc.1.gate 0}
  6 {:osc.1.freq :D-4} ; gate = 1 implicit
  7 {}

  8 {}
  9 {}
  10 {}
  11 {}

  12 {}
  13 {}
  14 {}
  15 {}]}
