  $ cdict-tool build -s subst.json -o dict main:words.combined
  Parsing "words.combined"
  Built dictionary "main" (3 words)
  Done.

  $ cdict-tool query -s subst.json dict at
  found: "at" freq=9 index=0
  prefix: "\195\165t" freq=14 index=3
  prefix: "at" freq=9 index=0
  prefix: "\226\134\146" freq=0 index=4
  close match: "\195\165t" distance=1 freq=14 index=3
  close match: "\226\134\146" distance=1 freq=0 index=4
  close match: "\195\165t" distance=2 freq=14 index=3
  close match: "at" distance=2 freq=9 index=0

  $ cdict-tool query -s subst.json dict åt
  found: "\195\165t" freq=14 index=3
  prefix: "\195\165t" freq=14 index=3
  close match: "\195\165t" distance=2 freq=14 index=3
  close match: "at" distance=2 freq=9 index=0
  found: "at" freq=9 index=0
  prefix: "\195\165t" freq=14 index=3
  prefix: "at" freq=9 index=0
  prefix: "\226\134\146" freq=0 index=4
  close match: "\195\165t" distance=1 freq=14 index=3
  close match: "\226\134\146" distance=1 freq=0 index=4
  close match: "\195\165t" distance=2 freq=14 index=3
  close match: "at" distance=2 freq=9 index=0
