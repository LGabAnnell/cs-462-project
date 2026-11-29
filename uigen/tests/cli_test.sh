#!/usr/bin/env bash
set -eu
exe=$(realpath "$1")
tmpdir=$(mktemp -d)
trap 'rm -rf "$tmpdir"' EXIT
fail() { printf 'CLI test failed: %s\n' "$1" >&2; exit 1; }

cat >"$tmpdir/counter.ui" <<'PROGRAM'
event inc : Unit
event n : Int
let one = fn (u : Unit) -> 1
let plus = mapE one inc
let add = fn (a : Int) -> fn (b : Int) -> a + b
let count = fold 0 add plus
let shown = map (fn (x : Int) -> text (show x)) count
render column [button "+" inc; dyn shown]
PROGRAM
printf 'inc\n\ninc inc\nn=true\nunknown\ninc\n' | "$exe" "$tmpdir/counter.ui" >"$tmpdir/out" 2>"$tmpdir/err" || fail counter
cat >"$tmpdir/expected" <<'EXPECTED'
<!-- tick 0 -->
<div class="column">
  <button data-on="inc">+</button>
  <span>0</span>
</div>
<!-- tick 1 -->
<div class="column">
  <button data-on="inc">+</button>
  <span>1</span>
</div>
<!-- tick 3 -->
<div class="column">
  <button data-on="inc">+</button>
  <span>2</span>
</div>
EXPECTED
cmp "$tmpdir/expected" "$tmpdir/out" || fail 'tick frames'
[ "$(head -n 2 "$tmpdir/err")" = 'inc
n=<Int>' ] || fail 'counter events'
[ "$(grep -c '^Event error:' "$tmpdir/err")" -eq 3 ] || fail 'invalid input diagnostics'

cat >"$tmpdir/strings.ui" <<'PROGRAM'
event name : String
event number : Int
event flag : Bool
let current = hold "initial" name
let display = map (fn (s : String) -> text s) current
render row [dyn display; column []]
PROGRAM
printf 'name="Ada Lovelace" number=-3 flag=true\nname="<&\\\"\x27\\n"\nname="ignored" number=4611686018427387904\nname="end"\n' | "$exe" "$tmpdir/strings.ui" >"$tmpdir/out" 2>"$tmpdir/err" || fail strings
grep -Fq '<span>Ada Lovelace</span>' "$tmpdir/out" || fail 'string payload'
grep -Fq '<span>&lt;&amp;&quot;&#39;&#10;</span>' "$tmpdir/out" || fail 'escaping'
grep -Fq '<div class="column"></div>' "$tmpdir/out" || fail 'empty column'
grep -Fq '<!-- tick 3 -->' "$tmpdir/out" || fail 'invalid tick recovery'
[ "$(head -n 3 "$tmpdir/err")" = 'name=<String>
number=<Int>
flag=<Bool>' ] || fail 'string events'
[ "$(grep -c '^Event error:' "$tmpdir/err")" -eq 1 ] || fail 'invalid integer diagnostic'

printf 'render text "static"\n' | "$exe" >"$tmpdir/out" || fail static
[ "$(cat "$tmpdir/out")" = '<!-- tick 0 -->
<span>static</span>' ] || fail 'static output'
printf 'render text (show (-4611686018427387904))\n' | "$exe" >"$tmpdir/out" || fail minimum
grep -Fq '<span>-4611686018427387904</span>' "$tmpdir/out" || fail 'minimum integer'
printf 'render text (show (4611686018427387903 + 1))\n' | "$exe" >"$tmpdir/out" || fail wrap
grep -Fq '<span>-4611686018427387904</span>' "$tmpdir/out" || fail 'integer wraparound'
printf 'render 1 + 2\n' | "$exe" --mode eval >"$tmpdir/out" || fail 'eval mode'
[ "$(cat "$tmpdir/out")" = 3 ] || fail 'eval result'
printf 'render 1\n' | "$exe" --mode construct >"$tmpdir/out" || fail 'construct mode'
grep -Fq 'render: 1' "$tmpdir/out" || fail 'construct output'

reject() {
  if printf '%s\n' "$1" | "$exe" >"$tmpdir/out" 2>"$tmpdir/err"; then fail "accepted $1"; fi
  [ -s "$tmpdir/err" ] || fail 'missing diagnostic'
}
reject 'render show'
reject 'render text (show 1 2)'
reject 'let show = 1 render text "x"'
reject 'event e : Unit let f = fn (x : Int) -> let h = hold x e in x render text "x"'
reject 'event e : Unit let f = fn (x : Int) -> fn (y : Int) -> let h = hold x e in y render text "x"'
reject 'event e : Unit let b = e render button "x" b'
reject 'event e : Unit event e : Unit render text "x"'
reject 'let e = 1 event e : Unit render text "x"'
reject 'let x = e event e : Unit render text "x"'
reject 'event e : Int render button "x" e'
reject 'event e : List Int render text "x"'
reject 'let x : Bool = 1 render text "x"'
reject 'render text (if true then "ok" else missing)'
reject 'render text (show 4611686018427387904)'

cat >"$tmpdir/snapshot.ui" <<'PROGRAM'
event reading : Int
event capture : Unit
let current = hold 0 reading
let select = fn (u : Unit) -> fn (n : Int) -> n
let sampled = snapshot select capture current
let saved = hold 0 sampled
let display = map (fn (n : Int) -> text (show n)) saved
render dyn display
PROGRAM
printf 'reading=4 capture\nreading=5\ncapture=()\n' | "$exe" "$tmpdir/snapshot.ui" >"$tmpdir/out" 2>"$tmpdir/err" || fail 'snapshot run'
[ "$(cat "$tmpdir/out")" = '<!-- tick 0 -->
<span>0</span>
<!-- tick 1 -->
<span>4</span>
<!-- tick 3 -->
<span>5</span>' ] || fail 'same-tick snapshot and suppression'
[ "$(cat "$tmpdir/err")" = 'reading=<Int>
capture' ] || fail 'snapshot events'
printf 'event e : Unit let f = fn (u : Unit) -> button "x" e render f ()\n' | "$exe" >"$tmpdir/out" || fail 'lambda captures event'
grep -Fq '<button data-on="e">x</button>' "$tmpdir/out" || fail 'captured event button'
printf 'render text "a\\rb"\n' | "$exe" >"$tmpdir/out" || fail 'carriage return'
grep -Fq '<span>a&#13;b</span>' "$tmpdir/out" || fail 'carriage return escaping'

reject 'render column [text "x";]'
reject 'render text (show (1-4611686018427387904))'
printf 'render text (show (2 * -3))\n' | "$exe" >"$tmpdir/out" || fail 'negative multiplication'
grep -Fq '<span>-6</span>' "$tmpdir/out" || fail 'negative multiplication result'
printf 'let f = 4 render f -3\n' | "$exe" --mode eval >"$tmpdir/out" || fail 'subtraction after identifier'
[ "$(cat "$tmpdir/out")" = 1 ] || fail 'subtraction parse'
printf 'render text (show (2 * -4611686018427387904))\n' | "$exe" >"$tmpdir/out" || fail 'minimum integer multiplication'
grep -Fq '<span>0</span>' "$tmpdir/out" || fail 'minimum integer multiplication result'
printf 'render text (show (1 - 4611686018427387904))\n' | "$exe" >"$tmpdir/out" 2>"$tmpdir/err" && fail 'accepted overflow after minus'
grep -Fq 'lexical error: Integer out of range' "$tmpdir/err" || fail 'overflow diagnostic'
cat >"$tmpdir/empty-seeds.ui" <<'PROGRAM'
event click : Unit
let toList = fn (u : Unit) -> column []
let append = fn (xs : List UI) -> fn (u : Unit) -> xs
let items = mapE (fn (u : Unit) -> [text "x"]) click
let held = hold [] items
let folded = fold [] append click
render column [dyn (map (fn (xs : List UI) -> column xs) held); dyn (map (fn (xs : List UI) -> row xs) folded)]
PROGRAM
printf 'click\n' | "$exe" "$tmpdir/empty-seeds.ui" >"$tmpdir/out" 2>"$tmpdir/err" || fail 'contextual empty seeds'
grep -Fq '<span>x</span>' "$tmpdir/out" || fail 'contextual hold value'
grep -Fq '<div class="row"></div>' "$tmpdir/out" || fail 'contextual fold value'
printf 'event e : Unit render 1\n' | "$exe" --mode eval >"$tmpdir/out" 2>"$tmpdir/err" && fail 'eval event accepted'
grep -Fq 'unsupported in eval mode' "$tmpdir/err" || fail 'eval event diagnostic'
"$exe" --mode eval programs/functions.ui >"$tmpdir/out" || fail 'functions fixture'
[ "$(cat "$tmpdir/out")" = '[7; 11; 16]' ] || fail 'functions fixture result'
"$exe" --mode eval programs/closures.ui >"$tmpdir/out" || fail 'closures fixture'
[ "$(cat "$tmpdir/out")" = '[11; 15; 100]' ] || fail 'closures fixture result'
"$exe" --mode eval programs/conditionals.ui >"$tmpdir/out" 2>"$tmpdir/err" && fail 'dead unbound branch accepted'
printf 'render if false then missing else "safe"\n' | "$exe" --mode eval >"$tmpdir/out" 2>"$tmpdir/err" && fail 'dead unbound branch accepted'
grep -Fq 'unbound variable: missing' "$tmpdir/err" || fail 'dead branch diagnostic'
printf 'let x = 3\nlet y = 4\nrender @\n' | "$exe" >"$tmpdir/out" 2>"$tmpdir/err" && fail 'lexical error accepted'
grep -Fq '<stdin>:3:8: lexical error:' "$tmpdir/err" || fail 'lexical location'
"$exe" "$tmpdir/missing.ui" >"$tmpdir/out" 2>"$tmpdir/err" && fail 'missing file accepted'
grep -Fq "$tmpdir/missing.ui" "$tmpdir/err" || fail 'missing file diagnostic'
"$exe" --mode invalid >"$tmpdir/out" 2>"$tmpdir/err" && fail 'invalid mode accepted'
grep -Fq 'Usage:' "$tmpdir/err" || fail 'invalid mode usage'
printf 'render 42\n' >"$tmpdir/-demo.ui"
(cd "$tmpdir" && "$exe" --mode eval -- -demo.ui >out) || fail 'dash-prefixed file'
[ "$(cat "$tmpdir/out")" = 42 ] || fail 'dash-prefixed file result'

printf 'name="Ada Lovelace" enabled=true\nenabled=false\n' | "$exe" programs/demo_profile.ui >"$tmpdir/out" 2>"$tmpdir/err" || fail 'profile demo'
[ "$(cat "$tmpdir/out")" = '<!-- tick 0 -->
<div class="column">
  <span>Profile</span>
  <span>Hidden</span>
</div>
<!-- tick 1 -->
<div class="column">
  <span>Profile</span>
  <span>Ada Lovelace</span>
</div>
<!-- tick 2 -->
<div class="column">
  <span>Profile</span>
  <span>Hidden</span>
</div>' ] || fail 'profile demo frames'
[ "$(cat "$tmpdir/err")" = 'name=<String>
enabled=<Bool>' ] || fail 'profile demo events'

printf 'left=8 right=3\nright=4\n' | "$exe" programs/demo_merge.ui >"$tmpdir/out" 2>"$tmpdir/err" || fail 'merge demo'
[ "$(cat "$tmpdir/out")" = '<!-- tick 0 -->
<div class="column">
  <span>Latest result</span>
  <span>0</span>
</div>
<!-- tick 1 -->
<div class="column">
  <span>Latest result</span>
  <span>5</span>
</div>
<!-- tick 2 -->
<div class="column">
  <span>Latest result</span>
  <span>4</span>
</div>' ] || fail 'merge demo frames'
[ "$(cat "$tmpdir/err")" = 'left=<Int>
right=<Int>' ] || fail 'merge demo events'

"$exe" programs/demo_static.ui >"$tmpdir/out" 2>"$tmpdir/err" || fail 'static demo'
[ "$(cat "$tmpdir/out")" = '<!-- tick 0 -->
<div class="column">
  <div class="row"></div>
  <span>12 &lt;ready&gt; &amp; waiting</span>
</div>' ] || fail 'static demo frame'
[ ! -s "$tmpdir/err" ] || fail 'static demo stderr'
