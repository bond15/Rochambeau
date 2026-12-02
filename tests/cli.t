  $ mkdir modules
  $ printf 'module Foo\nend\n' > modules/Foo.ro
  $ rochambeau check modules/Foo.ro
  Check Complete

  $ printf 'module Bar\nend\n' > modules/Foo.ro
  $ rochambeau check modules/Foo.ro
  modules/Foo.ro:1:8: Expected module Foo for Foo.ro, found Bar
    module Bar
           ^^^
  [1]

  $ printf 'module foo\nend\n' > modules/Foo.ro
  $ rochambeau check modules/Foo.ro
  modules/Foo.ro:1:8: Expected module Foo for Foo.ro, found foo
    module foo
           ^^^
  [1]

  $ cat > Demo.ro <<'EOF'
  > module Demo
  > one : Unit
  > one = star
  > copy : Unit
  > copy = one
  > end
  > EOF
  $ rochambeau check Demo.ro
  Check Complete

  $ cat > Functions.ro <<'EOF'
  > module Functions
  > F : Type
  > F = Unit → Unit
  > id : F
  > id x = x
  > result : Unit
  > result = id star
  > end
  > EOF
  $ rochambeau check Functions.ro
  Check Complete
  $ sed -i 's/id x = x/id x = ?/; /result/d' Functions.ro
  $ rochambeau check Functions.ro
  Functions.ro:5:8: Open goal in 'id'
    id x = ?
           ^
  x : Unit
  ────────
  ? : Unit
  [1]

  $ cat > basics.ro <<'EOF'
  > module basics
  > id : (A : Type) → A → A
  > id A x = x
  > --
  > twice : (A : Type) → (A → A) → A → A
  > twice A f x = f (f x)
  > --
  > package : (A : Type) → A → Σ[ X ∈ Type ] X
  > package A x = (A , x)
  > end
  > EOF
  $ rochambeau check basics.ro
  Check Complete

  $ printf '%s\r\n' 'module unit' '-- standalone' 'UnitTest : Unit -- signature' '-- before definition' > unit.ro
  $ printf '%b' 'UnitTest = star\r\nend-- trailing comment at EOF' >> unit.ro
  $ rochambeau check unit.ro
  Check Complete

  $ printf 'module primitive_goals\none : Unit\none = ?\n\nzero : Empty\nzero = ?\nend\n' > primitive_goals.ro
  $ rochambeau check primitive_goals.ro 2>goals
  [1]
  $ grep '^? : ' goals
  ? : Unit
  ? : Empty

  $ for file in ../examples/lib/Data/*.ro; do
  >   rochambeau check "$file" > actual.txt 2>&1 || exit 1
  >   echo 'Check Complete' | diff -u - actual.txt || exit 1
  > done

  $ (cd ../examples/nonexamples && for file in *.ro; do
  >   status=0
  >   rochambeau check "$file" > "$TMPDIR/diagnostic.txt" 2>&1 || status=$?
  >   test "$status" = 1 || exit 1
  >   diff -u "expected/${file%.ro}.txt" "$TMPDIR/diagnostic.txt" || exit 1
  > done)

  $ sed -e 's/^module hole$/module filled/' -e 's/= ?/= x/' ../examples/nonexamples/hole.ro > filled.ro
  $ rochambeau check filled.ro
  Check Complete

  $ printf 'module two\none : Type\none = ?\n\ntwo : Type\ntwo = ?\nend\n' > two.ro
  $ rochambeau check two.ro 2>goals
  [1]
  $ grep -c "Open goal in" goals
  2

  $ printf 'module bad_goal\nbad : Type Type\nbad = ?\nend\n' > bad_goal.ro
  $ rochambeau check bad_goal.ro 2>diagnostic
  [1]
  $ head -1 diagnostic
  bad_goal.ro:2:7: error while checking the signature of 'bad': Application requires a function

  $ printf 'module extra\nbad : Type\nbad x = ?\nend\n' > extra.ro
  $ rochambeau check extra.ro 2>diagnostic
  [1]
  $ head -1 diagnostic
  extra.ro:3:9: error while checking the body of 'bad': No function parameter in the signature for x

  $ printf 'module nested\nbad : (A : Type) → A\nbad A = (A , ?)\nend\n' > nested.ro
  $ rochambeau check nested.ro 2>diagnostic
  [1]
  $ head -1 diagnostic
  nested.ro:3:14: Syntax error

  $ sed -e 's/^module basics$/module bad/' -e 's/(A , x)/(A , A)/' basics.ro > bad.ro
  $ rochambeau check bad.ro
  bad.ro:9:15: error while checking the body of 'package': Type mismatch
    package A x = (A , A)
                  ^^^^^^^
  [1]

  $ printf 'module unbound\nid : (A : Type) → B\nid A = A\nend\n' > unbound.ro
  $ rochambeau check unbound.ro
  unbound.ro:2:19: Unbound name: B
    id : (A : Type) → B
                      ^
  [1]

  $ printf 'module signature\nbad : Type Type\nbad = Type\nend\n' > signature.ro
  $ rochambeau check signature.ro
  signature.ro:2:7: error while checking the signature of 'bad': Application requires a function
    bad : Type Type
          ^^^^^^^^^
  [1]

  $ printf 'module names\na : Type 1\nb = Type\nend\n' > names.ro
  $ rochambeau check names.ro
  names.ro:3:1: Expected definition of 'a', found 'b'
    b = Type
    ^
  [1]

  $ printf 'module token\na : Type @\nend\n' > token.ro
  $ rochambeau check token.ro
  token.ro:2:10: Unexpected character
    a : Type @
             ^
  [1]

  $ printf 'module syntax\na : Type →\nend\n' > syntax.ro
  $ rochambeau check syntax.ro
  syntax.ro:2:11: Syntax error
    a : Type →
              ^
  [1]

  $ rochambeau check missing.ro 2> file-error
  [1]
  $ grep -q missing.ro file-error
  $ rochambeau check
  Usage: rochambeau check filename.ro
  [2]

  $ cat > Motives.ro <<'RO'
  > module Motives
  > unitElim : (P : Unit → Type) → P star → (u : Unit) → P u
  > unitElim P base u = case u with P of { star → base }
  > pathElim : (A : Type) → (x : A) → (P : (y : A) → Id A x y → Type) → P x (refl x) → (y : A) → (p : Id A x y) → P y p
  > pathElim A x P base y p = J p with P of { base }
  > end
  > RO
  $ rochambeau check Motives.ro
  Check Complete
