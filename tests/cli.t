  $ cat > basics.ro <<'EOF'
  > id : (A : Type) → A → A
  > id A x = x
  > --
  > twice : (A : Type) → (A → A) → A → A
  > twice A f x = f (f x)
  > --
  > package : (A : Type) → A → Σ[ X ∈ Type ] X
  > package A x = (A , x)
  > EOF
  $ rochambeau check basics.ro
  Checked 3 declarations.

  $ printf '%s\r\n' '-- standalone' 'UnitTest : Unit -- signature' '-- before definition' > unit.ro
  $ printf '%s' 'UnitTest = star-- trailing comment at EOF' >> unit.ro
  $ rochambeau check unit.ro
  Checked 1 declaration.

  $ printf 'one : Unit\none = ?\n\nzero : Empty\nzero = ?\n' > primitive-goals.ro
  $ rochambeau check primitive-goals.ro 2>goals
  [1]
  $ grep '^? : ' goals
  ? : Unit
  ? : Empty

  $ printf '%s\n' 'start : Empty' '-- star inhabits Unit' 'start = star' > empty.ro
  $ rochambeau check empty.ro
  empty.ro:3:9: error while checking the body of 'start': Type mismatch
    start = star
            ^^^^
  [1]

  $ rochambeau check ../examples/hole.ro
  ../examples/hole.ro:2:10: Open goal in 'id'
    id A x = ?
             ^
  A : Type
  x : A
  ────────
  ? : A
  Incomplete: 1 open goal.
  [1]

  $ sed 's/= ?/= x/' ../examples/hole.ro > filled.ro
  $ rochambeau check filled.ro
  Checked 1 declaration.

  $ printf 'one : Type\none = ?\n\ntwo : Type\ntwo = ?\n' > two.ro
  $ rochambeau check two.ro 2>goals
  [1]
  $ tail -1 goals
  Incomplete: 2 open goals.

  $ printf 'bad : Type Type\nbad = ?\n' > bad-goal.ro
  $ rochambeau check bad-goal.ro 2>diagnostic
  [1]
  $ head -1 diagnostic
  bad-goal.ro:1:7: error while checking the signature of 'bad': Application requires a function

  $ printf 'bad : Type\nbad x = ?\n' > extra.ro
  $ rochambeau check extra.ro 2>diagnostic
  [1]
  $ head -1 diagnostic
  extra.ro:2:9: error while checking the body of 'bad': No function parameter in the signature for x

  $ printf 'bad : (A : Type) → A\nbad A = (A , ?)\n' > nested.ro
  $ rochambeau check nested.ro 2>diagnostic
  [1]
  $ head -1 diagnostic
  nested.ro:2:14: Syntax error

  $ sed 's/(A , x)/(A , A)/' basics.ro > bad.ro
  $ rochambeau check bad.ro
  bad.ro:8:15: error while checking the body of 'package': Type mismatch
    package A x = (A , A)
                  ^^^^^^^
  [1]

  $ printf 'id : (A : Type) → B\nid A = A\n' > unbound.ro
  $ rochambeau check unbound.ro
  unbound.ro:1:19: Unbound name: B
    id : (A : Type) → B
                      ^
  [1]

  $ printf 'bad : Type Type\nbad = Type\n' > signature.ro
  $ rochambeau check signature.ro
  signature.ro:1:7: error while checking the signature of 'bad': Application requires a function
    bad : Type Type
          ^^^^^^^^^
  [1]

  $ printf 'a : Type 1\nb = Type\n' > names.ro
  $ rochambeau check names.ro
  names.ro:2:1: Expected definition of 'a', found 'b'
    b = Type
    ^
  [1]

  $ printf 'a : Type @\n' > token.ro
  $ rochambeau check token.ro
  token.ro:1:10: Unexpected character
    a : Type @
             ^
  [1]

  $ printf 'a : Type →' > syntax.ro
  $ rochambeau check syntax.ro
  syntax.ro:1:11: Syntax error
    a : Type →
              ^
  [1]

  $ rochambeau check missing.ro 2> file-error
  [1]
  $ grep -q missing.ro file-error
  $ rochambeau check
  Usage: rochambeau check filename.ro
  [2]
