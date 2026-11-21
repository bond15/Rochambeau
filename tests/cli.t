  $ rochambeau check ../examples/basics.ro
  Checked 3 declarations.

  $ sed 's/(A , x)/(A , A)/' ../examples/basics.ro > bad.ro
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
