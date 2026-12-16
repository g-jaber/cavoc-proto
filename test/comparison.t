The synchronization of two OGS strategies (explore_cli -compare) plays the
two programs or modules against the same Opponent moves and stops at the
first Proponent moves that differ; with -debug it names them.

Two programs (test/compare/isc1.ml, isc2.ml): both answer 1 to the first
return, then a counter reveals the first one.

  $ printf 'no\n1\nno\n2\nno\n1\nno\n2\nno\nexit\n' | cavoc-explore_cli -debug -compare -program compare/isc1.ml compare/isc2.ml | grep -E '[OP]: |Cannot synchronize'
  P: c0!(f0)
  O: f0?(f0,c1)
  P: f0!((),c0)
  O: c0?(())
  P: c1!(1)
  O: f0?(f1,c2)
  P: f1!((),c1)
  O: c1?(())
  Cannot synchronize output moves c2!(2) and c2!(1)

Two modules sharing a signature. Aliasing between disclosed locations is
observable: returning a pair of distinct references and returning the same
reference twice are told apart by the store part of the first answer.

  $ printf 'no\n1\nno\nexit\n' | cavoc-explore_cli -debug -compare compare/aliasing_distinct.ml compare/aliasing_shared.ml compare/aliasing.mli | grep -E '[OP]: |Cannot synchronize'
  O: get?((),c0)
  Cannot synchronize output moves c0!((l0,l1)),[l0 ↪ 0; l1 ↪ 0] and c0!((l0,l0)),[l0 ↪ 0]

The number of allocations is not observable: allocating two references and
returning the second synchronizes with allocating one, whatever the
Opponent then writes.

  $ printf 'no\n1\nno\n2\nno\n3\nno\nexit\n' | cavoc-explore_cli -debug -compare compare/allocation_two.ml compare/allocation_one.ml compare/allocation.mli | grep -E '[OP]: |Cannot synchronize'
  O: get?((),c0)
  P: c0!(l0),[l0 ↪ 0]
  O: get?((),c1),[l0 ↪ 1]
  P: c1!(l1),[l0 ↪ 1; l1 ↪ 0]
  O: get?((),c2),[l0 ↪ 0; l1 ↪ 2]
  P: c2!(l2),[l0 ↪ 0; l1 ↪ 2; l2 ↪ 0]
