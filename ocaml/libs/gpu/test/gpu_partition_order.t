Plans in the orders that are run compile:

  $ cat >ordered.ml <<'EOF'
  > open Gpu.Gpu_partition_order
  > let after_a_reboot (empty : (unit, unit, vfs_disabled * undivided) plan) =
  >   steps (divide () (vf_enable empty))
  > let release (empty : (unit, unit, vfs_enabled * divided) plan) :
  >     (unit, unit) ordered =
  >   steps (undivide () empty)
  > EOF
  $ ocamlfind ocamlc -package xapi-gpu -c ordered.ml

A division before the VFs are enabled does not compile:

  $ sed 's/(vf_enable empty)/empty/' ordered.ml >early.ml
  $ ocamlfind ocamlc -package xapi-gpu -c early.ml 2>err
  [2]
  $ grep -c "These two variant types have no intersection" err
  1

Steps written by hand are not the steps of a plan:

  $ sed 's/steps (undivide () empty)/[Undivide ()]/' ordered.ml >by_hand.ml
  $ ocamlfind ocamlc -package xapi-gpu -c by_hand.ml 2>err
  [2]
  $ grep -c "but an expression was expected of type" err
  1

The VFs of a GPU that holds partitions cannot be enabled, since that would
destroy them:

  $ cat >holding.ml <<'EOF'
  > open Gpu.Gpu_partition_order
  > let vfs_on_a_holding_gpu (empty : (unit, unit, holding * divided) plan) =
  >   steps (vf_enable empty)
  > EOF
  $ ocamlfind ocamlc -package xapi-gpu -c holding.ml 2>err
  [2]
  $ grep -c "These two variant types have no intersection" err
  1

Nor can it be divided:

  $ cat >holding_divide.ml <<'EOF'
  > open Gpu.Gpu_partition_order
  > let divide_a_holding_gpu (empty : (unit, unit, holding * divided) plan) =
  >   steps (divide () empty)
  > EOF
  $ ocamlfind ocamlc -package xapi-gpu -c holding_divide.ml 2>err
  [2]
  $ grep -c "These two variant types have no intersection" err
  1

Its partitions can be destroyed:

  $ cat >holding_destroy.ml <<'EOF'
  > open Gpu.Gpu_partition_order
  > let destroy_on_a_holding_gpu (empty : (unit, unit, holding * divided) plan) =
  >   steps (destroy () empty)
  > EOF
  $ ocamlfind ocamlc -package xapi-gpu -c holding_destroy.ml
