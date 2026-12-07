+++
title = "GPU partitions in xe"
+++

Some GPUs can be divided into hardware partitions (NVIDIA calls them GPU
instances, the feature MIG). This page says what `xe` shows of a GPU's
division, how a script tells the states of a GPU apart, and what an operator
should do in each state.

Everything here is read from the pool database. No `xe` read talks to the
GPU: the host records what it read each time it reads a GPU, for example when
the GPU's partitions are changed or on `xe pgpu-scan`. A value can therefore
be older than the GPU.

## What xe shows

On a pGPU (`xe pgpu-list`, `xe pgpu-param-list`, `xe pgpu-param-get`):

| Field | Meaning |
|---|---|
| `partition-mode` | Whether and how the GPU is divided. One token, from the list below |
| `partitions` | The GPU's partition records, as partition uuids, in every `state`: a partition being made or removed is listed too |
| `supported-partition-profiles` | The partition profiles the GPU can be divided into when it holds no partition |
| `remaining-partition-profiles` | The profiles that still fit in what is left of the GPU |
| `partition-mode-intent` | What an administrator asked for (the only field here that can be set) |

On a partition (`xe gpu-partition-list`, `xe gpu-partition-param-list`):

| Field | Meaning |
|---|---|
| `uuid` | The partition's durable name |
| `pgpu-uuid` | The GPU it is a partition of |
| `profile` | The profile, exactly as the vendor's tool prints it, for example `MIG 1g.24gb+gfx` |
| `vendor-slot-id` | The vendor's id of the partition: `nvidia-smi mig -lgi` shows it as "Instance ID" |
| `profile-id` | The vendor's id of the profile: `nvidia-smi mig -lgi` shows it as "Profile ID". `-1` if not known |
| `state` | `present` when the GPU's last read showed it, `pending` when it is to be made or the last read did not show it, `destroying` while it is being removed |
| `managed-by` | Who manages the partition |
| `resident-VGPUs`, `scheduled-VGPUs` | The vGPUs running on it, or booked on it |

A vGPU shows `resident-on-partition` and
`scheduled-to-be-resident-on-partition`.

Sets print their members separated by `; `. Sets of objects print uuids, never
names, so that a script can follow them with a second `xe` call. None of these
fields can be changed with `param-set`, `param-add`, `param-remove` or
`param-clear`.

`vendor-slot-id` is not a durable name. Dividing the GPU again renumbers its
partitions, and a host reboot removes them. Use the uuid to name a partition,
and use `vendor-slot-id` only to match a partition against the vendor's tool,
now.

## The four states, and what to do

A script reads `partition-mode` and whether `partitions` is empty. Nothing
else is needed, and no free text is parsed:

| State | `partition-mode` | `partitions` | What to do |
|---|---|---|---|
| Partitioned | `enabled` | not empty | Nothing. Partitions in `state` `pending` or `destroying` are not (or no longer) on the GPU: list those that are with `xe gpu-partition-list pgpu-uuid=<pgpu> state=present`. To match a partition with `nvidia-smi mig -lgi`, compare `vendor-slot-id` with "Instance ID" and `profile-id` with "Profile ID" |
| Enabled, none made | `enabled` | empty | Make partitions with `xe gpu-partition-create pgpu-uuid=<pgpu> profile="MIG 1g.24gb"`, choosing a profile from `remaining-partition-profiles`. Profile names hold spaces: quote them, and split that set on `; ` only |
| Could not be read | `unknown` or `possibly_enabled` | as last read | See below. **"Could not be read" does not mean that the partitions are gone** |
| Cannot be partitioned | `not_supported` | empty | Nothing: this GPU has no partitions. Use whole-GPU vGPU types or passthrough |

The other tokens are states of their own:

| `partition-mode` | Meaning | What to do |
|---|---|---|
| `disabled` | The GPU can be divided, but is not | Ask for partitioning with `partition-mode-intent` on the GPU or its GPU group |
| `enable_on_reboot` | Division is requested, and takes effect when the host reboots | Reboot the host when convenient |
| `disable_on_reboot` | A return to an undivided GPU is requested, and takes effect when the host reboots | Reboot the host when convenient |
| `not_checked` | By design, the host does not read this GPU: it does not manage partitions of this kind of GPU, or the GPU is not bound to its vendor's driver, for example while it is passed through to a VM. A host's on-board display adapter reads this way | Nothing |
| `not_in_use` | GPU partitioning is not in use on this GPU's host, or the GPU has not been read since it was added or since the host booted. In a pool being upgraded, the GPUs of a host whose XenServer is older than the feature read this way | Check the host's `gpu-partitioning-status` and `gpu-partitioning-reason`. After a boot, wait for the host to read its GPUs |

A script must treat a token it does not know as "could not be read", never as
"no partitions".

An empty `remaining-partition-profiles` reads the same with partitioning off
and on a full GPU: `partition-mode` (`disabled` or `enabled`) tells them apart.

### When a GPU could not be read

`unknown` means that the host's last attempt to read the GPU failed.
`possibly_enabled` means that the GPU was divided, or was being divided, and
has not been read as undivided since: a read failed, a change to its division
did not finish, or the host booted and has not read it yet. It may still be
divided.

The partitions listed are the ones the last good read found. They are kept
because a failed read says nothing about the partitions, and the VMs on them
may still be running. **One exception: GPU partitions do not survive a host
reboot.** If the host rebooted since the last good read, the partitions listed
no longer exist on the GPU.

What to do:

1. After a host boot, wait a little: the host reads its GPUs once it has
   started.
2. Check the host's `gpu-partitioning-status` and `gpu-partitioning-reason`.
   A reason that concerns the host (a missing helper or driver, for example)
   makes every GPU of that host unreadable.
3. Have the GPU read again: `xe pgpu-scan host-uuid=<host> uuid=<pgpu>`, then
   look at `partition-mode` again. The host's log names the reason of a failed
   read. **This scan also applies the GPU's stored partitioning setting**
   (`partition-mode-intent`), which can change the GPU's division; with
   `with-gpu-partitioning=no` it applies nothing, but does not read the GPU's
   division either.

### A limit of the states shown

A read that gets the GPU's mode but not its partitions records the mode and
keeps the partitions of the last good read. Such a GPU prints exactly as a GPU
read in full: `enabled`, with its old partitions. `xe` cannot show this case
yet.

## From a GPU to its partitions

`partitions` holds uuids. A second call shows each partition:

```sh
for p in $(xe pgpu-param-get uuid=<pgpu-uuid> param-name=partitions | sed 's/; / /g'); do
  xe gpu-partition-param-list uuid=$p
done
```

or, in one call, every partition of a GPU:

```sh
xe gpu-partition-list pgpu-uuid=<pgpu-uuid> params=uuid,profile,vendor-slot-id,profile-id,state
```

A vGPU's partition is followed the same way, from its
`resident-on-partition`.
