# Recovery after losing a computer

A user opens a backup of a lost installation on another computer and continues with it. This page
describes the protocol; `Perspectives.Sync.Recovery` and `Perspectives.Persistence.RecoveryStore`
implement it. [Delta ordering](delta-ordering.md) explains versions, causal clocks and history.

Below, *U* is the user, *A* the lost installation, *B* the restored copy and *P* any peer.

## Why a restored copy cannot simply go on

After the backup, A changed resources and told peers. B does not know those changes. It would give the
same version numbers to other changes, and peers would then see two different changes as one version.
B also does not know what A received after the backup.

If all peers return what they exchanged with U, B has every version that anyone else has seen. A version
that only A knew cannot collide with anything. So B can go on when all peers have answered.

## The decision

U signs a **decision**: `{ id, user, successor, retired, backupMade, decidedAt }`. `successor` is a new
installation nonce, which B uses from then on in its causal stamps. `retired` has the nonces that it
replaces: that of A, everything B knows to be retired, and any competing successor that U rejects.

An installation is retired if any known decision retires it. Decisions are only added, so the order in
which they arrive does not matter.

## Steps

1. B gets access `recovering`: it saves its work, but refuses changes of the user, shares nothing and
   carries out no automatic actions.
2. B makes the decision and takes a **queue of its own** at the broker, so that A cannot take its
   messages. During recovery it also empties the old queue.
3. B sends what was still in its outbox. Peers may already have it; that does no harm.
4. B sends every peer a **request** with the decision. Peers are the users to whom A ever queued data
   (PeerDeliveryStore), except those who have been cancelled.
5. P records the decision. From that moment it refuses transactions of retired installations. Then it
   answers with pages of its **inventory**: the ids of all records in its DeltaStore whose author is U,
   or that U was entitled to receive (as for history requests).
6. B asks for the records that it does not have, and P returns them in the order in which they can be
   executed. B executes them without automatic actions, because A has already carried those out.
7. When P has nothing more, B marks it as answered. When all peers have answered, B becomes writable.

P records the decision *before* it makes its inventory. So everything it ever accepted from A is in the
inventory, and nothing of A is accepted afterwards.

Every request has a number and names the decision, and so does its answer. Answers reach all queues of U,
so without that a second copy could take them for its own. B saves its progress per peer, so all of
this can be interrupted. B then repeats its last request.

Ordinary messages that arrive meanwhile are stored as pending transactions and executed, with their
automatic actions, when B is writable. A had not handled them.

A signature under a message or a decision is checked with the key that the receiver already has of U. An
author in a public scheme is refused, because it would bring a key of its own.

## Peers that do not answer

U can go on without them. What U shares with such a peer then stays locked: `incrementResourceVersion`
refuses a new version of any resource of a role about which that peer was ever sent something. The lock
disappears when the peer has answered. So no version is used twice in this case either.

The same lock holds for a resource of which a peer has a later version *made by U* that B cannot execute,
for example because it needs a newer runtime. B keeps such a change as a pending transaction and tries
it again at every start.

A change that is refused can be part of something larger, such as an action. What had been done before
the refusal stays and is shared as usual. An automatic action that meets a lock fails as well.

Not covered: a resource that A shared with someone for the first time after the backup, if nobody else
who answers knows it. The same goes for contacts that A made after the backup; B does not know them.

## The old installation comes back

- P refuses its transactions if U has really signed them, keeps them in quarantine, and sends them to U with the decision.
- B keeps them as well and shows them to U. They are not applied.
- What P has already received is not refused again: it can come from the outbox in a backup.
- A sees from the decision that it has been replaced. It gets access `superseded`: it can be consulted,
  but not changed. Nothing in it is removed.

Transactions name the installation that sent them. An older runtime does not do that; then a new delta
of U with a retired nonce in its causal stamp shows where it comes from.

## Competing decisions

U can open the same backup on two computers. Two decisions compete if both retire the same nonce and
neither successor is retired. B does not become writable as long as its decision competes. A peer keeps serving the first one it knows, tells the second one about it
and shows both to all installations of U. Neither side loses anything: the second copy stays locked until
U chooses. Choosing makes a new decision that also retires the other one, which then becomes
`superseded`. If U chooses on both computers at once, both are superseded, and U can choose again.

## What cannot come back

Changes that A never shared, and changes that a peer had received but could not apply because an earlier version
was missing everywhere. B shows the second kind. It cannot know the first kind; it tells U since when
unshared changes are missing.

Another installation of U can know changes as well, but is not asked. Contexts that come back are not
always in U's own overviews, so B lists them. The old queue stays at the broker.
