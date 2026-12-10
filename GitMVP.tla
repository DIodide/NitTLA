----------------------------- MODULE GitMVP -----------------------------
EXTENDS Naturals

CONSTANTS
    MaxCommits,     \* e.g. 4 (keeps TLC finite)
    BranchNames,    \* e.g. {"main", "topic"}
    Initial         \* starting branch after `git init`, e.g. "main"

ASSUME MaxCommits \in Nat \ {0} /\ Initial \in BranchNames

CommitIds == 1..MaxCommits
NoCommit  == 0

VARIABLES
    nextId,     \* next unused commit ID; existing commits are 1..(nextId - 1)
    parents,    \* parents[c] : set of parent commit IDs of commit c ({} or {p})
    refs,       \* DOMAIN refs \subseteq BranchNames -> CommitIds
    head        \* currently checked-out branch name

vars    == <<nextId, parents, refs, head>>
Commits == 1..(nextId - 1)

\* --- Graph & Ref Helpers -------------------------------------------------
\* Commit ID that HEAD currently resolves to, or NoCommit if unborn.
HeadCommit == IF head \in DOMAIN refs THEN refs[head] ELSE NoCommit

SetRef(b, c) == [x \in DOMAIN refs \cup {b} |-> IF x = b THEN c ELSE refs[x]]

\* --- Actions -------------------------------------------------------------
Init ==
    /\ nextId  = 1
    /\ parents = [c \in CommitIds |-> {}]
    /\ refs    = [b \in {} |-> NoCommit]
    /\ head    = Initial

Commit ==
    /\ nextId <= MaxCommits
    /\ parents' = [parents EXCEPT ![nextId] =
                     IF HeadCommit = NoCommit THEN {} ELSE {HeadCommit}]
    /\ nextId'  = nextId + 1
    /\ refs'    = SetRef(head, nextId)
    /\ UNCHANGED head

Branch(b) ==
    /\ b \notin DOMAIN refs          \* GUARD
    /\ HeadCommit # NoCommit         \* GUARD
    /\ refs' = SetRef(b, HeadCommit)
    /\ UNCHANGED <<nextId, parents, head>>

Switch(b) ==
    /\ b \in DOMAIN refs             \* GUARD
    /\ head' = b
    /\ UNCHANGED <<nextId, parents, refs>>

Next == Commit \/ (\E b \in BranchNames : Branch(b) \/ Switch(b))
Spec == Init /\ [][Next]_vars

TypeOK ==
    /\ nextId \in 1..(MaxCommits + 1)
    /\ parents \in [CommitIds -> SUBSET CommitIds]
    /\ DOMAIN refs \subseteq BranchNames
    /\ \A b \in DOMAIN refs : refs[b] \in CommitIds
    /\ head \in BranchNames
=============================================================================