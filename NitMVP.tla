----------------------------- MODULE NitMVP -----------------------------
EXTENDS Naturals, FiniteSets

CONSTANTS
    MaxCommits,     \* e.g. 4 (keeps TLC finite)
    BranchNames,    \* e.g. {"main", "topic"}
    Initial         \* starting branch after `git init`, e.g. "main"

ASSUME MaxCommits \in Nat /\ Initial \in BranchNames

CommitIds == 1..MaxCommits
NoCommit  == 0

VARIABLES
    nextId,     \* next unused commit ID; existing commits are 1..(nextId - 1)
    parents,    \* parents[c] : set of parent commit IDs of commit c ({}, {p}, or {p1, p2})
    refs,       \* DOMAIN refs \subseteq BranchNames -> CommitIds
    head        \* currently checked-out branch name

vars    == <<nextId, parents, refs, head>>
Commits == 1..(nextId - 1)

\* --- Graph & Ref Helpers -------------------------------------------------
\* Commit ID that HEAD currently resolves to, or NoCommit if unborn.
HeadCommit == IF head \in DOMAIN refs THEN refs[head] ELSE NoCommit

SetRef(b, c) == [x \in DOMAIN refs \cup {b} |-> IF x = b THEN c ELSE refs[x]]

\* Set of ancestors of commit c under parent map P.
RECURSIVE Ancestors(_, _)
Ancestors(prnts, cid) == {cid} \cup UNION {Ancestors(prnts, p) : p \in prnts[cid]}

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

MergeFastForward(b) ==
    /\ head \in DOMAIN refs                          \* GUARD: HEAD has a commit
    /\ b \in DOMAIN refs                             \* GUARD: target branch exists
    /\ LET 
          ours   == refs[head]
          theirs == refs[b]
       IN /\ ours # theirs                           \* GUARD: not already identical
          /\ ours \in Ancestors(parents, theirs)     \* GUARD: target is strictly ahead
          /\ refs' = SetRef(head, theirs)
          /\ UNCHANGED <<nextId, parents, head>>

MergeCommit(b) ==
    /\ nextId <= MaxCommits                          \* GUARD: commit budget remaining
    /\ head \in DOMAIN refs                          \* GUARD: HEAD has a commit
    /\ b \in DOMAIN refs                             \* GUARD: target branch exists
    /\ LET 
          ours   == refs[head]
          theirs == refs[b]
       IN /\ ours \notin Ancestors(parents, theirs)  \* GUARD: branches diverged
          /\ theirs \notin Ancestors(parents, ours)
          /\ parents' = [parents EXCEPT ![nextId] = {ours, theirs}]
          /\ nextId'  = nextId + 1
          /\ refs'    = SetRef(head, nextId)
          /\ UNCHANGED head

Merge(b) == MergeFastForward(b) \/ MergeCommit(b)

Next ==
    \/ Commit
    \/ \E b \in BranchNames : Branch(b) \/ Switch(b) \/ Merge(b)

Spec == Init /\ [][Next]_vars

\* --- Invariants & Temporal Properties ------------------------------------
TypeOK ==
    /\ nextId \in 1..(MaxCommits + 1)
    /\ parents \in [CommitIds -> SUBSET CommitIds]
    /\ DOMAIN refs \subseteq BranchNames
    /\ \A b \in DOMAIN refs : refs[b] \in Commits
    /\ head \in BranchNames

ParentsValid ==
    \A c \in Commits : \A p \in parents[c] : p \in Commits /\ p < c

AtMostTwoParents ==
    \A c \in Commits : Cardinality(parents[c]) <= 2

\* Every commit is reachable from some branch.
NoOrphans ==
    \A c \in Commits : \E b \in DOMAIN refs : c \in Ancestors(parents, refs[b])

\* HEAD names an existing branch, unless nothing has been committed yet.
HeadValid ==
    \/ head \in DOMAIN refs
    \/ DOMAIN refs = {} /\ head = Initial

\* Every existing branch only moves forward along the commit DAG
\* (committing and merging never lose previously reachable history).
MonotonicBranches ==
    [][\A b \in DOMAIN refs :
         b \in DOMAIN refs' /\ refs[b] \in Ancestors(parents', refs'[b])]_vars

=============================================================================
