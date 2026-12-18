---------------------------- MODULE GitRemote ----------------------------
EXTENDS Naturals, FiniteSets

CONSTANTS
    MaxCommits,     \* e.g. 4 (keeps TLC finite)
    BranchNames,    \* e.g. {"main", "topic"}
    Initial,        \* starting branch after `git init`, e.g. "main"
    Clients         \* e.g. {"alice", "bob"}

ASSUME MaxCommits \in Nat \ {0} /\ Initial \in BranchNames /\ Clients # {}

CommitIds == 1..MaxCommits
NoCommit  == 0

VARIABLES
    nextId,     \* next unused commit ID; existing commits are 1..(nextId - 1)
    parents,    \* parents[c] : set of parent commit IDs of commit c ({}, {p}, or {p1, p2})
    refs,       \* refs[u]    : DOMAIN refs[u] \subseteq BranchNames -> CommitIds
    head,       \* head[u]    : currently checked-out branch name for client u
    remoteRefs  \* DOMAIN remoteRefs \subseteq BranchNames -> CommitIds (bare server)

vars    == <<nextId, parents, refs, head, remoteRefs>>
Commits == 1..(nextId - 1)

\* --- Graph & Ref Helpers -------------------------------------------------
\* Commit ID that client u's HEAD currently resolves to, or NoCommit if unborn.
HeadCommit(u) == IF head[u] \in DOMAIN refs[u] THEN refs[u][head[u]] ELSE NoCommit

RemoteTip(b) == IF b \in DOMAIN remoteRefs THEN remoteRefs[b] ELSE NoCommit

SetRef(refsmap, b, c) == [x \in DOMAIN refsmap \cup {b} |-> IF x = b THEN c ELSE refsmap[x]]

\* Set of ancestors of commit c under parent map P.
RECURSIVE Ancestors(_, _)
Ancestors(prnts, cid) == {cid} \cup UNION {Ancestors(prnts, p) : p \in prnts[cid]}

\* --- Actions -------------------------------------------------------------
Init ==
    /\ nextId     = 1
    /\ parents    = [c \in CommitIds |-> {}]
    /\ refs       = [u \in Clients |-> [b \in {} |-> NoCommit]]
    /\ head       = [u \in Clients |-> Initial]
    /\ remoteRefs = [b \in {} |-> NoCommit]

Commit(u) ==
    /\ nextId <= MaxCommits
    /\ parents' = [parents EXCEPT ![nextId] =
                     IF HeadCommit(u) = NoCommit THEN {} ELSE {HeadCommit(u)}]
    /\ nextId'  = nextId + 1
    /\ refs'    = [refs EXCEPT ![u] = SetRef(refs[u], head[u], nextId)]
    /\ UNCHANGED <<head, remoteRefs>>

Branch(u, b) ==
    /\ b \notin DOMAIN refs[u]       \* GUARD
    /\ HeadCommit(u) # NoCommit      \* GUARD
    /\ refs' = [refs EXCEPT ![u] = SetRef(refs[u], b, HeadCommit(u))]
    /\ UNCHANGED <<nextId, parents, head, remoteRefs>>

Switch(u, b) ==
    /\ b \in DOMAIN refs[u]          \* GUARD
    /\ head' = [head EXCEPT ![u] = b]
    /\ UNCHANGED <<nextId, parents, refs, remoteRefs>>

MergeFastForward(u, b) ==
    /\ head[u] \in DOMAIN refs[u]                    \* GUARD: HEAD has a commit
    /\ b \in DOMAIN refs[u]                          \* GUARD: target branch exists
    /\ LET
          ours   == refs[u][head[u]]
          theirs == refs[u][b]
       IN /\ ours # theirs                           \* GUARD: not already identical
          /\ ours \in Ancestors(parents, theirs)     \* GUARD: target is strictly ahead
          /\ refs' = [refs EXCEPT ![u] = SetRef(refs[u], head[u], theirs)]
          /\ UNCHANGED <<nextId, parents, head, remoteRefs>>

MergeCommit(u, b) ==
    /\ nextId <= MaxCommits                          \* GUARD: commit budget remaining
    /\ head[u] \in DOMAIN refs[u]                    \* GUARD: HEAD has a commit
    /\ b \in DOMAIN refs[u]                          \* GUARD: target branch exists
    /\ LET
          ours   == refs[u][head[u]]
          theirs == refs[u][b]
       IN /\ ours \notin Ancestors(parents, theirs)  \* GUARD: branches diverged
          /\ theirs \notin Ancestors(parents, ours)
          /\ parents' = [parents EXCEPT ![nextId] = {ours, theirs}]
          /\ nextId'  = nextId + 1
          /\ refs'    = [refs EXCEPT ![u] = SetRef(refs[u], head[u], nextId)]
          /\ UNCHANGED <<head, remoteRefs>>

Merge(u, b) == MergeFastForward(u, b) \/ MergeCommit(u, b)

\* --- Remote Actions (Push & Pull) ----------------------------------------
Push(u, b) ==
    /\ b \in DOMAIN refs[u]                          \* GUARD: client has branch b
    /\ LET
          local  == refs[u][b]
          remote == RemoteTip(b)
       IN /\ remote # local                          \* GUARD: something new to push
          /\ (remote = NoCommit \/ remote \in Ancestors(parents, local))
          /\ remoteRefs' = SetRef(remoteRefs, b, local)
          /\ UNCHANGED <<nextId, parents, refs, head>>

PullFastForward(u) ==
    /\ head[u] \in DOMAIN remoteRefs                 \* GUARD: branch exists on server
    /\ LET
          b      == head[u]
          ours   == HeadCommit(u)
          theirs == remoteRefs[b]
       IN /\ ours # theirs                           \* GUARD: server has new commits
          /\ (ours = NoCommit \/ ours \in Ancestors(parents, theirs))
          /\ refs' = [refs EXCEPT ![u] = SetRef(refs[u], b, theirs)]
          /\ UNCHANGED <<nextId, parents, head, remoteRefs>>

PullMergeCommit(u) ==
    /\ nextId <= MaxCommits                          \* GUARD: commit budget remaining
    /\ head[u] \in DOMAIN refs[u]                    \* GUARD: local branch exists
    /\ head[u] \in DOMAIN remoteRefs                 \* GUARD: remote branch exists
    /\ LET
          b      == head[u]
          ours   == refs[u][b]
          theirs == remoteRefs[b]
       IN /\ ours \notin Ancestors(parents, theirs)  \* GUARD: diverged from server
          /\ theirs \notin Ancestors(parents, ours)
          /\ parents' = [parents EXCEPT ![nextId] = {ours, theirs}]
          /\ nextId'  = nextId + 1
          /\ refs'    = [refs EXCEPT ![u] = SetRef(refs[u], b, nextId)]
          /\ UNCHANGED <<head, remoteRefs>>

Pull(u) == PullFastForward(u) \/ PullMergeCommit(u)

Next ==
    \E u \in Clients :
        \/ Commit(u)
        \/ Pull(u)
        \/ \E b \in BranchNames :
             Branch(u, b) \/ Switch(u, b) \/ Merge(u, b) \/ Push(u, b)

Spec == Init /\ [][Next]_vars

\* --- Invariants & Temporal Properties ------------------------------------
TypeOK ==
    /\ nextId \in 1..(MaxCommits + 1)
    /\ parents \in [CommitIds -> SUBSET CommitIds]
    /\ DOMAIN refs = Clients
    /\ \A u \in Clients :
         /\ DOMAIN refs[u] \subseteq BranchNames
         /\ \A b \in DOMAIN refs[u] : refs[u][b] \in CommitIds
    /\ head \in [Clients -> BranchNames]
    /\ DOMAIN remoteRefs \subseteq BranchNames
    /\ \A b \in DOMAIN remoteRefs : remoteRefs[b] \in CommitIds

ParentsValid ==
    \A c \in Commits : \A p \in parents[c] : p \in Commits /\ p < c

AtMostTwoParents ==
    \A c \in Commits : Cardinality(parents[c]) <= 2

\* Every client's branches only move forward along the commit DAG
\* (committing, merging, and pulling never lose previously reachable history).
MonotonicBranches ==
    [][\A u \in Clients : \A b \in DOMAIN refs[u] :
         b \in DOMAIN refs'[u] /\ refs[u][b] \in Ancestors(parents', refs'[u][b])]_vars

\* Every server branch only moves forward along the commit DAG
\* (non-fast-forward pushes are rejected, so remote history is never lost).
MonotonicRemote ==
    [][\A b \in DOMAIN remoteRefs :
         b \in DOMAIN remoteRefs' /\ remoteRefs[b] \in Ancestors(parents', remoteRefs'[b])]_vars


MonotonicFailRemote ==
    [][\A b \in DOMAIN remoteRefs :
         b \in DOMAIN remoteRefs' /\ remoteRefs[b] \notin Ancestors(parents', remoteRefs'[b])]_vars
=============================================================================

