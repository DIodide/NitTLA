----------------------------- MODULE Witness -----------------------------
EXTENDS NitMVP, Target, Sequences

VARIABLE ids

WitnessInit == Init /\ ids = <<>>

WitnessNext ==
    /\ Next
    /\ IF nextId' = nextId THEN UNCHANGED ids
       ELSE \E i \in CommitIds \ {ids[c] : c \in Commits} :
           /\ TargetParents[i] = {ids[p] : p \in parents'[nextId]}
           /\ ids' = Append(ids, i)

NotReached ==
    ~( /\ nextId = MaxCommits + 1
       /\ head = TargetHead
       /\ DOMAIN refs = DOMAIN TargetRefs
       /\ \A b \in DOMAIN refs : ids[refs[b]] = TargetRefs[b] )
=============================================================================
