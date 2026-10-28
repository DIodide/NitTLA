------------------------------ MODULE NitTLA ------------------------------
EXTENDS Naturals

\* A bounded counter: increment to Max, reset to zero, then repeat.
CONSTANT Max
ASSUME Max \in Nat /\ Max > 0

VARIABLE count
vars == <<count>>

Init == count = 0

Increment == /\ count < Max
             /\ count' = count + 1

Reset == /\ count = Max
         /\ count' = 0

Next == Increment \/ Reset

\* Weak fairness prevents the counter from stuttering forever.
Spec == Init /\ [][Next]_vars /\ WF_vars(Next)

TypeOK == count \in 0..Max
ReturnsToZero == []<>(count = 0)
=============================================================================
