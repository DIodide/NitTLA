------------------------------ MODULE NitTLA ------------------------------
EXTENDS Naturals

\* A bounded counter: increment to Max, reset to zero, then repeat.

\* --- State ---------------------------------------------------------------
\* Constants parameterize the model; variables describe its changing state.
CONSTANT Max
ASSUME Max \in Nat /\ Max > 0

VARIABLE count
vars == <<count>>

\* --- Initial Conditions --------------------------------------------------
Init == count = 0

\* --- Transitions (actions) -----------------------------------------------
Increment == /\ count < Max
            /\ count' = count + 1

Reset == /\ count = Max
        /\ count' = 0

Next == Increment \/ Reset

\* --- Behavior specification ----------------------------------------------
\* Allowed behaviors: initial conditions, steps (including stuttering),
\* and fairness assumptions.
\* Weak fairness prevents the counter from stuttering forever.
Spec == Init /\ [][Next]_vars /\ WF_vars(Next)

\* --- Properties ----------------------------------------------------------
\* Invariant (safety): must hold in every reachable state.
TypeOK == count \in 0..Max

\* Temporal property (liveness): must return to zero infinitely often.
ReturnsToZero == []<>(count = 0)
=============================================================================
