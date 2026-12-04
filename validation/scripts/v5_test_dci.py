"""Unit test of v5_dci.dci() on hand-solvable toy networks (Cote et al. 2009 definitions:
each barrier crossing contributes p_u * p_d; here p_u = p_d = p, so q = p*p per barrier)."""
import io, contextlib
with contextlib.redirect_stdout(io.StringIO()):
    import v5_dci as v
# toy 1: chain A -| B -| C (outlet C), lengths 1, 1, 2
seg = {"A": 1.0, "B": 1.0, "C": 2.0}; bars = [("A", "B", "d1"), ("B", "C", "d2")]
w = {"A": .25, "B": .25, "C": .5}
for p in (0.0, 0.5, 1.0):
    q = p * p
    c = {("A","A"):1,("B","B"):1,("C","C"):1,("A","B"):q,("B","C"):q,("A","C"):q*q}
    c.update({(b,a):x for (a,b),x in list(c.items())})
    exp_p = 100*sum(c[(i,j)]*w[i]*w[j] for i in w for j in w)
    exp_d = 100*sum(c[(i,"C")]*w[i] for i in w)
    got_p, got_d, _ = v.dci(seg, list(seg), bars, "C", p)
    assert abs(got_p-exp_p) < 1e-9 and abs(got_d-exp_d) < 1e-9, (p, got_p, exp_p, got_d, exp_d)
    print(f"toy chain p={p}: DCI_p {got_p:.4f} (expected {exp_p:.4f}), DCI_d {got_d:.4f} (expected {exp_d:.4f})")
# toy 2: Y-shaped: A -| C, B -| C (outlet C), lengths 2, 1, 1
seg = {"A": 2.0, "B": 1.0, "C": 1.0}; bars = [("A", "C", "d1"), ("B", "C", "d2")]
for p in (0.0, 0.3):
    w = {"A": .5, "B": .25, "C": .25}
    q = p * p
    c = {("A","A"):1,("B","B"):1,("C","C"):1,("A","C"):q,("B","C"):q,("A","B"):q*q}
    c.update({(b,a):x for (a,b),x in list(c.items())})
    exp_p = 100*sum(c[(i,j)]*w[i]*w[j] for i in w for j in w); exp_d = 100*sum(c[(i,"C")]*w[i] for i in w)
    got_p, got_d, _ = v.dci(seg, list(seg), bars, "C", p)
    assert abs(got_p-exp_p) < 1e-9 and abs(got_d-exp_d) < 1e-9
    print(f"toy Y p={p}: DCI_p {got_p:.4f} (expected {exp_p:.4f}), DCI_d {got_d:.4f} (expected {exp_d:.4f})")
print("ALL DCI UNIT TESTS PASSED")
