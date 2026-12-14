.text
.globl test
.type test,@function
test:
vsetivli zero, 2, e16, m1, ta, ma
vle16.v v8, (a1)
vle16.v v9, (a2)
vredmax.vs v10, v8, v9
vmv.x.s t1, v10
sh t1, 0(a0)
vredmin.vs v10, v8, v9
vmv.x.s t1, v10
sh t1, 2(a0)
vredminu.vs v10, v8, v9
vmv.x.s t1, v10
sh t1, 4(a0)
ret
.Lfunc_end0:
.size test,.-test
