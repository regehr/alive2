; a PC-relative offset, as in a relative vtable, can't be modelled
; ERROR: unsupported relocation specifier expression emitted into section '.rodata'
define void @f() { ret void }
