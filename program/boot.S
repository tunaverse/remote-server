.section .rodata
.macro boot name file
.p2align 4
.globl \name\()_start
.globl \name\()_end
\name\()_start:
.incbin "\file"
\name\()_end:
.endm
boot petite petite.boot
boot scheme scheme.boot
boot server server.boot
.section .note.GNU-stack,"",@progbits
