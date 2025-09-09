        .text           # instructions follow
        .globl main     # make main visible for ld
main:
        pushq %rbp
        movq %rsp, %rbp
        movq $message, %rdi # argument of puts
        call puts
        movq $0, %rax # return code 0
        popq %rbp
        ret
        .data           # data follow
message:
        .string "hello, world" # 0-terminated string
