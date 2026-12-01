; flat assembler example: a tiny 32-bit program with macros and data

format binary as 'bin'
use32
org 0

INFO_SIZE = 16
VERSION   equ '1.2'
MSG_LEN   fix 12

macro stdcall proc, [arg] {
  common
    if ~ arg eq
  reverse
      pushd arg
  common
    end if
    call proc
}

macro emit_name name {
  db `name, 0
  label name#_end byte
}

struc POINT x, y {
  .x dd x
  .y dd y
}

macro load_reg reg, value {
  match =0, value \{ xor reg, reg \}
  match =1, value \{ xor reg, reg
                    inc reg \}
}

start:
        mov     eax, [esp + 4]          ; first argument
        lea     esi, [eax*4 + table]
        movzx   ecx, byte [esi]
        test    ecx, ecx
        jz      @f
@@:
        add     dword [counter], ecx
        loop    @b
@@:
        stdcall print, message, MSG_LEN
        load_reg edx, 0
        cmp     eax, 0x1F
        ja      .big
        shl     eax, 2
        jmp     .done
  .big:
        and     eax, not 7 shl 1
  .done:
        ret

print:
        push    ebp
        mov     ebp, esp
        mov     eax, [ebp + 8]
        pop     ebp
        ret     8

if defined DEBUG & DEBUG > 1
        display 'debug build', 13, 10
else if INFO_SIZE mod 4 = 0
        align 4
else
        err
end if

virtual at 0
  header POINT 1, 2
  load first dword from header.x
end virtual

repeat 4
  db % * 10h
end repeat

counter    dd ?
message    db 'It''s a "test"', 13, 10, 0
numbers    dw 0FFFFh, $7F, 1010_0101b, 17o, 1_000_000, 3.14
table      rb INFO_SIZE
           times 16 - ($ - $$) mod 16 db 0
           emit_name hello

irp name, alpha,beta,gamma {
  name#_offset dd name#_size
}

line_end   db 'continues', \
              ' here', 0
