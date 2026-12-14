; Minimal Win64 equal-width 5-pointer musttail + mlf_runtime link/execution smoke.
; Five pointer arguments force the 5th argument onto the Win64 stack slot [rsp+32],
; exercising the exact equal-width musttail ABI contract guarded by 9c2b1f03.

declare ptr @mlf_integer(ptr)
declare ptr @mlf_constructor2(i32, ptr, ptr)
declare ptr @mlf_field(ptr, i64)
declare ptr @mlf_force(ptr)
declare void @mlf_require_runtime_v10_abi()
declare i32 @puts(ptr)

@str_42 = private unnamed_addr constant [3 x i8] c"42\00"
@str_99 = private unnamed_addr constant [3 x i8] c"99\00"
@str_ok = private unnamed_addr constant [41 x i8] c"Windows LLVM Win64 musttail smoke passed\00"

define private ptr @tail_ring_a(ptr %n_ptr, ptr %a1, ptr %a2, ptr %a3, ptr %a4) noinline {
entry:
  %n = ptrtoint ptr %n_ptr to i64
  %done = icmp eq i64 %n, 0
  br i1 %done, label %finish, label %step

step:
  %next_n = sub i64 %n, 1
  %next_ptr = inttoptr i64 %next_n to ptr
  %res = musttail call ptr @tail_ring_b(ptr %next_ptr, ptr %a2, ptr %a3, ptr %a4, ptr %a1)
  ret ptr %res

finish:
  ret ptr %a4
}

define private ptr @tail_ring_b(ptr %n_ptr, ptr %a1, ptr %a2, ptr %a3, ptr %a4) noinline {
entry:
  %n = ptrtoint ptr %n_ptr to i64
  %done = icmp eq i64 %n, 0
  br i1 %done, label %finish, label %step

step:
  %next_n = sub i64 %n, 1
  %next_ptr = inttoptr i64 %next_n to ptr
  %res = musttail call ptr @tail_ring_a(ptr %next_ptr, ptr %a2, ptr %a3, ptr %a4, ptr %a1)
  ret ptr %res

finish:
  ret ptr %a4
}

define i32 @main() {
entry:
  call void @mlf_require_runtime_v10_abi()
  %v42 = call ptr @mlf_integer(ptr @str_42)
  %v99 = call ptr @mlf_integer(ptr @str_99)
  %pair = call ptr @mlf_constructor2(i32 7, ptr %v42, ptr %v99)
  %f0 = call ptr @mlf_field(ptr %pair, i64 0)
  %f1 = call ptr @mlf_field(ptr %pair, i64 1)
  ; 200,000 mutual musttail iterations (divisible by 4 -> %a4 returns %f1 = 99)
  ; Overflows stack immediately if musttail does not reuse stack frame.
  %iters = inttoptr i64 200000 to ptr
  %out = call ptr @tail_ring_a(ptr %iters, ptr %f0, ptr %v42, ptr %pair, ptr %f1)
  %forced = call ptr @mlf_force(ptr %out)
  %ok = icmp eq ptr %forced, %v99
  br i1 %ok, label %pass, label %fail

pass:
  %ignored = call i32 @puts(ptr @str_ok)
  ret i32 0

fail:
  ret i32 90
}
