(dump-nanosail-ast)

(pretty-print-lists)

;(annotate-functions-with-ast)

;; Overloads are resolved by Sail's type checker, so the translation needs
;; none of them. The pragmas below define nothing: they mark file boundaries,
;; or are directives for Sail's other backends ($option -lem_extern_type,
;; $target_set, $c_reserved, $abstract on the extern sail_barrier).
(ignore
 (overloads)
 (pragmas include_start
          include_end
          file_start
          file_end
          sail_internal
          option
          target_set
          c_reserved
          abstract))

;; Types that no translated CHERIoT code uses.
(ignore
 (types
  ;; Sail's concurrency interface (lib/concurrency_interface):
  ;; only its own helpers (mem_read_request_is_exclusive, ...)
  ;; use these, and the roots below do not reach those. Access_kind
  ;; is a union over a type parameter, which muSail lacks.
  Access_variety
  Access_strength
  Explicit_access_kind
  Access_kind
  Mem_read_request
  Mem_write_request
  ;; Sail's lib/regfp.sail, for rmem's instruction analysis
  ;; (riscv_analysis.sail, not part of the model). read_kind,
  ;; write_kind and barrier_kind stay: memory accesses and
  ;; FENCE use them.
  regfp
  regfps
  niafp
  niafps
  diafp
  trans_kind
  cache_op_kind
  instruction_kind
  ;; Sv32 TLB entries: CHERIoT has no virtual memory
  ;; (docs/design.md).
  ;; TLB_Entry is a struct with Int parameters, which
  ;; Rocq rejects; the TLB functions become untranslated.
  TLB_Entry
  TLB32_Entry))

(ignore
 (functions
  "*_of_num"
  ;; Sail's generated conversions from enums to numbers, which the core does not need;
  ;; num_of_ExceptionType and num_of_ext_exc_type are written by the model itself and
  ;; called by exceptionType_to_bits (trap handling), so they are translated.
  "num_of_*"
  (except num_of_ExceptionType num_of_ext_exc_type)
  ;; Sail's undefined_<type>: after the rewrites, nothing that the roots below reach calls one.
  ;; If one were called, machine.v would call a function it does not define and Rocq would
  ;; reject it; such a call should then be excluded as unconstrained (design.md).
  "undefined_*"
  "regval_of_*"
  "*_of_regval"
  log2
  ;; zeros_implicit, ones, sail_zeros and sail_ones are translated: their width is an
  ;; implicit argument of their Fun constructor, and sail_zeros with a width not known at
  ;; compile time is a foreign call (bv.zero).
  sep
  slice_mask
  ;; Extern of lib/regfp.sail over the ignored type
  ;; cache_op_kind (see above); nothing calls it.
  __cache_maintenance))

;; Translate these polymorphic unions to muSail's ty.sum instead of to a
;; ty.union of their own. The first constructor becomes inl, the second inr,
;; so option('a) becomes ty.sum 'a ty.unit, i.e., ty.option 'a.
(union-as-sum
 (option Some None)
 (result Ok Err))

;; (ignore (types real option register_value bits regstate))

;; (ignore (values default_capability initial_regstate initial_Capability))

;; The CHERIoT core: what the fetch-decode-execute step, the decoders and the initialisation
;; reach, after the exclusions below (docs/usage.md, "Translating only what is reachable").
;; Every register is kept. The rest of the model (assembly printing, the encoders, the
;; accessors Sail generates for every bitfield, vector and virtual-memory code) is not translated.
(translate-reachable-from step fetch ext_decode encdec_backwards init_model)

;; Policy exclusions (docs/design.md): definitions that the core reaches but does not want.
;; Each is removed together with its uses (docs/usage.md, "Excluding definitions together
;; with their uses"), and what only it reaches is not translated either.

;; A call becomes the unit value.
(exclude
 (as-no-op
  ;; Printing and tracing.
  print
  print_bits
  print_instr
  print_mem
  print_platform
  print_reg
  print_string
  ;; Sv32: the TLB is a cache of page-table entries, and CHERIoT has no virtual
  ;; memory, so flushing it (SFENCE.VMA, reachable in M-mode) and initialising it
  ;; change nothing.
  flush_TLB
  init_vmem
  ;; PMP absent (sys_pmp_count = 0): init_pmp only resets pmpcfg_n, which is excluded.
  init_pmp))

;; A call becomes stm_fail: the call must be unreachable.
(exclude
 (as-failure
  ;; Sv32 address translation: translateAddr_priv calls these only when the effective
  ;; privilege is not Machine and satp's mode bit is 1. CHERIoT has no S-mode, so satp
  ;; is never written (CSR 0x180 needs haveSupMode(), and misa.S stays 0); the calls are
  ;; dead as long as satp's reset value has mode 0. Sail leaves that value undefined, so
  ;; a proof must assume it (or Katamaran's fail_rule_pre makes the failure vacuous).
  translate32
  translationException
  ;; PMP absent (sys_pmp_count = 0): pmp_mem_read/write skip pmpCheck when the count
  ;; is 0, and is_CSR_defined refuses the PMP CSRs (0x3A0-0x3EF) unless
  ;; sys_pmp_count() > idx, so readCSR/writeCSR never reach the PMP register accessors.
  pmpCheck
  pmpReadCfgReg
  pmpWriteCfgReg
  pmpReadAddrReg
  pmpWriteAddrReg))

;; A call becomes an unconstrained value of its type.
(exclude
 (as-unconstrained
  ;; The strings that printing and tracing print, and the flags that turn them on.
  ;; Their values do not matter once the printing is a no-op.
  bits_str
  concat_str
  dec_str
  hex_str
  RegStr
  accessType_to_str
  csr_name
  exceptionType_to_str
  print_insn
  privLevel_to_str
  size_mnemonic_forwards
  string_of_capex
  string_of_capreg_idx
  get_config_print_exception
  get_config_print_instr
  get_config_print_mem
  get_config_print_platform
  get_config_print_reg))

;; Left out of Reg: a read is an unconstrained value, a write a no-op.
(exclude
 (registers
  ;; The Sv32 TLB (its type, TLB32_Entry, is ignored above).
  tlb32
  ;; The PMP register arrays: no PMP entries (see sys_pmp_count below).
  pmpcfg_n
  pmpaddr_n))

;; A call becomes the given Sail expression: settings that CHERIoT fixes
;; (paths relative to the cheriot-sail checkout).
(exclude
 (as-value
  ;; PMP absent: a CHERIoT without PMP entries, a configuration the model allows
  ;; (init_pmp asserts 0, 16 or 64). Remove the PMP exclusions above to turn PMP back on.
  (sys_pmp_count "0")
  ;; Compressed (C) always on: "required ... and always enabled in misa" (archdoc/chap-cheri-riscv.tex:19).
  (sys_enable_rvc "true")
  ;; Misaligned accesses supported: CHERIoT's sail-riscv sets the default (sail-riscv/c_emulator/riscv_platform_impl.c:17).
  (plat_enable_misaligned_access "true")
  ;; F/D (and Zfinx, in the same files) absent: the build leaves out their instructions and registers (Makefile:41, 54-56).
  (sys_enable_fdext "false")
  (sys_enable_zfinx "false")
  ;; V absent: the build includes no vector instructions (Makefile:26-40, SAIL_DEFAULT_INST).
  (sys_enable_vext "false")))

(templates base.template.v machine.template.v)
