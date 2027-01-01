    .intel_syntax noprefix
    .text
    .globl compute_related_x86_64
    .type compute_related_x86_64, @function

/*
 * void compute_related_x86_64(
 *     uint32_t num_posts,              // edi
 *     const uint32_t* post_tag_offsets,// rsi
 *     const char* const* tag_ptrs,     // rdx
 *     const uint32_t* tag_lens,        // rcx
 *     uint32_t* out_top5               // r8
 * );
 *
 * System V AMD64 ABI, baseline x86-64 + SSE2.
 * All timed work happens here:
 *   1. Intern UTF-8 tag strings via FNV-1a open-addressed hash table (2048 slots)
 *   2. Build contiguous uint32_t posting lists per unique tag
 *   3. For each post:
 *      - 8x unrolled accumulation into 64-byte-aligned uint8_t counts[]
 *      - SSE2 64-byte chunk max/compare scan + in-place zeroing + bsf extraction
 *      - Write top 5 post indices to out_top5[post_idx * 5 .. +4]
 */

    .equ HT_CAP,  2048
    .equ HT_MASK, 2047

/* Stack frame layout (relative to rsp, 16-byte aligned before calls):
 *   6 callee-saved pushes (48B) + 8B return address = 56B (8 mod 16).
 *   sub rsp, 216 => total 272B (0 mod 16).
 *
 *   [rsp +   0] : num_posts (uint64_t)
 *   [rsp +   8] : post_tag_offsets
 *   [rsp +  16] : tag_ptrs
 *   [rsp +  24] : tag_lens
 *   [rsp +  32] : out_top5
 *   [rsp +  40] : total_tags (uint64_t)
 *   [rsp +  48] : n_padded (uint64_t)
 *   [rsp +  56] : raw_alloc (for free())
 *   [rsp +  64] : counts (64B-aligned uint8_t[n_padded])
 *   [rsp +  72] : counts_end (counts + n_padded)
 *   [rsp +  80] : ht_keys_ptr (const char*[HT_CAP])
 *   [rsp +  88] : ht_keys_len (uint32_t[HT_CAP])
 *   [rsp +  96] : ht_tag_id   (uint32_t[HT_CAP])
 *   [rsp + 104] : tag_counts  (uint32_t[HT_CAP])
 *   [rsp + 112] : tag_begin   (uint32_t*[HT_CAP])
 *   [rsp + 120] : tag_end     (uint32_t*[HT_CAP])
 *   [rsp + 128] : post_tag_ids  (uint32_t[total_tags])
 *   [rsp + 136] : posting_lists (uint32_t[total_tags])
 *   [rsp + 144] : num_unique_tags (uint64_t)
 *   [rsp + 160] : top5[0] (highest: (uint64_t(count) << 32) | post_idx)
 *   [rsp + 168] : top5[1]
 *   [rsp + 176] : top5[2]
 *   [rsp + 184] : top5[3]
 *   [rsp + 192] : top5[4] (lowest / threshold)
 */

    .p2align 4
compute_related_x86_64:
    push    rbp
    push    rbx
    push    r12
    push    r13
    push    r14
    push    r15
    sub     rsp, 216

    test    edi, edi
    jz      .Ldone_early

    mov     eax, edi            # zero-extend num_posts
    mov     [rsp + 0], rax      # num_posts
    mov     [rsp + 8], rsi      # post_tag_offsets
    mov     [rsp + 16], rdx     # tag_ptrs
    mov     [rsp + 24], rcx     # tag_lens
    mov     [rsp + 32], r8      # out_top5

    # total_tags = post_tag_offsets[num_posts]
    mov     ecx, [rsi + rax * 4]
    mov     [rsp + 40], rcx     # total_tags

    # n_padded = (num_posts + 63) & ~63
    lea     rdx, [rax + 63]
    and     rdx, -64
    mov     [rsp + 48], rdx     # n_padded

    # Total workspace size:
    #   n_padded + HT_CAP * 36 + total_tags * 8 + 64
    mov     rax, rdx
    add     rax, HT_CAP * 36 + 64
    lea     rax, [rax + rcx * 8]

    mov     rdi, 1
    mov     rsi, rax
    call    calloc@PLT
    test    rax, rax
    jz      .Ldone_early

    mov     [rsp + 56], rax     # raw_alloc

    # Align counts to 64 bytes
    add     rax, 63
    and     rax, -64
    mov     [rsp + 64], rax     # counts

    mov     rdx, [rsp + 48]     # n_padded
    add     rax, rdx
    mov     [rsp + 72], rax     # counts_end

    # Carve out hash table & tag arrays
    mov     [rsp + 80], rax                 # ht_keys_ptr (HT_CAP * 8)
    add     rax, HT_CAP * 8
    mov     [rsp + 88], rax                 # ht_keys_len (HT_CAP * 4)
    add     rax, HT_CAP * 4
    mov     [rsp + 96], rax                 # ht_tag_id   (HT_CAP * 4)
    add     rax, HT_CAP * 4
    mov     [rsp + 104], rax                # tag_counts  (HT_CAP * 4)
    add     rax, HT_CAP * 4
    mov     [rsp + 112], rax                # tag_begin   (HT_CAP * 8)
    add     rax, HT_CAP * 8
    mov     [rsp + 120], rax                # tag_end     (HT_CAP * 8)
    add     rax, HT_CAP * 8
    mov     [rsp + 128], rax                # post_tag_ids (total_tags * 4)
    mov     rcx, [rsp + 40]                 # total_tags
    lea     rax, [rax + rcx * 4]
    mov     [rsp + 136], rax                # posting_lists (total_tags * 4)

    # =========================================================================
    # Phase 1a: Intern tag strings -> tag_id, accumulate tag_counts[id]
    # =========================================================================
    xor     r15d, r15d                      # r15 = num_unique_tags = 0
    mov     r12, [rsp + 40]                 # r12 = total_tags
    test    r12, r12
    jz      .Lphase1b_done

    xor     rbx, rbx                        # rbx = k = 0
    mov     r13, [rsp + 80]                 # r13 = ht_keys_ptr
    mov     r14, [rsp + 88]                 # r14 = ht_keys_len

    .p2align 4
.Lintern_loop:
    mov     rax, [rsp + 16]                 # tag_ptrs
    mov     rsi, [rax + rbx * 8]            # rsi = ptr
    mov     rax, [rsp + 24]                 # tag_lens
    mov     edx, [rax + rbx * 4]            # edx = len

    # 64-bit FNV-1a hash of ptr[0..len-1]
    movabs  rax, 0xcbf29ce484222325
    movabs  r11, 0x100000001b3
    xor     ecx, ecx                        # i = 0
    test    edx, edx
    jz      .Lhash_done
.Lhash_byte:
    movzx   r8d, byte ptr [rsi + rcx]
    xor     rax, r8
    imul    rax, r11
    inc     rcx
    cmp     rcx, rdx
    jb      .Lhash_byte
.Lhash_done:
    and     eax, HT_MASK                    # eax = slot

.Lprobe_loop:
    mov     rdi, [r13 + rax * 8]            # cand_ptr = ht_keys_ptr[slot]
    test    rdi, rdi
    jz      .Lprobe_insert

    # Check length
    cmp     [r14 + rax * 4], edx
    jne     .Lprobe_next

    # Byte-compare rdi[0..edx-1] with rsi[0..edx-1]
    xor     ecx, ecx
    test    edx, edx
    jz      .Lprobe_found
.Lcmp_loop:
    movzx   r8d, byte ptr [rdi + rcx]
    movzx   r9d, byte ptr [rsi + rcx]
    cmp     r8d, r9d
    jne     .Lprobe_next
    inc     rcx
    cmp     rcx, rdx
    jb      .Lcmp_loop

.Lprobe_found:
    mov     r8, [rsp + 96]                  # ht_tag_id
    mov     r9d, [r8 + rax * 4]             # r9d = tag_id
    jmp     .Lintern_record

.Lprobe_next:
    inc     eax
    and     eax, HT_MASK
    jmp     .Lprobe_loop

.Lprobe_insert:
    mov     [r13 + rax * 8], rsi            # ht_keys_ptr[slot] = ptr
    mov     [r14 + rax * 4], edx            # ht_keys_len[slot] = len
    mov     r8, [rsp + 96]                  # ht_tag_id
    mov     [r8 + rax * 4], r15d            # ht_tag_id[slot] = num_unique_tags
    mov     r9d, r15d                       # r9d = tag_id
    inc     r15d                            # num_unique_tags++

.Lintern_record:
    mov     r8, [rsp + 128]                 # post_tag_ids
    mov     [r8 + rbx * 4], r9d             # post_tag_ids[k] = tag_id
    mov     r8, [rsp + 104]                 # tag_counts
    inc     dword ptr [r8 + r9 * 4]         # tag_counts[tag_id]++

    inc     rbx
    cmp     rbx, r12
    jb      .Lintern_loop

    mov     [rsp + 144], r15                # save num_unique_tags

    # =========================================================================
    # Phase 1b: Prefix sums for tag_begin / tag_end, then fill posting_lists
    # =========================================================================
    mov     rax, [rsp + 136]                # cursor = posting_lists
    mov     rsi, [rsp + 104]                # tag_counts
    mov     rdi, [rsp + 112]                # tag_begin
    mov     rdx, [rsp + 120]                # tag_end
    xor     ecx, ecx                        # id = 0
.Lprefix_loop:
    mov     [rdi + rcx * 8], rax            # tag_begin[id] = cursor
    mov     [rdx + rcx * 8], rax            # tag_end[id]   = cursor
    mov     r8d, [rsi + rcx * 4]            # count = tag_counts[id]
    lea     rax, [rax + r8 * 4]             # cursor += count * 4
    inc     rcx
    cmp     rcx, r15
    jb      .Lprefix_loop

    # Fill posting_lists in post_idx order (0 .. num_posts - 1)
    mov     r12, [rsp + 0]                  # num_posts
    mov     rsi, [rsp + 8]                  # post_tag_offsets
    mov     rdi, [rsp + 128]                # post_tag_ids
    mov     rdx, [rsp + 120]                # tag_end
    xor     ebx, ebx                        # post_idx = 0
.Lfill_post_loop:
    mov     ecx, [rsi + rbx * 4]            # k = post_tag_offsets[post_idx]
    mov     r8d, [rsi + rbx * 4 + 4]        # k_end = post_tag_offsets[post_idx + 1]
    cmp     ecx, r8d
    jae     .Lfill_post_next
.Lfill_tag_loop:
    mov     r9d, [rdi + rcx * 4]            # id = post_tag_ids[k]
    mov     rax, [rdx + r9 * 8]             # p = tag_end[id]
    mov     [rax], ebx                      # *p = post_idx
    add     rax, 4
    mov     [rdx + r9 * 8], rax             # tag_end[id] = p + 4
    inc     rcx
    cmp     rcx, r8
    jb      .Lfill_tag_loop
.Lfill_post_next:
    inc     rbx
    cmp     rbx, r12
    jb      .Lfill_post_loop

.Lphase1b_done:

    # =========================================================================
    # Phase 2: For each post_idx = 0 .. num_posts - 1
    #   - Accumulate shared tag counts (8x unrolled)
    #   - SSE2 64-byte chunk scan + in-place zeroing + top-5 insertion
    #   - Write 5 post indices to out_top5
    # =========================================================================
    pxor    xmm6, xmm6                      # xmm6 = constant 0 (for zeroing)
    mov     rbx, [rsp + 64]                 # rbx = counts (64B-aligned)
    xor     r12d, r12d                      # r12 = post_idx = 0

    .p2align 4
.Lpost_loop:
    # -------------------------------------------------------------------------
    # Step 2a: Accumulate counts for all tags of post_idx
    # -------------------------------------------------------------------------
    mov     rax, [rsp + 8]                  # post_tag_offsets
    mov     r14d, [rax + r12 * 4]           # r14 = k_start
    mov     r15d, [rax + r12 * 4 + 4]       # r15 = k_end
    cmp     r14d, r15d
    jae     .Laccum_done

    mov     r11, [rsp + 128]                # post_tag_ids
    mov     rbp, [rsp + 112]                # tag_begin

    .p2align 4
.Laccum_tag_loop:
    mov     eax, [r11 + r14 * 4]            # tag_id
    mov     rsi, [rbp + rax * 8]            # rsi = begin
    mov     rcx, [rsp + 120]                # tag_end
    mov     rdx, [rcx + rax * 8]            # rdx = end

    lea     rcx, [rdx - 32]
    cmp     rsi, rcx
    ja      .Laccum_tail_check

    .p2align 4
.Laccum_loop8:
    mov     eax, [rsi]
    add     byte ptr [rbx + rax], 1
    mov     r8d, [rsi + 4]
    add     byte ptr [rbx + r8], 1
    mov     r9d, [rsi + 8]
    add     byte ptr [rbx + r9], 1
    mov     r10d, [rsi + 12]
    add     byte ptr [rbx + r10], 1
    mov     eax, [rsi + 16]
    add     byte ptr [rbx + rax], 1
    mov     r8d, [rsi + 20]
    add     byte ptr [rbx + r8], 1
    mov     r9d, [rsi + 24]
    add     byte ptr [rbx + r9], 1
    mov     r10d, [rsi + 28]
    add     byte ptr [rbx + r10], 1
    add     rsi, 32
    cmp     rsi, rcx
    jbe     .Laccum_loop8

.Laccum_tail_check:
    cmp     rsi, rdx
    jae     .Laccum_tag_next
.Laccum_tail:
    mov     eax, [rsi]
    add     byte ptr [rbx + rax], 1
    add     rsi, 4
    cmp     rsi, rdx
    jb      .Laccum_tail

.Laccum_tag_next:
    inc     r14
    cmp     r14, r15
    jb      .Laccum_tag_loop

.Laccum_done:
    # Exclude self
    mov     byte ptr [rbx + r12], 0

    # -------------------------------------------------------------------------
    # Step 2b: SSE2 64-byte chunked Top-5 scan + in-place zeroing
    # -------------------------------------------------------------------------
    mov     qword ptr [rsp + 160], 0
    mov     qword ptr [rsp + 168], 0
    mov     qword ptr [rsp + 176], 0
    mov     qword ptr [rsp + 184], 0
    mov     qword ptr [rsp + 192], 0

    xor     r13d, r13d                      # r13d = threshold = 0
    pxor    xmm7, xmm7                      # xmm7 = splat(threshold) = 0

    mov     rdi, rbx                        # rdi = chunk ptr = counts
    mov     rdx, [rsp + 72]                 # rdx = counts_end

    .p2align 4
.Lscan_loop:
    movdqa  xmm0, [rdi]
    movdqa  xmm1, [rdi + 16]
    movdqa  xmm2, [rdi + 32]
    movdqa  xmm3, [rdi + 48]

    pmaxub  xmm0, xmm1
    pmaxub  xmm2, xmm3
    pmaxub  xmm0, xmm2
    pcmpgtb xmm0, xmm7
    pmovmskb eax, xmm0
    test    eax, eax
    jnz     .Lchunk_hit

    # Fast path: zero chunk while hot in L1 and advance
    movdqa  [rdi],      xmm6
    movdqa  [rdi + 16], xmm6
    movdqa  [rdi + 32], xmm6
    movdqa  [rdi + 48], xmm6
    add     rdi, 64
    cmp     rdi, rdx
    jb      .Lscan_loop
    jmp     .Lscan_done

    .p2align 4
.Lchunk_hit:
    # At least one byte in [rdi .. rdi + 63] is > threshold.
    # Process 4 x 16-byte sub-lanes using pcmpgtb + pmovmskb + bsf.
    xor     r14d, r14d                      # lane offset = 0, 16, 32, 48
.Llane_loop:
    movdqa  xmm0, [rdi + r14]
    pcmpgtb xmm0, xmm7
    pmovmskb ecx, xmm0
    test    ecx, ecx
    jz      .Llane_next

.Lbit_loop:
    bsf     eax, ecx                        # byte index 0..15 within lane
    btr     ecx, eax
    lea     r10, [r14 + rax]                # offset 0..63 within chunk
    movzx   r8d, byte ptr [rdi + r10]       # r8d = count
    cmp     r8d, r13d                       # re-check against latest threshold
    jbe     .Lbit_next

    # Compute candidate post index = (rdi - counts) + r10
    mov     r9, rdi
    sub     r9, rbx
    add     r9, r10                         # r9 = post_idx

    # Pack entry = (uint64_t(count) << 32) | uint64_t(post_idx)
    mov     r11, r8
    shl     r11, 32
    or      r11, r9

    # Insert into sorted top5[0..4] (descending by count, highest at [rsp+160])
    mov     [rsp + 192], r11
    lea     rsi, [rsp + 192]                # ptr to current slot (starts at slot 4)
    lea     r15, [rsp + 160]                # ptr to slot 0
.Linsert_bubble:
    cmp     rsi, r15
    je      .Linsert_done
    mov     rax, [rsi - 8]                  # prev entry
    mov     r9, rax
    shr     r9, 32                          # prev count
    cmp     r9d, r8d
    jae     .Linsert_done
    mov     [rsi], rax
    mov     [rsi - 8], r11
    sub     rsi, 8
    jmp     .Linsert_bubble

.Linsert_done:
    # Update threshold = top5[4].count
    mov     rax, [rsp + 192]
    shr     rax, 32
    cmp     eax, r13d
    je      .Lbit_next
    mov     r13d, eax
    # Broadcast new threshold byte into xmm7
    movd    xmm7, eax
    punpcklbw xmm7, xmm7
    punpcklwd xmm7, xmm7
    pshufd  xmm7, xmm7, 0

.Lbit_next:
    test    ecx, ecx
    jnz     .Lbit_loop

.Llane_next:
    add     r14, 16
    cmp     r14, 64
    jb      .Llane_loop

    # Zero the chunk and continue scanning
    movdqa  [rdi],      xmm6
    movdqa  [rdi + 16], xmm6
    movdqa  [rdi + 32], xmm6
    movdqa  [rdi + 48], xmm6
    add     rdi, 64
    cmp     rdi, rdx
    jb      .Lscan_loop

.Lscan_done:
    # -------------------------------------------------------------------------
    # Step 2c: Store top 5 post indices into out_top5[post_idx * 5 .. +4]
    # -------------------------------------------------------------------------
    mov     rsi, [rsp + 32]                 # out_top5
    lea     rax, [r12 + r12 * 4]            # post_idx * 5
    lea     rsi, [rsi + rax * 4]            # &out_top5[post_idx * 5]

    mov     eax, [rsp + 160]                # top5[0].idx
    mov     [rsi], eax
    mov     eax, [rsp + 168]                # top5[1].idx
    mov     [rsi + 4], eax
    mov     eax, [rsp + 176]                # top5[2].idx
    mov     [rsi + 8], eax
    mov     eax, [rsp + 184]                # top5[3].idx
    mov     [rsi + 12], eax
    mov     eax, [rsp + 192]                # top5[4].idx
    mov     [rsi + 16], eax

    inc     r12
    cmp     r12, [rsp + 0]                  # num_posts
    jb      .Lpost_loop

    # Free workspace
    mov     rdi, [rsp + 56]
    call    free@PLT

.Ldone_early:
    add     rsp, 216
    pop     r15
    pop     r14
    pop     r13
    pop     r12
    pop     rbx
    pop     rbp
    ret

    .size compute_related_x86_64, .-compute_related_x86_64
    .section .note.GNU-stack,"",@progbits
