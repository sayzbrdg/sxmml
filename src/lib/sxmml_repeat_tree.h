/*
Copyright (c) 2024-2026 Seiji Ohashi <sayzbrdg@gmail.com>
All rights reserved.

Redistribution and use in source and binary forms, with or without
modification, are permitted provided that the following conditions
are met:

 1. Redistributions of source code must retain the above copyright
    notice, this list of conditions and the following disclaimer.
 2. Redistributions in binary form must reproduce the above copyright
    notice, this list of conditions and the following disclaimer in the
    documentation and/or other materials provided with the distribution.
 3. Neither the name of the authors nor the names of its contributors
    may be used to endorse or promote products derived from this
    software without specific prior written permission.

THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS
"AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT
LIMITED TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR
A PARTICULAR PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT
HOLDER OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL,
SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT LIMITED
TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE, DATA, OR
PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY THEORY OF
LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT (INCLUDING
NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE OF THIS
SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
*/

#ifndef SXMML_REPEAT_TREE_H
#define SXMML_REPEAT_TREE_H
#include <stddef.h>
#include <stdint.h>

typedef int (*RtSameFn)(void *, size_t, size_t);
typedef enum { RT_OK, RT_COST_RANGE, RT_SIZE_RANGE, RT_NOMEM } RtStatus;
typedef struct RtRun RtRun;
typedef struct { size_t count; uint64_t fee; } RtFee;
typedef struct {
    const RtFee *repeat_fees, *final_fees;
    size_t repeat_count, final_count, window;
    int allow_final;
} RtSettings;
typedef enum { RT_LITERAL, RT_CONCAT, RT_REPEAT, RT_FINAL } RtNodeKind;
typedef struct { RtNodeKind kind; size_t a, b, count; } RtNode;
typedef struct {
    uint64_t cost;
    const RtNode *nodes;
    size_t node_count, root;
} RtResult;

/* 取得した領域と結果は、run を解放するまで有効。 */
RtRun *rt_run_new(void);
void *rt_run_alloc(RtRun *, size_t);
void rt_run_free(RtRun *);
RtStatus rt_compress(RtRun *, const uint64_t *, size_t, const RtSettings *,
                     RtSameFn, void *, RtResult *);
#endif
