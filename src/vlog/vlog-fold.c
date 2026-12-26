//
//  Copyright (C) 2026 Nick Gasson
//
//  This program is free software: you can redistribute it and/or modify
//  it under the terms of the GNU General Public License as published by
//  the Free Software Foundation, either version 3 of the License, or
//  (at your option) any later version.
//
//  This program is distributed in the hope that it will be useful,
//  but WITHOUT ANY WARRANTY; without even the implied warranty of
//  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
//  GNU General Public License for more details.
//
//  You should have received a copy of the GNU General Public License
//  along with this program.  If not, see <http://www.gnu.org/licenses/>.
//

#include "util.h"
#include "diag.h"
#include "hash.h"
#include "ident.h"
#include "jit/jit.h"
#include "mir/mir-node.h"
#include "mir/mir-unit.h"
#include "printf.h"
#include "vlog/vlog-node.h"
#include "vlog/vlog-number.h"
#include "vlog/vlog-phase.h"
#include "vlog/vlog-util.h"

#include <assert.h>
#include <inttypes.h>
#include <stdlib.h>
#include <string.h>

typedef struct {
   mir_context_t *mir;
   jit_t         *jit;
   vlog_node_t    func;
   vlog_node_t    nonconst;
   hset_t        *funcdeps;
   unsigned       later;
   const char    *scope;
   bool           retry;
} fold_ctx_t;

typedef enum {
   FOLD_CONST,
   FOLD_POSSIBLE,
   FOLD_LATER,
   FOLD_NON_CONST,
} fold_state_t;

static bool format_message(text_buf_t *tb, vlog_node_t call, int first,
                           fold_ctx_t *ctx);

static fold_state_t get_fold_state(vlog_node_t v, fold_ctx_t *ctx)
{
   switch (vlog_kind(v)) {
   case V_REAL:
   case V_STRING:
   case V_NUMBER:
      return FOLD_CONST;
   case V_REF:
      {
         vlog_node_t d = vlog_ref(v);
         switch (vlog_kind(d)) {
         case V_LOCALPARAM:
            return get_fold_state(vlog_value(d), ctx);
         case V_PARAM_DECL:
         case V_GENVAR_DECL:
            ctx->later++;
            return FOLD_LATER;
         case V_ENUM_NAME:
            return FOLD_CONST;
         default:
            ctx->nonconst = d;
            return FOLD_NON_CONST;
         }
      }
   case V_BIT_SELECT:
      {
         fold_state_t state = get_fold_state(vlog_value(v), ctx);

         const int nparams = vlog_params(v);
         for (int i = 0; i < nparams; i++)
            state = MAX(state, get_fold_state(vlog_param(v, i), ctx));

         return state == FOLD_CONST ? FOLD_POSSIBLE : state;
      }
   case V_PART_SELECT:
      {
         fold_state_t value = get_fold_state(vlog_value(v), ctx);
         fold_state_t left = get_fold_state(vlog_left(v), ctx);
         fold_state_t right = get_fold_state(vlog_right(v), ctx);
         fold_state_t state = MAX(value, MAX(left, right));
         return state == FOLD_CONST ? FOLD_POSSIBLE : state;
      }
   case V_BINARY:
      {
         fold_state_t left = get_fold_state(vlog_left(v), ctx);
         fold_state_t right = get_fold_state(vlog_right(v), ctx);
         fold_state_t state = MAX(left, right);
         return state == FOLD_CONST ? FOLD_POSSIBLE : state;
      }
   case V_UNARY:
   case V_MIN_TYP_MAX:
      {
         fold_state_t state = get_fold_state(vlog_value(v), ctx);
         return state == FOLD_CONST ? FOLD_POSSIBLE : state;
      }
   case V_USER_FCALL:
      {
         vlog_node_t d = vlog_ref(v);
         const vlog_flags_t flags = vlog_flags(d);
         if (!(flags & VLOG_F_CONST)) {
            ctx->nonconst = d;
            return FOLD_NON_CONST;
         }
         else if (!(flags & VLOG_F_FOLDED)) {
            hset_insert(ctx->funcdeps, d);
            ctx->later++;
            return FOLD_LATER;
         }

         fold_state_t state = FOLD_CONST;
         const int nparams = vlog_params(v);
         for (int i = 0; i < nparams; i++)
            state = MAX(state, get_fold_state(vlog_param(v, i), ctx));

         return state == FOLD_CONST ? FOLD_POSSIBLE : state;
      }
   case V_SYS_FCALL:
      {
         // See 1800-2023 section 11.2.1 for list of constant system functions
         switch (vlog_subkind(v)) {
         case V_SYSTF_CLOG2:
         case V_SYSTF_SIGNED:
         case V_SYSTF_UNSIGNED:
         case V_SYSTF_RTOI:
         case V_SYSTF_SQRT:
         case V_SYSTF_CEIL:
         case V_SYSTF_FLOOR:
            break;
         default:
            ctx->nonconst = v;
            return FOLD_NON_CONST;
         }

         fold_state_t state = FOLD_CONST;
         const int nparams = vlog_params(v);
         for (int i = 0; i < nparams; i++)
            state = MAX(state, get_fold_state(vlog_param(v, i), ctx));

         return state == FOLD_CONST ? FOLD_POSSIBLE : state;
      }
   case V_COND_EXPR:
      {
         fold_state_t value = get_fold_state(vlog_value(v), ctx);
         fold_state_t left = get_fold_state(vlog_left(v), ctx);
         fold_state_t right = get_fold_state(vlog_right(v), ctx);
         fold_state_t state = MAX(value, MAX(left, right));
         return state == FOLD_CONST ? FOLD_POSSIBLE : state;
      }
   case V_CONCAT:
      {
         fold_state_t state = FOLD_CONST;
         const int nparams = vlog_params(v);
         for (int i = 0; i < nparams; i++)
            state = MAX(state, get_fold_state(vlog_param(v, i), ctx));

         if (vlog_has_value(v))
            state = MAX(state, get_fold_state(vlog_value(v), ctx));

         return state == FOLD_CONST ? FOLD_POSSIBLE : state;
      }
   default:
      ctx->nonconst = NULL;
      return FOLD_NON_CONST;
   }
}

static void *fold_make_node_cb(jit_scalar_t *result, void *arg)
{
   mir_unit_t *mu = arg;

   mir_type_t type = mir_get_result(mu);

   switch (mir_get_class(mu, type)) {
   case MIR_TYPE_VEC2:
   case MIR_TYPE_VEC4:
      {
         const int size = mir_get_size(mu, type);
         const bool issigned = mir_get_signed(mu, type);

         const jit_scalar_t zero = { .integer = 0 };
         const bool is_vec2 = mir_get_class(mu, type) == MIR_TYPE_VEC2;

         number_t n = number_from_jit(size, issigned, result[0],
                                      is_vec2 ? zero : result[1]);

         vlog_node_t v = vlog_new(V_NUMBER);
         vlog_set_number(v, n);
         return v;
      }
   case MIR_TYPE_REAL:
      {
         vlog_node_t v = vlog_new(V_REAL);
         vlog_set_dval(v, result[0].real);
         return v;
      }
   default:
      return NULL;  // TODO
   }
}

static vlog_node_t fold_call_thunk(vlog_node_t v, fold_ctx_t *ctx)
{
   mir_unit_t *mu = vlog_lower_thunk(ctx->mir, NULL, v);

   vlog_node_t result = jit_call_thunk2(ctx->jit, mu, NULL,
                                        fold_make_node_cb, mu);

   mir_unit_free(mu);
   return result;
}

static void fold_report_non_const(vlog_node_t v, fold_ctx_t *ctx)
{
   if (ctx->nonconst == NULL)
      error_at(vlog_loc(v), "expression is not a constant");
   else {
      diag_t *d = diag_new(DIAG_ERROR, vlog_loc(v));
      diag_printf(d, "cannot ");
      switch (vlog_kind(ctx->nonconst)) {
      case V_FUNC_DECL:
         diag_printf(d, "call non-constant user function");
         break;
      case V_SYS_FCALL:
         diag_printf(d, "call system function");
         break;
      case V_VAR_DECL:
         diag_printf(d, "reference variable");
         break;
      case V_NET_DECL:
         diag_printf(d, "reference net");
         break;
      default:
         diag_printf(d, "reference");
         break;
      }
      diag_printf(d, " %pQ in constant expression",
                  vlog_ident(ctx->nonconst));

      if (vlog_kind(ctx->nonconst) != V_SYS_FCALL)
         diag_hint(d, vlog_loc(ctx->nonconst), "%pQ declared here",
                   vlog_ident(ctx->nonconst));

      diag_emit(d);
   }
}

static vlog_node_t fold_const_expr(vlog_node_t v, fold_ctx_t *ctx)
{
   switch (get_fold_state(v, ctx)) {
   case FOLD_CONST:
      return v;
   case FOLD_POSSIBLE:
      return fold_call_thunk(v, ctx);
   case FOLD_LATER:
      return NULL;
   case FOLD_NON_CONST:
      fold_report_non_const(v, ctx);
      return NULL;
   default:
      should_not_reach_here();
   }
}

static vlog_node_t fold_localparam(vlog_node_t v, fold_ctx_t *ctx)
{
   vlog_node_t value = vlog_value(v);
   switch (get_fold_state(value, ctx)) {
   case FOLD_CONST:
      break;
   case FOLD_POSSIBLE:
      {
         vlog_node_t result = fold_call_thunk(v, ctx);
         if (result == NULL)
            return v;

         vlog_set_value(v, (value = result));
      }
      break;
   case FOLD_LATER:
      return v;
   case FOLD_NON_CONST:
      fold_report_non_const(v, ctx);
      return v;
   }

   vlog_node_t vtype = vlog_type(v);
   if (!is_implicit_data_type(vtype) || vlog_ranges(vtype) > 0)
      return v;

   vlog_node_t dt = vlog_new(V_DATA_TYPE);
   vlog_set_loc(dt, vlog_loc(v));

   int width = 32;
   bool issigned = true;
   const vlog_kind_t kind = vlog_kind(value);
   if (kind == V_REAL)
      vlog_set_subkind(dt, DT_REAL);
   else {
      width = vlog_width(value);
      issigned = vlog_is_signed(value);

      if (width == 32 && issigned) {
         vlog_set_subkind(dt, DT_INTEGER);
         vlog_set_flags(dt, VLOG_F_SIGNED);
      }
      else {
         vlog_set_subkind(dt, DT_LOGIC);
         if (issigned)
            vlog_set_flags(dt, VLOG_F_SIGNED);
      }
   }

   if (width != 1) {
      vlog_node_t left = vlog_new(V_NUMBER);
      vlog_set_number(left, number_from_int(width - 1));

      vlog_node_t right = vlog_new(V_NUMBER);
      vlog_set_number(right, number_from_int(0));

      vlog_node_t r = vlog_new(V_DIMENSION);
      vlog_set_subkind(r, V_DIM_PACKED);
      vlog_set_left(r, left);
      vlog_set_right(r, right);

      vlog_add_range(dt, r);
   }

   vlog_set_type(v, dt);
   return v;
}

static vlog_node_t fold_dimension(vlog_node_t v, fold_ctx_t *ctx)
{
   if (vlog_subkind(v) == V_DIM_UNSIZED)
      return v;

   vlog_node_t left = fold_const_expr(vlog_left(v), ctx);
   if (left != NULL)
      vlog_set_left(v, left);

   vlog_node_t right = fold_const_expr(vlog_right(v), ctx);
   if (right != NULL)
      vlog_set_right(v, right);

   return v;
}

static vlog_node_t fold_param_decl(vlog_node_t v, fold_ctx_t *ctx)
{
   if (vlog_has_value(v)) {
      vlog_node_t value = vlog_value(v);
      if (get_fold_state(value, ctx) == FOLD_NON_CONST)
         fold_report_non_const(value, ctx);
   }

   return v;
}

static vlog_node_t fold_enum_decl(vlog_node_t v, fold_ctx_t *ctx)
{
   const int ndecls = vlog_decls(v);
   for (int i = 0; i < ndecls; i++) {
      vlog_node_t di = vlog_decl(v, i);
      assert(vlog_has_value(di));

      vlog_node_t value = vlog_value(di);
      if (vlog_kind(value) != V_NUMBER)
         continue;

      number_t n = vlog_number(value);

      for (int j = 0; j < i; j++) {
         vlog_node_t dj = vlog_decl(v, j), cmp = vlog_value(dj);
         if (vlog_kind(cmp) != V_NUMBER)
            continue;
         else if (number_equal(vlog_number(cmp), n)) {
            error_at(vlog_loc(di), "enum names %pQ and %pQ both have "
                     "value %"PRIi64, vlog_ident(dj), vlog_ident(di),
                     number_integer(n));
            return v;
         }
      }
   }

   return v;
}

static vlog_node_t fold_part_select(vlog_node_t v, fold_ctx_t *ctx)
{
   if (vlog_subkind(v) == V_RANGE_CONST) {
      vlog_node_t left = fold_const_expr(vlog_left(v), ctx);
      if (left != NULL)
         vlog_set_left(v, left);
   }

   vlog_node_t right = fold_const_expr(vlog_right(v), ctx);
   if (right != NULL)
      vlog_set_right(v, right);

   return v;
}

static vlog_node_t fold_const_value(vlog_node_t v, fold_ctx_t *ctx)
{
   if (vlog_has_value(v)) {
      vlog_node_t value = fold_const_expr(vlog_value(v), ctx);
      if (value != NULL)
         vlog_set_value(v, value);
   }

   return v;
}

static vlog_node_t fold_cast(vlog_node_t v, fold_ctx_t *ctx)
{
   assert(vlog_subkind(v) == V_CAST_WIDTH);

   vlog_node_t width = fold_const_expr(vlog_left(v), ctx);
   if (width != NULL)
      vlog_set_left(v, width);

   return v;
}

static vlog_node_t fold_if_generate(vlog_node_t v, fold_ctx_t *ctx)
{
   const int nconds = vlog_conds(v);
   for (int i = 0; i < nconds; i++) {
      vlog_node_t c = vlog_cond(v, i);
      if (vlog_has_value(c)) {
         vlog_node_t value = fold_const_expr(vlog_value(c), ctx);
         if (value == NULL)
            return v;

         vlog_set_value(c, value);

         int64_t ival;
         if (!vlog_get_const(value, &ival) || ival == 0)
            continue;
      }

      return vlog_stmts(c) == 1 ? vlog_stmt(c, 0) : NULL;
   }

   return NULL;   // None of the conditions are true
}

static vlog_node_t fold_func_decl(vlog_node_t v, fold_ctx_t *ctx)
{
   assert(ctx->func == v);
   ctx->func = NULL;

   if (ctx->later == 0) {
      vlog_set_flags(v, VLOG_F_FOLDED);
      ctx->retry |= hset_contains(ctx->funcdeps, v);
   }

   return v;
}

static vlog_node_t fold_ref(vlog_node_t v, fold_ctx_t *ctx)
{
   if (ctx->func != NULL) {
      // Do not evalulate constant functions which reference unbound or
      // unfolded parameters
      (void)get_fold_state(v, ctx);
   }

   return v;
}

static void vlog_fold_pre_cb(vlog_node_t v, void *context)
{
   fold_ctx_t *ctx = context;

   if (vlog_kind(v) == V_FUNC_DECL) {
      ctx->func = v;
      ctx->later = 0;
   }
}

static vlog_node_t vlog_fold_post_cb(vlog_node_t v, void *context)
{
   switch (vlog_kind(v)) {
   case V_LOCALPARAM:
      return fold_localparam(v, context);
   case V_PARAM_DECL:
      return fold_param_decl(v, context);
   case V_ENUM_DECL:
      return fold_enum_decl(v, context);
   case V_DIMENSION:
      return fold_dimension(v, context);
   case V_PART_SELECT:
      return fold_part_select(v, context);
   case V_CONCAT:
   case V_PARAM_ASSIGN:
   case V_ENUM_NAME:
   case V_DEFPARAM:
      return fold_const_value(v, context);
   case V_CAST:
      return fold_cast(v, context);
   case V_IF_GENERATE:
      return fold_if_generate(v, context);
   case V_FUNC_DECL:
      return fold_func_decl(v, context);
   case V_REF:
      return fold_ref(v, context);
   default:
      return v;
   }
}

void vlog_fold(vlog_node_t mod, mir_context_t *mc, jit_t *j)
{
   fold_ctx_t ctx = {
      .mir = mc,
      .jit = j,
   };

   vlog_lower_const_funcs(mc, mod);

   const int base_errors = error_count();
   do {
      ctx.funcdeps = hset_new(4);
      ctx.retry = false;
      ctx.later = 0;
      vlog_rewrite(mod, vlog_fold_pre_cb, vlog_fold_post_cb, &ctx);
      hset_free(ctx.funcdeps);
   } while (ctx.retry && error_count() == base_errors);
}

static vlog_node_t fold_message_arg(vlog_node_t v, fold_ctx_t *ctx)
{
   if (vlog_kind(v) == V_REF && vlog_kind(vlog_ref(v)) == V_LOCALPARAM) {
      vlog_node_t value = vlog_value(vlog_ref(v));
      if (vlog_kind(value) == V_STRING)
         return value;
   }

   switch (vlog_kind(v)) {
   case V_STRING:
   case V_REAL:
      return v;
   default:
      break;
   }

   ctx->nonconst = NULL;

   switch (get_fold_state(v, ctx)) {
   case FOLD_CONST:
   case FOLD_POSSIBLE:
      {
         const int base_errors = error_count();
         vlog_node_t value = fold_call_thunk(v, ctx);
         if (value == NULL && error_count() == base_errors)
            error_at(vlog_loc(v), "sorry, a value of this type is not "
                     "supported here");
         return value;
      }
   default:
      fold_report_non_const(v, ctx);
      return NULL;
   }
}

static void format_padded(text_buf_t *tb, const char *str, int len,
                          int width, bool left, char pad)
{
   if (!left && len < width)
      tb_repeat(tb, pad, width - len);

   tb_catn(tb, str, len);

   if (left && len < width)
      tb_repeat(tb, ' ', width - len);
}

static void format_chars(text_buf_t *tb, number_t n)
{
   if (!number_is_defined(n))
      return;

   for (int i = number_width(n) / 8 - 1; i >= 0; i--) {
      const char ch = number_byte(n, i);
      if (ch != '\0')
         tb_append(tb, ch);
   }
}

static void format_radix(text_buf_t *tb, number_t n, int shift)
{
   const int width = number_width(n), ndigits = (width + shift - 1) / shift;
   for (int i = ndigits - 1; i >= 0; i--) {
      int digit = 0, nx = 0, nz = 0, nbits = 0;
      for (int j = 0; j < shift && i * shift + j < width; j++, nbits++) {
         switch (number_bit(n, i * shift + j)) {
         case LOGIC_1: digit |= 1 << j; break;
         case LOGIC_X: nx++; break;
         case LOGIC_Z: nz++; break;
         default: break;
         }
      }

      if (nx == 0 && nz == 0)
         tb_append(tb, "0123456789abcdef"[digit]);
      else if (nx == nbits)
         tb_append(tb, 'x');
      else if (nz == nbits)
         tb_append(tb, 'z');
      else
         tb_append(tb, nx > 0 ? 'X' : 'Z');
   }
}

static void format_decimal(text_buf_t *tb, number_t n)
{
   const int width = number_width(n);

   if (!number_is_defined(n)) {
      int nx = 0, nz = 0;
      for (int i = 0; i < width; i++) {
         const vlog_logic_t bit = number_bit(n, i);
         nx += bit == LOGIC_X;
         nz += bit == LOGIC_Z;
      }

      if (nx > 0)
         tb_append(tb, nx == width ? 'x' : 'X');
      else
         tb_append(tb, nz == width ? 'z' : 'Z');
      return;
   }

   const bool negative =
      number_signed(n) && number_bit(n, width - 1) == LOGIC_1;

   // Accumulate decimal digits, least significant first
   const int max = width / 3 + 2;
   uint8_t *digits LOCAL = xcalloc(max);
   int ndigits = 1;

   for (int i = width - 1; i >= 0; i--) {
      int carry = (number_bit(n, i) == LOGIC_1) ^ negative;
      for (int j = 0; j < ndigits; j++) {
         const int d = digits[j] * 2 + carry;
         digits[j] = d % 10;
         carry = d / 10;
      }

      if (carry > 0)
         digits[ndigits++] = carry;
   }

   if (negative) {
      // The magnitude is one more than the inverse
      int pos = 0;
      while (pos < ndigits && digits[pos] == 9)
         digits[pos++] = 0;

      digits[pos]++;
      ndigits = MAX(ndigits, pos + 1);

      tb_append(tb, '-');
   }

   while (ndigits > 0)
      tb_append(tb, '0' + digits[--ndigits]);
}

static bool format_arg(text_buf_t *out, vlog_node_t v, char conv, int width,
                       int precision, bool left, char pad, fold_ctx_t *ctx)
{
   LOCAL_TEXT_BUF tb = tb_new();

   if (vlog_kind(v) == V_SYS_FCALL && icmp(vlog_ident(v), "$sformatf")) {
      if (!format_message(tb, v, 0, ctx))
         return false;

      format_padded(out, tb_get(tb), tb_len(tb), width, left, pad);
      return true;
   }

   vlog_node_t value = fold_message_arg(v, ctx);
   if (value == NULL)
      return false;

   if (vlog_kind(value) == V_REAL) {
      const char fmt = conv == 'e' || conv == 'f' ? conv : 'g';
      const char spec[] = { '%', '.', '*', fmt, '\0' };
      char *str LOCAL =
         xasprintf(spec, precision < 0 ? 6 : precision, vlog_dval(value));
      format_padded(out, str, strlen(str), width, left, pad);
      return true;
   }

   number_t n = vlog_number(value);
   const int nbits = number_width(n);

   switch (conv) {
   case 's':
      format_chars(tb, n);
      if (width < 0 && vlog_kind(value) != V_STRING)
         width = nbits / 8;
      break;
   case 'c':
      if (number_is_defined(n))
         tb_append(tb, number_byte(n, 0));
      break;
   case 'h':
   case 'x':
   case 'o':
   case 'b':
      {
         format_radix(tb, n, conv == 'b' ? 1 : (conv == 'o' ? 3 : 4));

         const char *str = tb_get(tb);
         if (width >= 0) {
            while (str[0] == '0' && str[1] != '\0')
               str++;
         }

         format_padded(out, str, strlen(str), width, left, '0');
      }
      return true;
   case 'e':
   case 'f':
   case 'g':
      if (number_is_defined(n)) {
         const char spec[] = { '%', '.', '*', conv, '\0' };
         char *str LOCAL = xasprintf(spec, precision < 0 ? 6 : precision,
                                     (double)number_integer(n));
         tb_cat(tb, str);
         break;
      }
      // Fall-through
   default:
      format_decimal(tb, n);
      if (width < 0) {
         // Enough for the largest value of this size
         const bool issigned = number_signed(n);
         width = ((nbits - issigned) * 146L + 484) / 485 + issigned;
      }
      break;
   }

   format_padded(out, tb_get(tb), tb_len(tb), width, left, pad);
   return true;
}

static bool format_message(text_buf_t *tb, vlog_node_t call, int first,
                           fold_ctx_t *ctx)
{
   // Format the arguments in the same way as $display

   const int nparams = vlog_params(call);
   for (int i = first; i < nparams; i++) {
      vlog_node_t p = vlog_param(call, i);

      if (vlog_kind(p) == V_EMPTY) {
         tb_append(tb, ' ');
         continue;
      }
      else if (vlog_kind(p) == V_SYS_FCALL) {
         if (!format_arg(tb, p, 'd', -1, -1, false, ' ', ctx))
            return false;

         continue;
      }

      vlog_node_t value = fold_message_arg(p, ctx);
      if (value == NULL)
         return false;
      else if (vlog_kind(value) != V_STRING) {
         if (!format_arg(tb, value, 'd', -1, -1, false, ' ', ctx))
            return false;

         continue;
      }

      LOCAL_TEXT_BUF text = tb_new();
      format_chars(text, vlog_number(value));

      for (const char *s = tb_get(text); *s; s++) {
         if (*s != '%') {
            tb_append(tb, *s);
            continue;
         }

         const char *start = s++;

         bool left = false;
         if (*s == '-') {
            left = true;
            s++;
         }

         char pad = ' ';
         if (*s == '0' && isdigit_iso88591(s[1]))
            pad = *s++;

         int width = -1, precision = -1;
         if (isdigit_iso88591(*s))
            width = strtol(s, (char **)&s, 10);

         if (*s == '.')
            precision = strtol(s + 1, (char **)&s, 10);

         const char conv = tolower_iso88591(*s);
         switch (conv) {
         case '%':
            tb_append(tb, '%');
            break;
         case 'm':
            format_padded(tb, ctx->scope, strlen(ctx->scope), width, left, pad);
            break;
         case 'd':
         case 'h':
         case 'x':
         case 'o':
         case 'b':
         case 's':
         case 'c':
         case 'e':
         case 'f':
         case 'g':
         case 't':
         case 'p':
            if (++i < nparams) {
               if (conv == 'p' && width < 0)
                  width = 0;

               if (!format_arg(tb, vlog_param(call, i), conv, width, precision,
                               left, pad, ctx))
                  return false;
            }
            break;
         default:
            warn_at(vlog_loc(p), "unknown format specifier '%.*s'",
                    (int)(s - start) + (*s != '\0'), start);
            break;
         }

         if (*s == '\0')
            break;
      }
   }

   return true;
}

bool vlog_fold_message(vlog_node_t call, mir_context_t *mc, jit_t *j,
                       const char *scope, text_buf_t *tb)
{
   // Format the message of an elaboration system task

   fold_ctx_t ctx = {
      .mir = mc,
      .jit = j,
      .funcdeps = hset_new(4),
      .scope = scope,
   };

   int first = 0;
   if (icmp(vlog_ident(call), "$fatal") && vlog_params(call) > 0
       && vlog_kind(vlog_param(call, 0)) != V_STRING)
      first = 1;   // Skip the finish number

   const bool ok = format_message(tb, call, first, &ctx);

   hset_free(ctx.funcdeps);
   return ok;
}
