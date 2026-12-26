//
//  Copyright (C) 2024-2026 Nick Gasson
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
#include "ident.h"
#include "vlog/vlog-node.h"
#include "vlog/vlog-number.h"
#include "vlog/vlog-util.h"

#include <assert.h>

bool vlog_is_net(vlog_node_t v)
{
   switch (vlog_kind(v)) {
   case V_REF:
   case V_HIER_REF:
      return vlog_has_ref(v) ? vlog_is_net(vlog_ref(v)) : false;
   case V_PORT_DECL:
      return vlog_has_ref(v) ? vlog_is_net(vlog_ref(v)) : true;
   case V_NET_DECL:
      return true;
   case V_BIT_SELECT:
   case V_PART_SELECT:
      return vlog_is_net(vlog_value(v));
   case V_CONCAT:
      {
         const int nparams = vlog_params(v);
         for (int i = 0; i < nparams; i++) {
            if (!vlog_is_net(vlog_param(v, i)))
               return false;
         }
         return true;
      }
   default:
      return false;
   }
}

unsigned vlog_dimensions(vlog_node_t v)
{
   return vlog_ranges(vlog_type(v)) + vlog_ranges(v);
}

bool vlog_get_const(vlog_node_t v, int64_t *value)
{
   switch (vlog_kind(v)) {
   case V_NUMBER:
      {
         number_t n = vlog_number(v);
         if (number_is_defined(n)) {
            *value = number_integer(n);
            return true;
         }
         else
            return false;
      }
   case V_REF:
      return vlog_get_const(vlog_ref(v), value);
   case V_LOCALPARAM:
   case V_PARAM_DECL:
      return vlog_get_const(vlog_value(v), value);
   case V_ENUM_NAME:
      return vlog_has_value(v) && vlog_get_const(vlog_value(v), value);
   case V_CONCAT:
      if (vlog_params(v) == 1 && !vlog_has_value(v))
         return vlog_get_const(vlog_param(v, 0), value);
      else
         return false;
   default:
      return false;
   }
}

int64_t vlog_must_be_const(vlog_node_t v)
{
   int64_t value;
   if (vlog_get_const(v, &value))
      return value;

   fatal_at(vlog_loc(v), "expression is not constant");
}

bool vlog_is_const(vlog_node_t v)
{
   switch (vlog_kind(v)) {
   case V_NUMBER:
      return true;
   case V_REF:
      return vlog_is_const(vlog_ref(v));
   case V_LOCALPARAM:
   case V_PARAM_DECL:
      return vlog_is_const(vlog_value(v));
   case V_CONCAT:
      if (vlog_params(v) == 1 && !vlog_has_value(v))
         return vlog_is_const(vlog_param(v, 0));
      return false;
   default:
      return false;
   }
}

bool vlog_is_up(vlog_node_t v)
{
   assert(vlog_kind(v) == V_DIMENSION);

   int64_t left, right;
   vlog_bounds(v, &left, &right);

   return left <= right;
}

bool vlog_bounds(vlog_node_t v, int64_t *left, int64_t *right)
{
   bool is_defined = true;
   is_defined &= vlog_get_const(vlog_left(v), left);
   is_defined &= vlog_get_const(vlog_right(v), right);
   return is_defined;
}

unsigned vlog_size(vlog_node_t v)
{
   switch (vlog_kind(v)) {
   case V_DATA_TYPE:
   case V_VAR_DECL:
   case V_NET_DECL:
   case V_PORT_DECL:
   case V_TF_PORT_DECL:
   case V_LOCAL_DECL:
      {
         unsigned size = 1;

         const int nranges = vlog_ranges(v);
         for (int i = 0; i < nranges; i++)
            size *= vlog_size(vlog_range(v, i));

         return size;
      }
   case V_PARAM_DECL:
      // TODO: this should have unpacked dimensions as above
   case V_FUNC_DECL:
   case V_LOCALPARAM:
      return 1;  // No unpacked dimensions
   case V_PART_SELECT:
      if (vlog_subkind(v) != V_RANGE_CONST) {
         int64_t width;
         if (vlog_get_const(vlog_right(v), &width))
            return width;
         else
            return 0;  // Undefined
      }
      // Fall-through
   case V_DIMENSION:
      {
         if (vlog_subkind(v) == V_DIM_UNSIZED)
            return 0;   // Unknown

         int64_t left, right;
         if (!vlog_bounds(v, &left, &right))
            return 0;  // Undefined

         if (left < right)
            return right - left + 1;
         else
            return left - right + 1;
      }
   case V_TYPE_DECL:
   case V_ENUM_DECL:
      return vlog_size(vlog_type(v));
   case V_UNION_DECL:
      if (vlog_flags(v) & VLOG_F_PACKED) {
         unsigned width = 0;

         const int ndecls = vlog_decls(v);
         for (int i = 0; i < ndecls; i++)
            width = MAX(width, vlog_size(vlog_type(vlog_decl(v, i))));

         return width;
      }
      else
         return 0;  // Undefined
   case V_STRUCT_DECL:
      if (vlog_flags(v) & VLOG_F_PACKED) {
         unsigned width = 0;

         const int ndecls = vlog_decls(v);
         for (int i = 0; i < ndecls; i++)
            width += vlog_size(vlog_type(vlog_decl(v, i)));

         return width;
      }
      else
         return 0;  // Undefined
   case V_CLASS_DECL:
      return 0;  // Undefined
   default:
      CANNOT_HANDLE(v);
   }
}

unsigned vlog_width(vlog_node_t v)
{
   switch (vlog_kind(v)) {
   case V_NUMBER:
   case V_STRING:
      return number_width(vlog_number(v));
   case V_REAL:
   case V_CLASS_DECL:
   case V_NULL:
      return 0;  // Undefined
   case V_REF:
   case V_MEMBER_REF:
   case V_USER_FCALL:
      return vlog_width(vlog_ref(v));
   case V_PORT_DECL:
   case V_VAR_DECL:
   case V_NET_DECL:
   case V_TF_PORT_DECL:
   case V_PARAM_DECL:
   case V_LOCALPARAM:
   case V_FUNC_DECL:
   case V_GENVAR_DECL:
   case V_ENUM_NAME:
   case V_ENUM_DECL:
   case V_LOCAL_DECL:
      return vlog_size(vlog_type(v));
   case V_HIER_REF:
      if (vlog_has_ref(v))
         return vlog_width(vlog_ref(v));
      else
         fatal_at(vlog_loc(v), "unbound hierarchical reference");
   case V_BIT_SELECT:
      {
         vlog_node_t value = vlog_value(v);
         unsigned width = vlog_width(value);

         const int nparams = vlog_params(v);
         for (int i = 0; i < nparams; i++)
            width /= vlog_size(vlog_get_dim(value, i));

         return width;
      }
   case V_PART_SELECT:
      return vlog_size(v);
   case V_CONCAT:
      {
         unsigned width = 0;

         const int nparams = vlog_params(v);
         for (int i = 0; i < nparams; i++)
            width += vlog_width(vlog_param(v, i));

         if (vlog_has_value(v)) {
            int64_t repeat;
            if (vlog_get_const(vlog_value(v), &repeat))
               width *= MAX(0, repeat);
            else
               return 0;  // Undefined
         }

         return width;
      }
   case V_COND_EXPR:
      return MAX(vlog_width(vlog_left(v)), vlog_width(vlog_right(v)));
   case V_MIN_TYP_MAX:
      return vlog_width(vlog_value(v));
   case V_UNARY:
      switch (vlog_subkind(v)) {
      case V_UNARY_BITNEG:
      case V_UNARY_IDENTITY:
      case V_UNARY_NEG:
         return vlog_width(vlog_value(v));
      case V_UNARY_NOT:
      case V_UNARY_AND:
      case V_UNARY_OR:
      case V_UNARY_NAND:
      case V_UNARY_NOR:
      case V_UNARY_XOR:
      case V_UNARY_XNOR:
         return 1;
      default:
         CANNOT_HANDLE(v);
      }
   case V_BINARY:
      switch (vlog_subkind(v)) {
      case V_BINARY_PLUS:
      case V_BINARY_MINUS:
      case V_BINARY_TIMES:
      case V_BINARY_DIVIDE:
      case V_BINARY_MOD:
      case V_BINARY_EXP:
      case V_BINARY_OR:
      case V_BINARY_AND:
      case V_BINARY_XOR:
      case V_BINARY_XNOR:
      case V_BINARY_NAND:
      case V_BINARY_NOR:
         return MAX(vlog_width(vlog_left(v)), vlog_width(vlog_right(v)));
      case V_BINARY_SHIFT_LL:
      case V_BINARY_SHIFT_RL:
      case V_BINARY_SHIFT_LA:
      case V_BINARY_SHIFT_RA:
         return vlog_width(vlog_left(v));
      case V_BINARY_LOG_OR:
      case V_BINARY_LOG_AND:
      case V_BINARY_LT:
      case V_BINARY_LEQ:
      case V_BINARY_GT:
      case V_BINARY_GEQ:
      case V_BINARY_LOG_EQ:
      case V_BINARY_LOG_NEQ:
      case V_BINARY_CASE_EQ:
      case V_BINARY_CASE_NEQ:
         return 1;
      default:
         CANNOT_HANDLE(v);
      }
   case V_SYS_FCALL:
      switch (vlog_subkind(v)) {
      case V_SYSTF_UNSIGNED:
      case V_SYSTF_SIGNED:
         return vlog_width(vlog_param(v, 0));
      default:
         return 32;  // TODO: call VPI
      }
   case V_CAST:
      {
         assert(vlog_subkind(v) == V_CAST_WIDTH);

         int64_t width;
         if (vlog_get_const(vlog_left(v), &width))
            return width;
         else
            return 0;  // Undefined
      }
   default:
      CANNOT_HANDLE(v);
   }
}

bool vlog_is_signed(vlog_node_t v)
{
   switch (vlog_kind(v)) {
   case V_NUMBER:
      return number_signed(vlog_number(v));
   case V_REAL:
      return true;
   case V_VAR_DECL:
   case V_NET_DECL:
   case V_PORT_DECL:
   case V_TF_PORT_DECL:
   case V_FUNC_DECL:
   case V_LOCALPARAM:
   case V_LOCAL_DECL:
   case V_GENVAR_DECL:
      return vlog_is_signed(vlog_type(v));
   case V_REF:
   case V_MEMBER_REF:
      return vlog_has_ref(v) && vlog_is_signed(vlog_ref(v));
   case V_BIT_SELECT:
   case V_PART_SELECT:
      return false;
   case V_UNARY:
      return vlog_is_signed(vlog_value(v));
   case V_BINARY:
      switch (vlog_subkind(v)) {
      case V_BINARY_SHIFT_LL:
      case V_BINARY_SHIFT_RL:
      case V_BINARY_SHIFT_LA:
      case V_BINARY_SHIFT_RA:
      case V_BINARY_EXP:
         return vlog_is_signed(vlog_left(v));
      default:
         return vlog_is_signed(vlog_left(v)) && vlog_is_signed(vlog_right(v));
      }
   case V_COND_EXPR:
      return vlog_is_signed(vlog_left(v)) && vlog_is_signed(vlog_right(v));
   case V_SYS_FCALL:
      switch (vlog_subkind(v)) {
      case V_SYSTF_SIGNED:   return true;
      case V_SYSTF_UNSIGNED: return false;
      default:               return false;
      }
   case V_MIN_TYP_MAX:
      return vlog_is_signed(vlog_value(v));
   case V_DATA_TYPE:
      switch (vlog_subkind(v)) {
      case DT_REAL:
      case DT_REALTIME:
      case DT_SHORTREAL:
         return true;   // Operand is converted to real as a signed value
      default:
         return !!(vlog_flags(v) & VLOG_F_SIGNED);
      }
   default:
      return false;
   }
}

bool vlog_is_unsized(vlog_node_t v)
{
   const int nranges = vlog_ranges(v);
   for (int i = 0; i < nranges; i++) {
      if (vlog_subkind(vlog_range(v, i)) == V_DIM_UNSIZED)
         return true;
   }

   return false;
}

bool is_top_level(vlog_node_t v)
{
   switch (vlog_kind(v)) {
   case V_MODULE:
   case V_PRIMITIVE:
   case V_INST_BODY:
   case V_PACKAGE:
   case V_PROGRAM:
   case V_NAMESPACE:
      return true;
   default:
      return false;
   }
}

bool is_data_type(vlog_node_t v)
{
   switch (vlog_kind(v)) {
   case V_DATA_TYPE:
   case V_ENUM_DECL:
   case V_STRUCT_DECL:
   case V_UNION_DECL:
   case V_TYPE_DECL:
   case V_CLASS_DECL:
      return true;
   default:
      return false;
   }
}

bool is_implicit_data_type(vlog_node_t v)
{
   return vlog_kind(v) == V_DATA_TYPE && vlog_subkind(v) == DT_IMPLICIT;
}

static bool is_static_index(vlog_node_t v)
{
   // An index with the same value for the whole simulation, such as an
   // expression of parameters and genvars, see 1800-2023 section 11.5.3

   switch (vlog_kind(v)) {
   case V_REF:
      if (!vlog_has_ref(v))
         return false;
      else if (vlog_kind(vlog_ref(v)) == V_ENUM_NAME)
         return true;
      else
         return vlog_is_const(v);
   case V_BINARY:
      return is_static_index(vlog_left(v)) && is_static_index(vlog_right(v));
   case V_UNARY:
      return is_static_index(vlog_value(v));
   case V_CAST:
      return is_static_index(vlog_value(v));
   case V_COND_EXPR:
      return is_static_index(vlog_value(v))
         && is_static_index(vlog_left(v))
         && is_static_index(vlog_right(v));
   case V_BIT_SELECT:
      if (!is_static_index(vlog_value(v)))
         return false;
      break;
   case V_PART_SELECT:
      return is_static_index(vlog_value(v)) && is_static_index(vlog_left(v));
   case V_CONCAT:
      break;
   case V_SYS_FCALL:
      switch (vlog_subkind(v)) {
      case V_SYSTF_BITS:
         return true;    // Depends only on the type
      case V_SYSTF_CLOG2:
      case V_SYSTF_SIGNED:
      case V_SYSTF_UNSIGNED:
         break;
      default:
         return false;
      }
      break;
   case V_USER_FCALL:
      if (!vlog_has_ref(v) || !(vlog_flags(vlog_ref(v)) & VLOG_F_CONST))
         return false;
      break;
   default:
      return vlog_is_const(v);
   }

   const int nparams = vlog_params(v);
   for (int i = 0; i < nparams; i++) {
      if (!is_static_index(vlog_param(v, i)))
         return false;
   }

   return true;
}

vlog_node_t vlog_longest_static_prefix(vlog_node_t v)
{
   switch (vlog_kind(v)) {
   case V_HIER_REF:
      if (!vlog_has_ref(v))
         return v;
      // Fall-through
   case V_REF:
      switch (vlog_kind(vlog_ref(v))) {
      case V_PARAM_DECL:
      case V_LOCALPARAM:
      case V_LOCAL_DECL:
         return NULL;
      default:
         return v;
      }
   case V_BIT_SELECT:
      {
         vlog_node_t value = vlog_value(v);
         vlog_node_t prefix = vlog_longest_static_prefix(value);

         if (prefix != value)
            return prefix;

         const int nparams = vlog_params(v);
         for (int i = 0; i < nparams; i++) {
            if (!is_static_index(vlog_param(v, i)))
               return prefix;
         }

         return v;
      }
   case V_PART_SELECT:
      {
         vlog_node_t value = vlog_value(v);
         vlog_node_t prefix = vlog_longest_static_prefix(value);

         if (prefix != value)
            return prefix;

         if (!is_static_index(vlog_left(v)))
            return prefix;

         return v;
      }
   case V_MEMBER_REF:
      {
         vlog_node_t value = vlog_value(v);
         vlog_node_t prefix = vlog_longest_static_prefix(value);

         if (prefix != value)
            return prefix;

         return v;
      }
   case V_NUMBER:
      return NULL;
   default:
      fatal_at(vlog_loc(v), "cannot calculate longest static prefix");
   }
}

bool vlog_equal_node(vlog_node_t a, vlog_node_t b)
{
   if (a == b)
      return true;

   const vlog_kind_t kind = vlog_kind(a);
   if (kind != vlog_kind(b))
      return false;

   switch (kind) {
   case V_NUMBER:
      {
         number_t an = vlog_number(a);
         number_t bn = vlog_number(b);

         return number_equal(an, bn);
      }
   case V_BINARY:
      return vlog_subkind(a) == vlog_subkind(b)
         && vlog_equal_node(vlog_left(a), vlog_left(b))
         && vlog_equal_node(vlog_right(a), vlog_right(b));
   case V_REF:
      if (!vlog_has_ref(a) || !vlog_has_ref(b))
         return true;   // Suppress cascading errors
      else
         return vlog_ref(a) == vlog_ref(b);
   case V_PARAM_ASSIGN:
      {
         // TODO: should handle parameter assignment in different order
         ident_t ia = vlog_has_ident(a) ? vlog_ident(a) : NULL;
         ident_t ib = vlog_has_ident(b) ? vlog_ident(b) : NULL;
         if (ia != ib)
            return false;

         vlog_node_t va = vlog_has_value(a) ? vlog_value(a) : NULL;
         vlog_node_t vb = vlog_has_value(b) ? vlog_value(b) : NULL;
         if (va == NULL && vb == NULL)
            return true;
         else if (va == NULL || vb == NULL)
            return false;
         else
            return vlog_equal_node(va, vb);
      }
   default:
      return false;
   }
}

uint32_t vlog_hash_node(vlog_node_t v)
{
   switch (vlog_kind(v)) {
   case V_NUMBER:
      return number_hash(vlog_number(v));
   case V_REF:
      return vlog_hash_node(vlog_ref(v));
   case V_PARAM_ASSIGN:
      {
         uint32_t h = 0;
         if (vlog_has_value(v))
            h ^= vlog_hash_node(vlog_value(v));
         if (vlog_has_ident(v))
            h ^= ident_hash(vlog_ident(v));
         return h;
      }
   default:
      return mix_bits_64((uintptr_t)v);
   }
}

vlog_node_t vlog_get_type(vlog_node_t v)
{
   switch (vlog_kind(v)) {
   case V_STRUCT_DECL:
   case V_UNION_DECL:
   case V_ENUM_DECL:
   case V_DATA_TYPE:
   case V_CLASS_DECL:
      return v;
   case V_VAR_DECL:
   case V_NET_DECL:
   case V_PORT_DECL:
   case V_TF_PORT_DECL:
   case V_TYPE_DECL:
   case V_CLASS_NEW:
   case V_DYNAMIC_NEW:
   case V_LOCAL_DECL:
      return vlog_get_type(vlog_type(v));
   case V_REF:
   case V_MEMBER_REF:
      if (vlog_has_ref(v))
         return vlog_get_type(vlog_ref(v));
      else
         return NULL;
   case V_HIER_REF:
   case V_MOD_INST:
      return NULL;
   case V_NULL:
   case V_PATTERN_EXPR:
      if (vlog_has_type(v))
         return vlog_type(v);
      else
         return NULL;
   default:
      CANNOT_HANDLE(v);
   }
}

vlog_node_t vlog_get_dim(vlog_node_t v, int n)
{
   switch (vlog_kind(v)) {
   case V_REF:
   case V_MEMBER_REF:
      {
         vlog_node_t decl = vlog_ref(v), dt = vlog_type(decl);

         switch (vlog_kind(decl)) {
         case V_NET_DECL:
         case V_VAR_DECL:
         case V_PORT_DECL:
         case V_LOCAL_DECL:
            {
               const int nunpacked = vlog_ranges(decl);
               assert(n <= vlog_ranges(dt) + nunpacked);

               if (n < nunpacked)
                  return vlog_range(decl, n);
               else
                  return vlog_range(dt, n - nunpacked);
            }
         default:
            return vlog_range(dt, n);
         }
      }
   case V_BIT_SELECT:
      return vlog_get_dim(vlog_value(v), vlog_params(v) + n);
   default:
      CANNOT_HANDLE(v);
   }
}

tree_t vlog_walk_mod_refs(vlog_node_t v, tree_t where)
{
   assert(vlog_kind(v) == V_MOD_REF);

   if (vlog_has_value(v)) {
      if ((where = vlog_walk_mod_refs(vlog_value(v), where)) == NULL)
         return NULL;
   }
   else if (!vlog_has_ref(v)) {
      where = tree_container(where);
      assert(tree_kind(where) == T_ELAB);
   }
   else {
      assert(vlog_kind(vlog_ref(v)) == V_MOD_INST);
      assert(tree_kind(where) == T_BLOCK);
   }

   ident_t id = vlog_ident(v);

   const int nstmts = tree_stmts(where);
   for (int i = 0; i < nstmts; i++) {
      tree_t s = tree_stmt(where, i);
      if (tree_kind(s) == T_BLOCK && tree_ident(s) == id)
         return s;
   }

   error_at(vlog_loc(v), "cannot find %pQ in hierarchical identifier", id);
   return NULL;
}
