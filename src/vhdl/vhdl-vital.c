//
//  Copyright (C) 2026  Nick Gasson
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
#include "common.h"
#include "diag.h"
#include "ident.h"
#include "option.h"
#include "tree.h"
#include "type.h"

#include <assert.h>
#include <string.h>

static void vital_check_ports(tree_t t)
{
   // Restrictions on ports from 1076.4-2000 section 4.3.1

   type_t std_ulogic = ieee_type(IEEE_STD_ULOGIC);
   type_t std_logic_vector = ieee_type(IEEE_STD_LOGIC_VECTOR);

   const int nports = tree_ports(t);
   for (int i = 0; i < nports; i++) {
      tree_t p = tree_port(t, i);
      ident_t id = tree_ident(p);

      if (strchr(istr(id), '_') != NULL)
         error_at(tree_loc(p), "the identifier of a VITAL compliant entity "
                  "port declaration may not contain underscore characters");

      type_t type = tree_type(p);
      if (type_is_scalar(type)) {
         if (!type_eq(type, std_ulogic))
            error_at(tree_loc(p), "scalar port declaration in a VITAL "
                     "compliant entity must have type %pT or a subtype of %pT",
                     std_ulogic, std_ulogic);
      }
      else if (type_is_array(type)) {
         if (!type_eq(type, std_logic_vector))
            error_at(tree_loc(p), "array port declaration in a VITAL compliant "
                     "entity must have type %pT", std_logic_vector);
      }
      else
         error_at(tree_loc(p), "port declaration in a VITAL compliant entity "
                  "must denote a type or subtype declared in "
                  "IEEE.STD_LOGIC_1164");
   }
}

static void vital_check_generics(tree_t t)
{
   // Predefined generics in 1076.4-2000 section 4.3.2

   ident_t tcheck_on_i = ident_new("TimingChecksOn");

   const int ngenerics = tree_generics(t);
   for (int i = 0; i < ngenerics; i++) {
      tree_t g = tree_generic(t, i);
      ident_t id = tree_ident(g);

      if (ident_casecmp(id, tcheck_on_i)) {
         type_t type = tree_type(g);
         if (!type_eq(type, std_type(NULL, STD_BOOLEAN))) {
            error_at(tree_loc(g), "type of TimingChecksOn control generic "
                     "must be BOOLEAN");
            continue;
         }

         tree_set_flag(g, TREE_F_VITAL);
      }
   }
}

void vital_check(tree_t unit)
{
   const tree_kind_t kind = tree_kind(unit);
   assert(kind == T_ENTITY || kind == T_ARCH);

   // Rules for VITAL level 0 specification are in 1076.4-2000 chapter 4

   int level = -1;
   const int ndecls = tree_decls(unit);
   for (int i = 0; i < ndecls; i++) {
      tree_t d = tree_decl(unit, i);
      if (tree_kind(d) != T_ATTR_SPEC)
         continue;

      well_known_t wk = is_well_known(tree_ident(d));
      if (wk != W_VITAL_LEVEL0 && wk != W_VITAL_LEVEL1)
         continue;

      // TODO: should check it's the declaration from VITAL_TIMING

      if (tree_ref(d) != unit) {
         error_at(tree_loc(d), "%pI attribute specfication must refer to the "
                  "enclosing %pC", tree_ident(d), unit);
         break;
      }

      bool value;
      if (!folded_bool(tree_value(d), &value))
         warn_at(tree_loc(tree_value(d)), "%pI attribute value is not a "
                 "BOOLEAN literal", tree_ident(d));
      else if (value) {
         level = wk == W_VITAL_LEVEL0 ? 0 : 1;

         if (kind == T_ENTITY && ndecls > 1)
            error_at(tree_loc(tree_decl(unit, i == 0 ? 1 : 0)),
                     "only the %pI attribute specification is allowed in the "
                     "entity declarative part of a VITAL level %d model",
                     tree_ident(d), level);
      }

      break;
   }

   if (level < 0)
      return;   // Not a VITAL model

   tree_set_global_flags(unit, TREE_GF_VITAL);

   switch (kind) {
   case T_ENTITY:
      vital_check_generics(unit);
      vital_check_ports(unit);
      break;
   case T_ARCH:
      {
         tree_t ent = tree_primary(unit);
         if (!(tree_global_flags(ent) & TREE_GF_VITAL)) {
            diag_t *d = diag_new(DIAG_ERROR, tree_loc(unit));
            diag_printf(d, "the entity associated with a VITAL level %d "
                        "architecture must be a VITAL level %d entity", level,
                        level);
            diag_hint(d, tree_loc(ent), "entity %pI declared here",
                      tree_ident(ent));
            diag_emit(d);
         }
      }
      break;
   default:
      should_not_reach_here();
   }
}

tree_t vital_override_generic(tree_t t)
{
   assert(tree_kind(t) == T_GENERIC_DECL);
   assert(tree_flags(t) & TREE_F_VITAL);

   if (!opt_get_int(OPT_NO_TCHECKS))
      return NULL;

   ident_t tcheck_on_i = ident_new("TimingChecksOn");

   if (!ident_casecmp(tree_ident(t), tcheck_on_i))
      return NULL;

   type_t std_bool = std_type(NULL, STD_BOOLEAN);
   tree_t false_val = type_enum_literal(std_bool, 0);

   tree_t value = tree_new(T_REF);
   tree_set_ident(value, tree_ident(false_val));
   tree_set_type(value, std_bool);
   tree_set_ref(value, false_val);

   return value;
}
