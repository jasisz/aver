// Lean compiler output
// Module: AverCommon
// Imports: public import Init public meta import Init
#include <lean/lean.h>
#if defined(__clang__)
#pragma clang diagnostic ignored "-Wunused-parameter"
#pragma clang diagnostic ignored "-Wunused-label"
#elif defined(__GNUC__) && !defined(__CLANG__)
#pragma GCC diagnostic ignored "-Wunused-parameter"
#pragma GCC diagnostic ignored "-Wunused-label"
#pragma GCC diagnostic ignored "-Wunused-but-set-variable"
#endif
#ifdef __cplusplus
extern "C" {
#endif
lean_object* lean_nat_to_int(lean_object*);
uint8_t lean_int_dec_le(lean_object*, lean_object*);
uint8_t lean_int_dec_lt(lean_object*, lean_object*);
uint8_t lean_int_dec_eq(lean_object*, lean_object*);
lean_object* l_Int_instDecidableEq___boxed(lean_object*, lean_object*);
lean_object* l_instBEqOfDecidableEq___redArg___lam__0___boxed(lean_object*, lean_object*, lean_object*);
static lean_once_cell_t lp_inductiononlistwhen_AverInt_beqByDecide___closed__0_once = LEAN_ONCE_CELL_INITIALIZER;
static lean_object* lp_inductiononlistwhen_AverInt_beqByDecide___closed__0;
LEAN_EXPORT lean_object* lp_inductiononlistwhen_AverInt_beqByDecide;
LEAN_EXPORT uint8_t lp_inductiononlistwhen_AverSteps_lex__less(lean_object*, lean_object*);
LEAN_EXPORT lean_object* lp_inductiononlistwhen_AverSteps_lex__less___boxed(lean_object*, lean_object*);
static lean_once_cell_t lp_inductiononlistwhen_AverSteps_none__negative___closed__0_once = LEAN_ONCE_CELL_INITIALIZER;
static lean_object* lp_inductiononlistwhen_AverSteps_none__negative___closed__0;
LEAN_EXPORT uint8_t lp_inductiononlistwhen_AverSteps_none__negative(lean_object*, uint8_t);
LEAN_EXPORT lean_object* lp_inductiononlistwhen_AverSteps_none__negative___boxed(lean_object*, lean_object*);
LEAN_EXPORT lean_object* lp_inductiononlistwhen___private_AverCommon_0__AverSteps_lex__less_match__1_splitter___redArg(lean_object*, lean_object*, lean_object*, lean_object*);
LEAN_EXPORT lean_object* lp_inductiononlistwhen___private_AverCommon_0__AverSteps_lex__less_match__1_splitter(lean_object*, lean_object*, lean_object*, lean_object*, lean_object*);
static lean_object* _init_lp_inductiononlistwhen_AverInt_beqByDecide___closed__0(void){
_start:
{
lean_object* v___x_1_; lean_object* v___f_2_; 
v___x_1_ = lean_alloc_closure((void*)(l_Int_instDecidableEq___boxed), 2, 0);
v___f_2_ = lean_alloc_closure((void*)(l_instBEqOfDecidableEq___redArg___lam__0___boxed), 3, 1);
lean_closure_set(v___f_2_, 0, v___x_1_);
return v___f_2_;
}
}
static lean_object* _init_lp_inductiononlistwhen_AverInt_beqByDecide(void){
_start:
{
lean_object* v___f_3_; 
v___f_3_ = lean_obj_once(&lp_inductiononlistwhen_AverInt_beqByDecide___closed__0, &lp_inductiononlistwhen_AverInt_beqByDecide___closed__0_once, _init_lp_inductiononlistwhen_AverInt_beqByDecide___closed__0);
return v___f_3_;
}
}
LEAN_EXPORT uint8_t lp_inductiononlistwhen_AverSteps_lex__less(lean_object* v_x_4_, lean_object* v_x_5_){
_start:
{
if (lean_obj_tag(v_x_4_) == 1)
{
if (lean_obj_tag(v_x_5_) == 1)
{
lean_object* v_head_6_; lean_object* v_tail_7_; lean_object* v_head_8_; lean_object* v_tail_9_; uint8_t v___x_10_; 
v_head_6_ = lean_ctor_get(v_x_4_, 0);
v_tail_7_ = lean_ctor_get(v_x_4_, 1);
v_head_8_ = lean_ctor_get(v_x_5_, 0);
v_tail_9_ = lean_ctor_get(v_x_5_, 1);
v___x_10_ = lean_int_dec_lt(v_head_6_, v_head_8_);
if (v___x_10_ == 0)
{
uint8_t v___x_11_; 
v___x_11_ = lean_int_dec_eq(v_head_6_, v_head_8_);
if (v___x_11_ == 0)
{
return v___x_11_;
}
else
{
v_x_4_ = v_tail_7_;
v_x_5_ = v_tail_9_;
goto _start;
}
}
else
{
return v___x_10_;
}
}
else
{
uint8_t v___x_13_; 
v___x_13_ = 0;
return v___x_13_;
}
}
else
{
uint8_t v___x_14_; 
v___x_14_ = 0;
return v___x_14_;
}
}
}
LEAN_EXPORT lean_object* lp_inductiononlistwhen_AverSteps_lex__less___boxed(lean_object* v_x_15_, lean_object* v_x_16_){
_start:
{
uint8_t v_res_17_; lean_object* v_r_18_; 
v_res_17_ = lp_inductiononlistwhen_AverSteps_lex__less(v_x_15_, v_x_16_);
lean_dec(v_x_16_);
lean_dec(v_x_15_);
v_r_18_ = lean_box(v_res_17_);
return v_r_18_;
}
}
static lean_object* _init_lp_inductiononlistwhen_AverSteps_none__negative___closed__0(void){
_start:
{
lean_object* v___x_19_; lean_object* v___x_20_; 
v___x_19_ = lean_unsigned_to_nat(0u);
v___x_20_ = lean_nat_to_int(v___x_19_);
return v___x_20_;
}
}
LEAN_EXPORT uint8_t lp_inductiononlistwhen_AverSteps_none__negative(lean_object* v_x_21_, uint8_t v_x_22_){
_start:
{
if (lean_obj_tag(v_x_21_) == 0)
{
return v_x_22_;
}
else
{
lean_object* v_head_23_; lean_object* v_tail_24_; lean_object* v___x_25_; uint8_t v___x_26_; 
v_head_23_ = lean_ctor_get(v_x_21_, 0);
v_tail_24_ = lean_ctor_get(v_x_21_, 1);
v___x_25_ = lean_obj_once(&lp_inductiononlistwhen_AverSteps_none__negative___closed__0, &lp_inductiononlistwhen_AverSteps_none__negative___closed__0_once, _init_lp_inductiononlistwhen_AverSteps_none__negative___closed__0);
v___x_26_ = lean_int_dec_le(v___x_25_, v_head_23_);
if (v___x_26_ == 0)
{
return v___x_26_;
}
else
{
v_x_21_ = v_tail_24_;
goto _start;
}
}
}
}
LEAN_EXPORT lean_object* lp_inductiononlistwhen_AverSteps_none__negative___boxed(lean_object* v_x_28_, lean_object* v_x_29_){
_start:
{
uint8_t v_x_47__boxed_30_; uint8_t v_res_31_; lean_object* v_r_32_; 
v_x_47__boxed_30_ = lean_unbox(v_x_29_);
v_res_31_ = lp_inductiononlistwhen_AverSteps_none__negative(v_x_28_, v_x_47__boxed_30_);
lean_dec(v_x_28_);
v_r_32_ = lean_box(v_res_31_);
return v_r_32_;
}
}
LEAN_EXPORT lean_object* lp_inductiononlistwhen___private_AverCommon_0__AverSteps_lex__less_match__1_splitter___redArg(lean_object* v_x_33_, lean_object* v_x_34_, lean_object* v_h__1_35_, lean_object* v_h__2_36_){
_start:
{
if (lean_obj_tag(v_x_33_) == 1)
{
if (lean_obj_tag(v_x_34_) == 1)
{
lean_object* v_head_37_; lean_object* v_tail_38_; lean_object* v_head_39_; lean_object* v_tail_40_; lean_object* v___x_41_; 
lean_dec(v_h__2_36_);
v_head_37_ = lean_ctor_get(v_x_33_, 0);
lean_inc(v_head_37_);
v_tail_38_ = lean_ctor_get(v_x_33_, 1);
lean_inc(v_tail_38_);
lean_dec_ref_known(v_x_33_, 2);
v_head_39_ = lean_ctor_get(v_x_34_, 0);
lean_inc(v_head_39_);
v_tail_40_ = lean_ctor_get(v_x_34_, 1);
lean_inc(v_tail_40_);
lean_dec_ref_known(v_x_34_, 2);
v___x_41_ = lean_apply_4(v_h__1_35_, v_head_37_, v_tail_38_, v_head_39_, v_tail_40_);
return v___x_41_;
}
else
{
lean_object* v___x_42_; 
lean_dec(v_h__1_35_);
v___x_42_ = lean_apply_3(v_h__2_36_, v_x_33_, v_x_34_, lean_box(0));
return v___x_42_;
}
}
else
{
lean_object* v___x_43_; 
lean_dec(v_h__1_35_);
v___x_43_ = lean_apply_3(v_h__2_36_, v_x_33_, v_x_34_, lean_box(0));
return v___x_43_;
}
}
}
LEAN_EXPORT lean_object* lp_inductiononlistwhen___private_AverCommon_0__AverSteps_lex__less_match__1_splitter(lean_object* v_motive_44_, lean_object* v_x_45_, lean_object* v_x_46_, lean_object* v_h__1_47_, lean_object* v_h__2_48_){
_start:
{
if (lean_obj_tag(v_x_45_) == 1)
{
if (lean_obj_tag(v_x_46_) == 1)
{
lean_object* v_head_49_; lean_object* v_tail_50_; lean_object* v_head_51_; lean_object* v_tail_52_; lean_object* v___x_53_; 
lean_dec(v_h__2_48_);
v_head_49_ = lean_ctor_get(v_x_45_, 0);
lean_inc(v_head_49_);
v_tail_50_ = lean_ctor_get(v_x_45_, 1);
lean_inc(v_tail_50_);
lean_dec_ref_known(v_x_45_, 2);
v_head_51_ = lean_ctor_get(v_x_46_, 0);
lean_inc(v_head_51_);
v_tail_52_ = lean_ctor_get(v_x_46_, 1);
lean_inc(v_tail_52_);
lean_dec_ref_known(v_x_46_, 2);
v___x_53_ = lean_apply_4(v_h__1_47_, v_head_49_, v_tail_50_, v_head_51_, v_tail_52_);
return v___x_53_;
}
else
{
lean_object* v___x_54_; 
lean_dec(v_h__1_47_);
v___x_54_ = lean_apply_3(v_h__2_48_, v_x_45_, v_x_46_, lean_box(0));
return v___x_54_;
}
}
else
{
lean_object* v___x_55_; 
lean_dec(v_h__1_47_);
v___x_55_ = lean_apply_3(v_h__2_48_, v_x_45_, v_x_46_, lean_box(0));
return v___x_55_;
}
}
}
lean_object* initialize_Init(uint8_t builtin);
lean_object* initialize_Init(uint8_t builtin);
void lean_initialize_runtime_module();
static bool _G_initialized = false;
LEAN_EXPORT lean_object* initialize_inductiononlistwhen_AverCommon(uint8_t builtin) {
lean_object * res;
if (_G_initialized) return lean_io_result_mk_ok(lean_box(0));
_G_initialized = true;
lean_initialize_runtime_module();
res = initialize_Init(builtin);
if (lean_io_result_is_error(res)) return res;
lean_dec_ref(res);
res = initialize_Init(builtin);
if (lean_io_result_is_error(res)) return res;
lean_dec_ref(res);
lp_inductiononlistwhen_AverInt_beqByDecide = _init_lp_inductiononlistwhen_AverInt_beqByDecide();
lean_mark_persistent(lp_inductiononlistwhen_AverInt_beqByDecide);
return lean_io_result_mk_ok(lean_box(0));
}
#ifdef __cplusplus
}
#endif
