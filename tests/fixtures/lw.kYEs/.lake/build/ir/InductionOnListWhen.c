// Lean compiler output
// Module: InductionOnListWhen
// Imports: public import Init public meta import Init public import AverCommon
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
lean_object* lean_int_add(lean_object*, lean_object*);
uint8_t lean_int_dec_lt(lean_object*, lean_object*);
static lean_once_cell_t lp_inductiononlistwhen_InductionOnListWhen_allPos___closed__0_once = LEAN_ONCE_CELL_INITIALIZER;
static lean_object* lp_inductiononlistwhen_InductionOnListWhen_allPos___closed__0;
LEAN_EXPORT uint8_t lp_inductiononlistwhen_InductionOnListWhen_allPos(lean_object*);
LEAN_EXPORT lean_object* lp_inductiononlistwhen_InductionOnListWhen_allPos___boxed(lean_object*);
static lean_once_cell_t lp_inductiononlistwhen_InductionOnListWhen_len___closed__0_once = LEAN_ONCE_CELL_INITIALIZER;
static lean_object* lp_inductiononlistwhen_InductionOnListWhen_len___closed__0;
LEAN_EXPORT lean_object* lp_inductiononlistwhen_InductionOnListWhen_len(lean_object*);
LEAN_EXPORT lean_object* lp_inductiononlistwhen_InductionOnListWhen_len___boxed(lean_object*);
LEAN_EXPORT lean_object* lp_inductiononlistwhen_InductionOnListWhen_sum(lean_object*);
LEAN_EXPORT lean_object* lp_inductiononlistwhen_InductionOnListWhen_sum___boxed(lean_object*);
LEAN_EXPORT lean_object* lp_inductiononlistwhen_InductionOnListWhen_total(lean_object*);
LEAN_EXPORT lean_object* lp_inductiononlistwhen_InductionOnListWhen_total___boxed(lean_object*);
LEAN_EXPORT lean_object* lp_inductiononlistwhen___private_InductionOnListWhen_0__InductionOnListWhen_allPos_match__1_splitter___redArg(lean_object*, lean_object*, lean_object*);
LEAN_EXPORT lean_object* lp_inductiononlistwhen___private_InductionOnListWhen_0__InductionOnListWhen_allPos_match__1_splitter(lean_object*, lean_object*, lean_object*, lean_object*);
static lean_object* _init_lp_inductiononlistwhen_InductionOnListWhen_allPos___closed__0(void){
_start:
{
lean_object* v___x_1_; lean_object* v___x_2_; 
v___x_1_ = lean_unsigned_to_nat(0u);
v___x_2_ = lean_nat_to_int(v___x_1_);
return v___x_2_;
}
}
LEAN_EXPORT uint8_t lp_inductiononlistwhen_InductionOnListWhen_allPos(lean_object* v_xs_3_){
_start:
{
if (lean_obj_tag(v_xs_3_) == 0)
{
uint8_t v___x_4_; 
v___x_4_ = 1;
return v___x_4_;
}
else
{
lean_object* v_head_5_; lean_object* v_tail_6_; lean_object* v___x_7_; uint8_t v___x_8_; 
v_head_5_ = lean_ctor_get(v_xs_3_, 0);
v_tail_6_ = lean_ctor_get(v_xs_3_, 1);
v___x_7_ = lean_obj_once(&lp_inductiononlistwhen_InductionOnListWhen_allPos___closed__0, &lp_inductiononlistwhen_InductionOnListWhen_allPos___closed__0_once, _init_lp_inductiononlistwhen_InductionOnListWhen_allPos___closed__0);
v___x_8_ = lean_int_dec_lt(v___x_7_, v_head_5_);
if (v___x_8_ == 0)
{
return v___x_8_;
}
else
{
v_xs_3_ = v_tail_6_;
goto _start;
}
}
}
}
LEAN_EXPORT lean_object* lp_inductiononlistwhen_InductionOnListWhen_allPos___boxed(lean_object* v_xs_10_){
_start:
{
uint8_t v_res_11_; lean_object* v_r_12_; 
v_res_11_ = lp_inductiononlistwhen_InductionOnListWhen_allPos(v_xs_10_);
lean_dec(v_xs_10_);
v_r_12_ = lean_box(v_res_11_);
return v_r_12_;
}
}
static lean_object* _init_lp_inductiononlistwhen_InductionOnListWhen_len___closed__0(void){
_start:
{
lean_object* v___x_13_; lean_object* v___x_14_; 
v___x_13_ = lean_unsigned_to_nat(1u);
v___x_14_ = lean_nat_to_int(v___x_13_);
return v___x_14_;
}
}
LEAN_EXPORT lean_object* lp_inductiononlistwhen_InductionOnListWhen_len(lean_object* v_xs_15_){
_start:
{
if (lean_obj_tag(v_xs_15_) == 0)
{
lean_object* v___x_16_; 
v___x_16_ = lean_obj_once(&lp_inductiononlistwhen_InductionOnListWhen_allPos___closed__0, &lp_inductiononlistwhen_InductionOnListWhen_allPos___closed__0_once, _init_lp_inductiononlistwhen_InductionOnListWhen_allPos___closed__0);
return v___x_16_;
}
else
{
lean_object* v_tail_17_; lean_object* v___x_18_; lean_object* v___x_19_; lean_object* v___x_20_; 
v_tail_17_ = lean_ctor_get(v_xs_15_, 1);
v___x_18_ = lean_obj_once(&lp_inductiononlistwhen_InductionOnListWhen_len___closed__0, &lp_inductiononlistwhen_InductionOnListWhen_len___closed__0_once, _init_lp_inductiononlistwhen_InductionOnListWhen_len___closed__0);
v___x_19_ = lp_inductiononlistwhen_InductionOnListWhen_len(v_tail_17_);
v___x_20_ = lean_int_add(v___x_18_, v___x_19_);
lean_dec(v___x_19_);
return v___x_20_;
}
}
}
LEAN_EXPORT lean_object* lp_inductiononlistwhen_InductionOnListWhen_len___boxed(lean_object* v_xs_21_){
_start:
{
lean_object* v_res_22_; 
v_res_22_ = lp_inductiononlistwhen_InductionOnListWhen_len(v_xs_21_);
lean_dec(v_xs_21_);
return v_res_22_;
}
}
LEAN_EXPORT lean_object* lp_inductiononlistwhen_InductionOnListWhen_sum(lean_object* v_xs_23_){
_start:
{
if (lean_obj_tag(v_xs_23_) == 0)
{
lean_object* v___x_24_; 
v___x_24_ = lean_obj_once(&lp_inductiononlistwhen_InductionOnListWhen_allPos___closed__0, &lp_inductiononlistwhen_InductionOnListWhen_allPos___closed__0_once, _init_lp_inductiononlistwhen_InductionOnListWhen_allPos___closed__0);
return v___x_24_;
}
else
{
lean_object* v_head_25_; lean_object* v_tail_26_; lean_object* v___x_27_; lean_object* v___x_28_; 
v_head_25_ = lean_ctor_get(v_xs_23_, 0);
v_tail_26_ = lean_ctor_get(v_xs_23_, 1);
v___x_27_ = lp_inductiononlistwhen_InductionOnListWhen_sum(v_tail_26_);
v___x_28_ = lean_int_add(v_head_25_, v___x_27_);
lean_dec(v___x_27_);
return v___x_28_;
}
}
}
LEAN_EXPORT lean_object* lp_inductiononlistwhen_InductionOnListWhen_sum___boxed(lean_object* v_xs_29_){
_start:
{
lean_object* v_res_30_; 
v_res_30_ = lp_inductiononlistwhen_InductionOnListWhen_sum(v_xs_29_);
lean_dec(v_xs_29_);
return v_res_30_;
}
}
LEAN_EXPORT lean_object* lp_inductiononlistwhen_InductionOnListWhen_total(lean_object* v_xs_31_){
_start:
{
if (lean_obj_tag(v_xs_31_) == 0)
{
lean_object* v___x_32_; 
v___x_32_ = lean_obj_once(&lp_inductiononlistwhen_InductionOnListWhen_allPos___closed__0, &lp_inductiononlistwhen_InductionOnListWhen_allPos___closed__0_once, _init_lp_inductiononlistwhen_InductionOnListWhen_allPos___closed__0);
return v___x_32_;
}
else
{
lean_object* v_head_33_; lean_object* v_tail_34_; lean_object* v___x_35_; lean_object* v___x_36_; 
v_head_33_ = lean_ctor_get(v_xs_31_, 0);
v_tail_34_ = lean_ctor_get(v_xs_31_, 1);
v___x_35_ = lp_inductiononlistwhen_InductionOnListWhen_total(v_tail_34_);
v___x_36_ = lean_int_add(v_head_33_, v___x_35_);
lean_dec(v___x_35_);
return v___x_36_;
}
}
}
LEAN_EXPORT lean_object* lp_inductiononlistwhen_InductionOnListWhen_total___boxed(lean_object* v_xs_37_){
_start:
{
lean_object* v_res_38_; 
v_res_38_ = lp_inductiononlistwhen_InductionOnListWhen_total(v_xs_37_);
lean_dec(v_xs_37_);
return v_res_38_;
}
}
LEAN_EXPORT lean_object* lp_inductiononlistwhen___private_InductionOnListWhen_0__InductionOnListWhen_allPos_match__1_splitter___redArg(lean_object* v_xs_39_, lean_object* v_h__1_40_, lean_object* v_h__2_41_){
_start:
{
if (lean_obj_tag(v_xs_39_) == 0)
{
lean_object* v___x_42_; 
lean_dec(v_h__2_41_);
v___x_42_ = lean_apply_1(v_h__1_40_, lean_box(0));
return v___x_42_;
}
else
{
lean_object* v_head_43_; lean_object* v_tail_44_; lean_object* v___x_45_; 
lean_dec(v_h__1_40_);
v_head_43_ = lean_ctor_get(v_xs_39_, 0);
lean_inc(v_head_43_);
v_tail_44_ = lean_ctor_get(v_xs_39_, 1);
lean_inc(v_tail_44_);
lean_dec_ref_known(v_xs_39_, 2);
v___x_45_ = lean_apply_3(v_h__2_41_, v_head_43_, v_tail_44_, lean_box(0));
return v___x_45_;
}
}
}
LEAN_EXPORT lean_object* lp_inductiononlistwhen___private_InductionOnListWhen_0__InductionOnListWhen_allPos_match__1_splitter(lean_object* v_motive_46_, lean_object* v_xs_47_, lean_object* v_h__1_48_, lean_object* v_h__2_49_){
_start:
{
if (lean_obj_tag(v_xs_47_) == 0)
{
lean_object* v___x_50_; 
lean_dec(v_h__2_49_);
v___x_50_ = lean_apply_1(v_h__1_48_, lean_box(0));
return v___x_50_;
}
else
{
lean_object* v_head_51_; lean_object* v_tail_52_; lean_object* v___x_53_; 
lean_dec(v_h__1_48_);
v_head_51_ = lean_ctor_get(v_xs_47_, 0);
lean_inc(v_head_51_);
v_tail_52_ = lean_ctor_get(v_xs_47_, 1);
lean_inc(v_tail_52_);
lean_dec_ref_known(v_xs_47_, 2);
v___x_53_ = lean_apply_3(v_h__2_49_, v_head_51_, v_tail_52_, lean_box(0));
return v___x_53_;
}
}
}
lean_object* initialize_Init(uint8_t builtin);
lean_object* initialize_Init(uint8_t builtin);
lean_object* initialize_inductiononlistwhen_AverCommon(uint8_t builtin);
void lean_initialize_runtime_module();
static bool _G_initialized = false;
LEAN_EXPORT lean_object* initialize_inductiononlistwhen_InductionOnListWhen(uint8_t builtin) {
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
res = initialize_inductiononlistwhen_AverCommon(builtin);
if (lean_io_result_is_error(res)) return res;
lean_dec_ref(res);
return lean_io_result_mk_ok(lean_box(0));
}
#ifdef __cplusplus
}
#endif
