#ifndef VMAR_LSS_ATX_ALCANCE_H
#define VMAR_LSS_ATX_ALCANCE_H
#include "vmar_lss_adtr_textual/adtr_textual.h"
#include "vmar_lss_pln/alcance.h"
#ifdef __cplusplus
extern "C" {
#endif
typedef enum { LSS_ATX_H15_MATCH, LSS_ATX_H15_QUALIFIED,
 LSS_ATX_H15_ABSTAIN, LSS_ATX_H15_MISMATCH } lss_atx_h15_reason;
typedef struct {
 size_t relation_index; int allow_unmarked,allow_qualified;
 lss_atx_h15_reason reason; lss_h15_result interpretation;
} lss_atx_h15_guard;
/* atx and udt must be from the same construction, with the same PLN analysis.
   Results borrow document_id from scope. This overlay leaves native ADTR intact. */
int lss_atx_h15_project(const lss_atx_unit *atx,const lss_udtmt_unit *udt,
 size_t transform_index,const lss_h15_result *scope,lss_atx_h15_guard *out);
#ifdef __cplusplus
}
#endif
#endif
