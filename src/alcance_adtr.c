#include "vmar_lss_adtr_textual/alcance_adtr.h"
#include <string.h>
int lss_atx_h15_project(const lss_atx_unit *atx,const lss_udtmt_unit *u,
 size_t index,const lss_h15_result *scope,lss_atx_h15_guard *out) {
 if(!out) return 0;
 memset(out,0,sizeof(*out));out->reason=LSS_ATX_H15_MISMATCH;
 if(!lss_atx_uses_udt(atx,u)||!u->pln||!u->pln->lexical||!scope||!scope->document_id) return 0;
 const lss_atx_transform *tr=lss_atx_transform_at(atx,index);
 if(!tr || tr->relation_index>=u->relation_count || !u->relations) return 0;
 const lss_udtmt_relation *r=&u->relations[tr->relation_index];
 const lss_lex_analysis *lex=u->pln->lexical;
 if(r->operator_index>=lex->count || scope->predicate!=r->operator_index ||
    !scope->evidence_count || scope->evidence[0].kind!=LSS_H15_E_PREDICATE ||
    scope->evidence[0].token!=r->operator_index ||
    scope->evidence[0].start!=lex->items[r->operator_index].start ||
    scope->evidence[0].end!=lex->items[r->operator_index].end) return 0;
 out->relation_index=tr->relation_index;out->interpretation=*scope;
 if(scope->decision==LSS_H15_PLAIN && scope->polarity==LSS_H15_UNMARKED &&
    scope->modality==LSS_H15_MODAL_NONE && !scope->issues && !scope->context) {
  out->allow_unmarked=out->allow_qualified=1;out->reason=LSS_ATX_H15_MATCH;
 } else if(scope->decision==LSS_H15_QUALIFIED && !scope->issues && !scope->context) {
  out->allow_qualified=1;out->reason=LSS_ATX_H15_QUALIFIED;
 } else out->reason=LSS_ATX_H15_ABSTAIN;
 return 1;
}
