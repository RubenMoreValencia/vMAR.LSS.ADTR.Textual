#ifndef VMAR_LSS_ADTR_TEXTUAL_H
#define VMAR_LSS_ADTR_TEXTUAL_H
#include "vmar_lss_udtmt/udtmt.h"
#include "vmar_adtr/trajectory_archive.h"
#include "vmar_adtr/relational_network.h"
#ifdef __cplusplus
extern "C" {
#endif
#define LSS_ATX_VERSION "0.1.0-h07"
#define LSS_ATX_ADTR_COMMIT "de009e82e6e8f947df1d2f54fe590f587e407a2e"
typedef struct {const char *type,*phase,*direction,*intensity,*regime;} lss_atx_class;
typedef struct {size_t relation_index; lss_atx_class classification;} lss_atx_transform;
typedef struct {const char *label,*type,*role;size_t frequency,first,last;double weight;} lss_atx_point;
typedef struct {size_t transformations,points,modulations,corrective,validations;
 double traceability,stabilization,transformational;const char *dominant_regime;} lss_atx_metrics;
typedef struct lss_atx_unit lss_atx_unit;
typedef enum {LSS_ATX_OK=0,LSS_ATX_ARGUMENT=1,LSS_ATX_MEMORY=2,LSS_ATX_NATIVE=3,LSS_ATX_LIMIT=4} lss_atx_status;
/* Input strings are UTF-8, already normalized by the lexical layer. Output labels
   are static. Null strings are interpreted as empty. */
lss_atx_class lss_atx_classify(const char *origin,const char *operator_name,const char *destination,const char *relation_type);
/* Unit borrows UDTMT. text must be the same original used for PLN. document_id
   must be nonempty printable ASCII, at most 200 bytes, unique per document.
   Archive and network are owned by the result. Maximum 256 tokens. */
lss_atx_status lss_atx_create(const char *text,const char *document_id,const lss_udtmt_unit *,lss_atx_unit **out);
void lss_atx_free(lss_atx_unit *);
/* Identity check for adapters consuming the original borrowed UDTMT unit. */
int lss_atx_uses_udt(const lss_atx_unit *,const lss_udtmt_unit *);
size_t lss_atx_transform_count(const lss_atx_unit *);
const lss_atx_transform *lss_atx_transform_at(const lss_atx_unit *,size_t);
size_t lss_atx_point_count(const lss_atx_unit *);
const lss_atx_point *lss_atx_point_at(const lss_atx_unit *,size_t);
const lss_atx_metrics *lss_atx_get_metrics(const lss_atx_unit *);
const char *lss_atx_reading(const lss_atx_unit *);
const vmar_adtr_archive *lss_atx_archive(const lss_atx_unit *);
const vmar_adtr_relational_network *lss_atx_network(const lss_atx_unit *);
#ifdef __cplusplus
}
#endif
#endif
