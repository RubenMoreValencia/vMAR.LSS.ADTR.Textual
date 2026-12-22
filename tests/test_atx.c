#include "vmar_lss_adtr_textual/adtr_textual.h"
#include <stdio.h>
#include <string.h>
#define CHECK(x) do{if(!(x)){fprintf(stderr,"FAIL line %d: %s\n",__LINE__,#x);return 1;}}while(0)
int main(int argc,char **argv){
 CHECK(argc==2);
 CHECK(!strcmp(lss_atx_classify("evidencia","confirma","mejora","sostiene").type,"validacion"));
 CHECK(!strcmp(lss_atx_classify("riesgo","aumenta","estado","").type,"tension"));
 CHECK(!strcmp(lss_atx_classify("sistema","modula","estable","").type,"estabilizacion"));
 CHECK(!strcmp(lss_atx_classify("a","desconocido","b","causa_apoya").type,"causalidad"));
 lss_es_bundle *es=NULL;lss_lex_engine *lex=NULL;lss_pln_engine *p=NULL;lss_pln_analysis *a=NULL;
 lss_udtmt_unit *d=NULL;lss_atx_unit *u=NULL;lss_es_error err;
 CHECK(lss_es_load(argv[1],&es,&err)==LSS_ES_OK);
 CHECK(lss_lex_create(es,LSS_LEX_LEGACY_ES,&lex)==LSS_LEX_OK);
 CHECK(lss_pln_create(lex,es,&p)==LSS_PLN_OK);
 const char *text="La evidencia confirma la mejora del proceso.";
 CHECK(lss_pln_analyze(p,text,"¿Qué cambia en el texto?",&a)==LSS_PLN_OK);
 CHECK(lss_udtmt_create(text,a,&d)==LSS_UDTMT_OK);
 CHECK(lss_atx_create(text,"doc-1",d,&u)==LSS_ATX_OK);
 const lss_atx_metrics *m=lss_atx_get_metrics(u);CHECK(m->transformations==1&&m->points==2&&m->validations==1);
 CHECK(!strcmp(m->dominant_regime,"regimen_validacion"));
 vmar_adtr_relation_summary n;CHECK(vmar_adtr_network_summarize(lss_atx_network(u),&n)==VMAR_ADTR_OK);
 CHECK(n.nodes==a->lexical->count&&n.relations==1&&n.supported_arcs==0);
 vmar_adtr_trajectory_summary tr;
 CHECK(vmar_adtr_trajectory_summarize(vmar_adtr_archive_trajectory(lss_atx_archive(u)),&tr)==VMAR_ADTR_OK);
 CHECK(tr.matched==a->lexical->count);
 lss_atx_free(u);lss_udtmt_free(d);lss_pln_analysis_free(a);
 CHECK(lss_pln_analyze(p,"","",&a)==LSS_PLN_OK);
 CHECK(lss_udtmt_create("",a,&d)==LSS_UDTMT_OK);
 CHECK(lss_atx_create("","empty",d,&u)==LSS_ATX_OK);
 CHECK(!strcmp(lss_atx_get_metrics(u)->dominant_regime,"sin_regimen"));
 lss_atx_free(u);u=NULL;CHECK(lss_atx_create("","bad id",d,&u)==LSS_ATX_ARGUMENT&&u==NULL);
 lss_udtmt_free(d);lss_pln_analysis_free(a);lss_pln_free(p);lss_lex_free(lex);lss_es_free(es);
 puts("LSS-H07 contracts PASS");return 0;
}
