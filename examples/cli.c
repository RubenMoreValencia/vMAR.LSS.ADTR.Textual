#include "vmar_lss_adtr_textual/adtr_textual.h"
#include <stdio.h>
#include <string.h>
static void field(const char *s){putchar('"');for(;s&&*s;s++){if(*s=='"')putchar('"');putchar(*s);}putchar('"');}
static void cls(lss_atx_class c){field(c.type);putchar(',');field(c.phase);putchar(',');field(c.direction);putchar(',');field(c.intensity);putchar(',');field(c.regime);}
static const char *dest(const lss_udtmt_unit *u,size_t i){
 const lss_udtmt_relation *r=&u->relations[i];return r->destination==LSS_UDTMT_NONE?r->synthetic_destination:u->pln->lexical->items[r->destination].normalized;
}
int main(int argc,char **argv){
 if(argc==6&&!strcmp(argv[1],"--classify")){
  puts("type,phase,direction,intensity,regime");cls(lss_atx_classify(argv[2],argv[3],argv[4],argv[5]));putchar('\n');return 0;
 }
 if(argc!=4&&argc!=5){fprintf(stderr,"Uso: lss_atx_cli RECURSOS TEXTO PREGUNTA [--matrix]\n");return 2;}
 if(argc==5&&strcmp(argv[4],"--matrix")&&strcmp(argv[4],"--points"))return 2;
 lss_es_bundle *es=NULL;lss_lex_engine *lex=NULL;lss_pln_engine *pln=NULL;lss_pln_analysis *a=NULL;
 lss_udtmt_unit *d=NULL;lss_atx_unit *u=NULL;lss_es_error err;int rc=1;
 if(lss_es_load(argv[1],&es,&err)!=LSS_ES_OK){fprintf(stderr,"%s\n",err.message);return 1;}
 if(lss_lex_create(es,LSS_LEX_LEGACY_ES,&lex)||lss_pln_create(lex,es,&pln)||
    lss_pln_analyze(pln,argv[2],argv[3],&a)||lss_udtmt_create(argv[2],a,&d)||
    lss_atx_create(argv[2],"demo-document",d,&u))goto done;
 if(argc==5&&!strcmp(argv[4],"--points")){
  puts("point,type,role,frequency,first,last,weight");
  for(size_t i=0;i<lss_atx_point_count(u);i++){
   const lss_atx_point *q=lss_atx_point_at(u,i);field(q->label);putchar(',');field(q->type);putchar(',');field(q->role);
   printf(",%zu,",q->frequency);if(q->first!=LSS_UDTMT_NONE)printf("%zu",q->first+1);putchar(',');
   if(q->last!=LSS_UDTMT_NONE)printf("%zu",q->last+1);
   printf(",%.3f\n",q->weight);
  }
 }else if(argc==5){
  puts("origin,operator,destination,relation_type,type,phase,direction,intensity,regime,origin_pos,operator_pos,destination_pos");
  for(size_t j=0;j<lss_atx_transform_count(u);j++){
   const lss_atx_transform *t=lss_atx_transform_at(u,j);size_t i=t->relation_index;
   const lss_udtmt_relation *r=&d->relations[i];const lss_lex_result *v=a->lexical->items;
   field(v[r->origin].normalized);putchar(',');field(!strcmp(r->type,"modula")?"modula":v[r->operator_index].normalized);
   putchar(',');field(dest(d,i));putchar(',');field(r->type);putchar(',');cls(t->classification);
   printf(",%zu,%zu,",r->origin+1,r->operator_index+1);
   if(r->destination!=LSS_UDTMT_NONE)printf("%zu",r->destination+1);
   putchar('\n');
  }
 }else{
  const lss_atx_metrics *m=lss_atx_get_metrics(u);vmar_adtr_relation_summary n={0};
  if(vmar_adtr_network_summarize(lss_atx_network(u),&n)!=VMAR_ADTR_OK)goto done;
  puts("transformations,points,modulations,corrective,validations,traceability,stabilization,transformational,regime,native_nodes,native_edges,supported_arcs,intent,reading");
  printf("%zu,%zu,%zu,%zu,%zu,%.3f,%.3f,%.3f,",m->transformations,m->points,m->modulations,m->corrective,m->validations,m->traceability,m->stabilization,m->transformational);
  field(m->dominant_regime);printf(",%zu,%zu,%zu,",n.nodes,n.relations,n.supported_arcs);field(a->intent);putchar(',');field(lss_atx_reading(u));putchar('\n');
 }
 rc=0;
done:lss_atx_free(u);lss_udtmt_free(d);lss_pln_analysis_free(a);lss_pln_free(pln);lss_lex_free(lex);lss_es_free(es);return rc;
}
