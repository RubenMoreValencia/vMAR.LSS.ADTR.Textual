#include "vmar_lss_adtr_textual/adtr_textual.h"
#include <stdlib.h>
#include <string.h>
#include <stdio.h>
#include <math.h>
#include <stdint.h>
struct lss_atx_unit {
 const lss_udtmt_unit *udt;
 lss_atx_transform *transforms;size_t count;
 lss_atx_point *points;size_t point_count;
 lss_atx_metrics metrics;char *reading;
 vmar_adtr_archive *archive;vmar_adtr_relational_network *network;
};
static const char *nz(const char *s){return s?s:"";}
static int eq(const char *a,const char *b){return !strcmp(nz(a),nz(b));}
static int in(const char *s,const char *list){
 s=nz(s);size_t n=strlen(s);
 while(*list){const char *e=strchr(list,'|');size_t k=e?(size_t)(e-list):strlen(list);
  if(k==n&&!memcmp(s,list,n))return 1;
  if(!e)break;
  list=e+1;
 }return 0;
}
static int contains(const char *s,const char *pattern){
 s=nz(s);while(*pattern){const char *e=strchr(pattern,'|');size_t n=e?(size_t)(e-pattern):strlen(pattern);
  for(const char *p=s;*p;p++)if(!strncmp(p,pattern,n))return 1;
  if(!e)break;
  pattern=e+1;
 }return 0;
}
#define CLASS(t,p,d,i,r) (lss_atx_class){t,p,d,i,r}
lss_atx_class lss_atx_classify(const char *o,const char *op,const char *d,const char *rt){
 if(in(op,"aumenta|incrementa|eleva|intensifica")){
  int tension=contains(o,"perdida|riesgo|error|falla|degradacion");
  return CLASS(tension?"tension":"incremento","problematizacion","ascendente","media","regimen_tension");
 }
 if(in(op,"falla|colapsa|fracasa"))return CLASS("degradacion","degradacion","critica","alta","regimen_falla");
 if(in(op,"activa|organiza|inicia|desencadena"))return CLASS("activacion","activacion_correctiva","activadora","media","regimen_activacion");
 if(in(op,"reduce|disminuye|mitiga|baja"))return CLASS("reduccion","transformacion_operativa","descendente","media","regimen_transformacion");
 if(in(op,"mejora|optimiza|fortalece"))return CLASS("mejora","mejora","positiva","media","regimen_transformacion");
 if(in(op,"confirma|muestra|evidencia|sostiene|valida"))return CLASS("validacion","validacion","confirmatoria","media","regimen_validacion");
 if(in(op,"modula|califica|caracteriza")){
  int stable=in(d,"estable|sostenida|positivo|consolidada");
  return CLASS(stable?"estabilizacion":"cualificacion",stable?"estabilizacion":"modulacion","moduladora","baja",stable?"regimen_estabilizacion":"regimen_relacional");
 }
 if(in(op,"persiste|permanece|continua"))return CLASS("persistencia","persistencia","conservadora","media","regimen_relacional");
 if(in(op,"altera|perturba|afecta"))return CLASS("alteracion","tension_transformacional","perturbadora","media","regimen_tension");
 if(eq(rt,"causa_apoya"))return CLASS("causalidad","problematizacion","causal","media","regimen_relacional");
 return CLASS("relacion_transformacional","relacionamiento","neutra","media","regimen_relacional");
}
static const char *opname(const lss_udtmt_unit *u,size_t i){
 const lss_udtmt_relation *r=&u->relations[i];
 return eq(r->type,"modula")?"modula":u->pln->lexical->items[r->operator_index].normalized;
}
static const char *destination(const lss_udtmt_unit *u,size_t i){
 const lss_udtmt_relation *r=&u->relations[i];
 return r->destination==LSS_UDTMT_NONE?nz(r->synthetic_destination):u->pln->lexical->items[r->destination].normalized;
}
static const char *origin(const lss_udtmt_unit *u,size_t i){return u->pln->lexical->items[u->relations[i].origin].normalized;}
static void point_kind(lss_atx_point *p,int mod){
 const char *v=p->label;
 if(in(v,"evidencia|dato|datos|fuente|indicador|informe")){p->type="soporte";p->role="origen_validacion";}
 else if(contains(v,"estado_falla|falla|error|perdida|riesgo|degradacion")){p->type="estado_problema";p->role="condicion_critica";}
 else if(in(v,"revision|ajuste|intervencion|estrategia|accion")){p->type="accion_o_recurso";p->role="transformador";}
 else if(in(v,"transformacion|mejora|trayectoria|aprendizaje|cambio")){p->type="proceso_transformacional";p->role="destino_transformacional";}
 else if(in(v,"estable|nueva|positivo|sostenida|emergente")){p->type="modulador";p->role="cualidad";}
 else if(mod){p->type="punto_modulado";p->role="referencia_modulable";}
 else {p->type="referente_textual";p->role="referencia";}
 double extra=eq(p->type,"soporte")||eq(p->type,"proceso_transformacional")?0.5:
  eq(p->type,"estado_problema")||eq(p->type,"accion_o_recurso")?0.4:
  eq(p->type,"modulador")||eq(p->type,"punto_modulado")?0.2:0;
 p->weight=floor((1+log1p((double)p->frequency)+extra)*1000+0.5)/1000;
}
static int add_point(lss_atx_unit *a,const char *label,size_t pos){
 if(!*nz(label))return 1;
 size_t i=0;for(;i<a->point_count;i++)if(eq(a->points[i].label,label))break;
 if(i==a->point_count){a->points[i].label=label;a->points[i].first=a->points[i].last=pos;a->point_count++;}
 lss_atx_point *p=&a->points[i];p->frequency++;
 if(pos!=LSS_UDTMT_NONE){if(p->first==LSS_UDTMT_NONE||pos<p->first)p->first=pos;if(p->last==LSS_UDTMT_NONE||pos>p->last)p->last=pos;}
 return 1;
}
static int modulated(const lss_udtmt_unit *u,const char *label){
 for(size_t i=0;i<u->relation_count;i++)if(eq(opname(u,i),"modula")&&(eq(origin(u,i),label)||eq(destination(u,i),label)))return 1;
 return 0;
}
static double round3(double x){return floor(x*1000+0.5)/1000;}
static int append(char **buf,size_t *len,size_t *cap,const char *s){
 size_t n=strlen(s);if(n>SIZE_MAX-*len-1)return 0;
 if(*len+n+1>*cap){size_t need=*len+n+1;char *p=realloc(*buf,need);if(!p)return 0;*buf=p;*cap=need;}
 memcpy(*buf+*len,s,n+1);*len+=n;return 1;
}
static int readout(lss_atx_unit *u){
 size_t len=0,cap=1;char *b=calloc(1,1);if(!b)return 0;
 if(!u->count){if(!append(&b,&len,&cap,"No se identificaron transformaciones ADTR textuales.")){free(b);return 0;}u->reading=b;return 1;}
 const lss_udtmt_unit *d=u->udt;
 const char *intro="El texto presenta una trayectoria ADTR con regimen dominante: ";
 if(!append(&b,&len,&cap,intro)||!append(&b,&len,&cap,u->metrics.dominant_regime)||!append(&b,&len,&cap,". La intencion interpretativa se orienta a: ")||
    !append(&b,&len,&cap,d->pln->intent)||!append(&b,&len,&cap,"."))goto fail;
 const char *types[]={"tension|incremento|causalidad","degradacion","activacion","reduccion|mejora","validacion","estabilizacion"};
 const char *labels[]={" La lectura inicia con una tension o problematizacion: "," Luego se identifica una degradacion o condicion critica: ",
 " Despues aparece una respuesta correctiva o activadora: "," En la fase operativa, el texto expresa cambio transformacional: ",
 " La evidencia cumple una funcion de validacion: "," El cierre de la trayectoria se interpreta como estabilizacion: "};
 for(size_t g=0;g<6;g++){
  const lss_atx_transform *first=NULL,*second=NULL;
  if(g==3){
   for(size_t i=0;i<u->count;i++)if(eq(u->transforms[i].classification.type,"reduccion")){first=&u->transforms[i];break;}
   for(size_t i=0;i<u->count;i++)if(eq(u->transforms[i].classification.type,"mejora")){
    if(first)second=&u->transforms[i];else first=&u->transforms[i];break;
   }
  }else for(size_t i=0;i<u->count;i++)if(in(u->transforms[i].classification.type,types[g])){first=&u->transforms[i];break;}
  if(!first)continue;
  if(!append(&b,&len,&cap,labels[g]))goto fail;
  size_t ids[2]={first->relation_index,second?second->relation_index:LSS_UDTMT_NONE};
  for(size_t k=0;k<2;k++)if(ids[k]!=LSS_UDTMT_NONE){size_t i=ids[k];
   if(k&&!append(&b,&len,&cap,"; "))goto fail;
   if(!append(&b,&len,&cap,origin(d,i))||!append(&b,&len,&cap," ")||!append(&b,&len,&cap,opname(d,i))||
      !append(&b,&len,&cap," ")||!append(&b,&len,&cap,destination(d,i)))goto fail;
  }
  if(!append(&b,&len,&cap,"."))goto fail;
 }
 if(!append(&b,&len,&cap," Las fases observadas son: "))goto fail;
 int first=1;
 for(size_t i=0;i<u->count;i++){
  const char *phase=u->transforms[i].classification.phase;int dup=0;
  for(size_t j=0;j<i;j++)if(eq(phase,u->transforms[j].classification.phase))dup=1;
  if(!dup){if(!first&&!append(&b,&len,&cap," -> "))goto fail;if(!append(&b,&len,&cap,phase))goto fail;first=0;}
 }
 if(!append(&b,&len,&cap,". Relaciones transformacionales principales: "))goto fail;
 for(size_t k=0;k<u->count;k++){
  size_t i=u->transforms[k].relation_index;
  if(k&&!append(&b,&len,&cap," | "))goto fail;
  if(!append(&b,&len,&cap,origin(d,i))||!append(&b,&len,&cap," --")||!append(&b,&len,&cap,opname(d,i))||
     !append(&b,&len,&cap,"--> ")||!append(&b,&len,&cap,destination(d,i)))goto fail;
 }
 if(!append(&b,&len,&cap,"."))goto fail;
 u->reading=b;return 1;
fail:free(b);return 0;
}
static int id_ok(const char *id){
 if(!id||!*id||strlen(id)>200)return 0;
 for(const unsigned char *p=(const unsigned char*)id;*p;p++)if(*p<33||*p>126)return 0;
 return 1;
}
static int native_build(lss_atx_unit *u,const char *text,const char *doc){
 const lss_udtmt_unit *d=u->udt;const lss_lex_result *v=d->pln->lexical->items;
 if(vmar_adtr_archive_create(&u->archive)!=VMAR_ADTR_OK||vmar_adtr_network_create(&u->network)!=VMAR_ADTR_OK)return 0;
 for(size_t i=0;i<d->token_count;i++){
  char id[32],hash[65],coord[32];snprintf(id,sizeof id,"t%zu",i+1);snprintf(coord,sizeof coord,"token:%zu",i+1);
  size_t len=v[i].end-v[i].start;
  if(vmar_adtr_sha256(text+v[i].start,len,hash)!=VMAR_ADTR_OK)return 0;
  vmar_adtr_observation o={0};
  o.record_id=id;o.namespace_id=doc;o.point_id=id;o.object_id=doc;o.run_id="lss-h07";
  o.context="textual";o.representation="token";o.role=*nz(v[i].role)?v[i].role:"sin_rol";
  o.function=*nz(v[i].category)?v[i].category:"sin_categoria";
  o.nature=*nz(v[i].semantic_type)?v[i].semantic_type:"sin_tipo";
  o.kind=VMAR_ADTR_RECORD_EVENT;o.coordinate_kind=VMAR_ADTR_COORD_EVENT;o.coordinate_label=coord;
  o.schema="lss.token.v1";o.unit="";o.source="vMAR.LSS.UDTMT";o.route="PLN/UDTMT/ADTR.Textual";
  o.artifact=doc;o.justification="original UTF-8 token span";o.sha256=hash;
  if(vmar_adtr_archive_append(u->archive,&o,"",VMAR_ADTR_ARTIFACT_REQUIRED)!=VMAR_ADTR_OK||
     vmar_adtr_archive_verify(u->archive,id,"vMAR.LSS.ADTR.Textual","token_bytes",text+v[i].start,len)!=VMAR_ADTR_OK||
     vmar_adtr_network_add_node(u->network,id,doc,u->archive,id)!=VMAR_ADTR_OK)return 0;
 }
 size_t edge_index=0;
 for(size_t i=0;i<d->relation_count;i++){
  const lss_udtmt_relation *r=&d->relations[i];if(r->destination==LSS_UDTMT_NONE)continue;
  char id[32];snprintf(id,sizeof id,"r%zu",i+1);
  vmar_adtr_relation_kind k=eq(r->type,"transforma")?VMAR_ADTR_REL_TRANSFORMATION:
   eq(r->type,"causa_apoya")?VMAR_ADTR_REL_CAUSAL:
   eq(r->type,"modula")?VMAR_ADTR_REL_FUNCTIONAL:VMAR_ADTR_REL_ASSOCIATION;
  if(vmar_adtr_network_add_relation(u->network,id,r->origin,r->destination,k,1,"textual_claim","udtmt_local_v1",0,0)!=VMAR_ADTR_OK)return 0;
  /* Byte integrity is not semantic support. The claim remains unresolved. */
  if(vmar_adtr_network_add_evidence(u->network,id,edge_index++,doc,u->archive,r->operator_index,
     VMAR_ADTR_EVIDENCE_UNRESOLVED,"operator span integrity only; semantic support unverified")!=VMAR_ADTR_OK)return 0;
 }
 return 1;
}
static const char *dominant(const lss_atx_unit *u){
 if(!u->count)return "sin_regimen";
 const char *names[]={"regimen_activacion","regimen_estabilizacion","regimen_falla","regimen_relacional",
 "regimen_tension","regimen_transformacion","regimen_validacion"};
 size_t count[7]={0};for(size_t i=0;i<u->count;i++)for(size_t j=0;j<7;j++)
  if(eq(u->transforms[i].classification.regime,names[j]))count[j]++;
 if(count[6]&&count[1])return "transformacion_estabilizada";
 if(count[5]&&count[6])return "transformacion_validada";
 if(count[2]&&count[5])return "correccion_transformacional";
 size_t best=0;for(size_t i=1;i<7;i++)if(count[i]>count[best])best=i;
 return names[best];
}
lss_atx_status lss_atx_create(const char *text,const char *doc,const lss_udtmt_unit *d,lss_atx_unit **out){
 if(!out)return LSS_ATX_ARGUMENT;
 *out=NULL;if(!text||!id_ok(doc)||!d||!d->pln||!d->pln->lexical)return LSS_ATX_ARGUMENT;
 if(d->token_count>VMAR_ADTR_RELATIONAL_MAX_NODES||d->relation_count>VMAR_ADTR_RELATIONAL_MAX_EDGES)return LSS_ATX_LIMIT;
 size_t n=d->token_count,m=d->relation_count,len=strlen(text);
 for(size_t i=0;i<n;i++){const lss_lex_result *v=&d->pln->lexical->items[i];if(v->start>v->end||v->end>len)return LSS_ATX_ARGUMENT;}
 for(size_t i=0;i<m;i++){const lss_udtmt_relation *r=&d->relations[i];
  if(r->origin>=n||r->operator_index>=n||(r->destination!=LSS_UDTMT_NONE&&r->destination>=n))return LSS_ATX_ARGUMENT;}
 lss_atx_unit *u=calloc(1,sizeof *u);if(!u)return LSS_ATX_MEMORY;u->udt=d;
 u->transforms=calloc(m?m:1,sizeof *u->transforms);u->points=calloc(m?2*m:1,sizeof *u->points);
 if(!u->transforms||!u->points){lss_atx_free(u);return LSS_ATX_MEMORY;}
 /* R orders the transformation trajectory by origin and operator positions. */
 for(size_t i=0;i<m;i++){
  lss_atx_transform t={i,lss_atx_classify(origin(d,i),opname(d,i),destination(d,i),d->relations[i].type)};
  size_t j=u->count;
  while(j){const lss_udtmt_relation *prev=&d->relations[u->transforms[j-1].relation_index],*cur=&d->relations[i];
   if(prev->origin<cur->origin||(prev->origin==cur->origin&&prev->operator_index<=cur->operator_index))break;
   u->transforms[j]=u->transforms[j-1];j--;
  }
  u->transforms[j]=t;u->count++;
 }
 for(size_t i=0;i<m;i++)add_point(u,origin(d,i),d->relations[i].origin);
 for(size_t i=0;i<m;i++)add_point(u,destination(d,i),d->relations[i].destination);
 for(size_t i=0;i<u->point_count;i++)point_kind(&u->points[i],modulated(d,u->points[i].label));
 lss_atx_metrics *x=&u->metrics;x->transformations=m;x->points=u->point_count;
 size_t ev=0,stable=0,transform=0;
 for(size_t i=0;i<m;i++){
  const char *t=u->transforms[i].classification.type;
  x->modulations+=in(t,"cualificacion|estabilizacion");
  x->corrective+=in(t,"activacion|reduccion|mejora");
  x->validations+=eq(t,"validacion");stable+=eq(t,"estabilizacion");
  transform+=in(t,"activacion|reduccion|mejora|validacion|estabilizacion");
  ev+=*nz(d->relations[i].type)!=0; /* UDT emits an evidence interval for each relation. */
 }
 if(m){x->traceability=round3((double)ev/m);x->stabilization=round3((double)stable/m);x->transformational=round3((double)transform/m);}
 x->dominant_regime=dominant(u);
 if(!readout(u)){lss_atx_free(u);return LSS_ATX_MEMORY;}
 if(!native_build(u,text,doc)){lss_atx_free(u);return LSS_ATX_NATIVE;}
 *out=u;return LSS_ATX_OK;
}
void lss_atx_free(lss_atx_unit *u){
 if(!u)return;
 free(u->transforms);free(u->points);free(u->reading);
 vmar_adtr_network_release(u->network);vmar_adtr_archive_release(u->archive);free(u);
}
size_t lss_atx_transform_count(const lss_atx_unit *u){return u?u->count:0;}
const lss_atx_transform *lss_atx_transform_at(const lss_atx_unit *u,size_t i){return u&&i<u->count?&u->transforms[i]:NULL;}
size_t lss_atx_point_count(const lss_atx_unit *u){return u?u->point_count:0;}
const lss_atx_point *lss_atx_point_at(const lss_atx_unit *u,size_t i){return u&&i<u->point_count?&u->points[i]:NULL;}
const lss_atx_metrics *lss_atx_get_metrics(const lss_atx_unit *u){return u?&u->metrics:NULL;}
const char *lss_atx_reading(const lss_atx_unit *u){return u?u->reading:NULL;}
const vmar_adtr_archive *lss_atx_archive(const lss_atx_unit *u){return u?u->archive:NULL;}
const vmar_adtr_relational_network *lss_atx_network(const lss_atx_unit *u){return u?u->network:NULL;}

int lss_atx_uses_udt(const lss_atx_unit *atx,const lss_udtmt_unit *udt) {
 return atx && udt && atx->udt==udt;
}
