#include "macro.h"
#include "m_b.h"
#include "eio.h"
#include "underscore.h"
#define DEBUG 0

t_b *init_b(){
  t_b *b;
  allocate(b,t_b,1);
  b->t_ = init_b_();
  b->t0 = init_b0();
  b->t1 = init_b1();
  b->t2 = init_b2();
  b->t3 = init_b3();
  b->t4 = init_b4();
  return b;
}
void stop_b(t_b *b){
  stop_b_(b->t_); if (b->t_) free(b->t_);
  stop_b0(b->t0); if (b->t0) free(b->t0);
  stop_b1(b->t1); if (b->t1) free(b->t1);
  stop_b2(b->t2); if (b->t2) free(b->t2);
  stop_b3(b->t3); if (b->t3) free(b->t3);
  stop_b4(b->t4); if (b->t4) free(b->t4);
}
t_b *ReadB(char *nfb){
  t_b *b;
  int nval;
  int lfb;

  b = init_b();
  strcpy(b->nom,nfb);
  b->unit = 11;
  lfb = strlen(nfb);
  call(open_b)(b->nom,&lfb,&b->unit);

  call(lire_b_)(&b->unit,b->t_);
  call(lire_b0)(&b->unit,b->t0);

  if (DEBUG) printf("titre :%s\n"
		    "date  :%s\n"
		    "nom   :%s\n"
		    "type  :%s\n"
		    "niveau:%d etat %d\n"
		    "ntacm :%d\n",
		    b->t0->titre,
		    b->t0->date,
		    b->t0->nomcre,
		    b->t0->type_sd,
		    b->t0->niveau,b->t0->etat,
		    b->t0->ntacm);

  if (b->t0->ntacm>0) {
    call(lire_b1)(&b->unit,b->t1,&b->t0->ntacm);
  }
  call(lire_b2)(&b->unit,b->t2);
  if (DEBUG) printf("longueur %d\n"
		    "ntyp %d\n"
		    "nind %d\n"
		    "m1 %d\n"
		    "m2 %d\n"
		    "ncod %d\n"
		    "nbloc %d\n"
		    "noe %d\n"
		    "nbbloc %d\n"
		    "nd %d\n"
		    "ntdl %d\n"
		    "ncodsb %d\n",
		    b->t2->longueur,
		    b->t2->ntyp,
		    b->t2->nind,
		    b->t2->m1,
		    b->t2->m2,
		    b->t2->ncod,
		    b->t2->nbloc,
		    b->t2->noe,
		    b->t2->nbbloc,
		    b->t2->nd,
		    b->t2->ntdl,
		    b->t2->ncodsb);
		    
  call(lire_b3)(&b->unit,b->t3);

  nval = b->t2->m1* b->t2->m2 *b->t2->nbbloc;
  switch(b->t2->ntyp){
  case 1:
    allocate(b->t4->itab,int,nval);
    call(lire_b4)(&b->unit,&b->t4->longueur,b->t4->itab);
    break;
  case 2:
    allocate(b->t4->rtab,float,nval);
    call(lire_b4)(&b->unit,&b->t4->longueur,b->t4->rtab);
    break;
  case 3:
    allocate(b->t4->itab,int,nval);
    call(lire_b4)(&b->unit,&b->t4->longueur,b->t4->itab);
    break;
  case 4:
    allocate(b->t4->ctab,char,nval);
    call(lire_b4)(&b->unit,&b->t4->longueur,b->t4->ctab);
    break;
  case 5:
    allocate(b->t4->dtab,double,nval);
    call(lire_b4)(&b->unit,&b->t4->longueur,b->t4->dtab);
    break;
  default:;
  }
  call(close_b)(&b->unit);
  return b;
}

t_b_ *init_b_() {
  t_b_ *b_;
  allocate(b_,t_b_,1);
  return b_;
}
t_b0 *init_b0() {
  t_b0 *b0;
  allocate(b0,t_b0,1);
  return b0;
}
t_b1 *init_b1() {
  t_b1 *b1;
  allocate(b1,t_b1,1);
  b1->indice = NULL;
  b1->desc = NULL;
  b1->itab = NULL;
  b1->rtab = NULL;
  b1->dtab = NULL;
  b1->ctab = NULL;
  return b1;
}
t_b2 *init_b2() {
  t_b2 *b2;
  allocate(b2,t_b2,1);
  return b2;
}
t_b3 *init_b3() {
  t_b3 *b3;
  allocate(b3,t_b3,1);
  b3->indice = NULL;
  return b3;
}
t_b4 *init_b4() {
  t_b4 *b4;
  allocate(b4,t_b4,1);
  b4->itab = NULL;
  b4->rtab = NULL;
  b4->dtab = NULL;
  b4->ctab = NULL;
  return b4;
}
void stop_b_(t_b_ *b_) {}
void stop_b0(t_b0 *b0) {}
void stop_b1(t_b1 *b1) {
  if (b1->indice) free(b1->indice);
  if (b1->desc) free(b1->desc);
  if (b1->itab) free(b1->itab);
  if (b1->rtab) free(b1->rtab);
  if (b1->dtab) free(b1->dtab);
  if (b1->ctab) free(b1->ctab);
}
void stop_b2(t_b2 *b2) {}
void stop_b3(t_b3 *b3) {
  if (b3->indice) free(b3->indice);
}
void stop_b4(t_b4 *b4) {
  if (b4->itab) free(b4->itab);
  if (b4->rtab) free(b4->rtab);
  if (b4->dtab) free(b4->dtab);
  if (b4->ctab) free(b4->ctab);
}

    
