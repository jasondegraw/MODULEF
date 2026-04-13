#include "macro.h"
#include "m_nopo.h"
#include "eio.h"
#include "underscore.h"
#define DEBUG 0

t_nopo *init_nopo(){
  t_nopo *nopo;
  allocate(nopo,t_nopo,1);
  nopo->t  = init_nop ();
  nopo->t0 = init_nop0();
  nopo->t1 = init_nop1();
  nopo->t2 = init_nop2();
  nopo->t3 = init_nop3();
  nopo->t4 = init_nop4();
  nopo->t5 = init_nop5();
  return nopo;
}

void stop_nopo(t_nopo *nopo) {
  if (nopo->t)  { stop_nop (nopo->t);  free(nopo->t);}
  if (nopo->t0) { stop_nop0(nopo->t0); free(nopo->t0);}
  if (nopo->t1) { stop_nop1(nopo->t1); free(nopo->t1);}
  if (nopo->t2) { stop_nop2(nopo->t2); free(nopo->t2);}
  if (nopo->t3) { stop_nop3(nopo->t3); free(nopo->t3);}
  if (nopo->t4) { stop_nop4(nopo->t4); free(nopo->t4);}
  if (nopo->t5) { stop_nop5(nopo->t5); free(nopo->t5);}
}

t_nopo *ReadNopo(char *nfnopo) {
  t_nopo *nopo;
  int lfnopo;
  nopo = init_nopo();
  strcpy(nopo->nom,nfnopo);
  nopo->unit = 11;
  lfnopo = strlen(nfnopo);
  call(open_nopo)(nopo->nom,&lfnopo,&nopo->unit);
  call(lire_nop_)(&nopo->unit,nopo->t);
  call(lire_nop0)(&nopo->unit,nopo->t0);

  if (DEBUG) printf("titre:%s\n"
		    "date :%s\n"
		    "nom  :%s\n"
		    "type :%s\n",
		    nopo->t0->titre,
		    nopo->t0->date,
		    nopo->t0->nomcre,
		    nopo->t0->type_sd);

  if (nopo->t0->ntacm != 0) {
    call(lire_nop1)(&nopo->unit,nopo->t1,&nopo->t0->ntacm);
    /*print*,"nopo->t1 !"*/
  }
  call(lire_nop2)(&nopo->unit,nopo->t2);
  if(nopo->t2->nbegm !=0 || nopo->t->lnop3 !=0) {
    call(lire_nop3)(&nopo->unit,nopo->t3);
    /* print*,nopo->t3 */
  }
  allocate(nopo->t4->coor,float,nopo->t2->ndim*nopo->t2->np);
  call(lire_nop4)(&nopo->unit,&nopo->t4->longueur,nopo->t4->coor);
  allocate(nopo->t5->table,int,nopo->t2->lnop5);
  call(lire_nop5)(&nopo->unit,&nopo->t5->longueur,nopo->t5->table);
  call(close_nopo)(&nopo->unit);
  return nopo;
}


/* INITIALISATION */

t_nop *init_nop(){
  t_nop *nop;
  allocate(nop, t_nop, 1);
  return nop;
}
t_nop0 *init_nop0(){
  t_nop0 *nop0;
  allocate(nop0,t_nop0,1);
  return nop0;
}
t_nop1 *init_nop1(){
  t_nop1 *nop1;
  allocate(nop1,t_nop1,1);
  nop1->indice = NULL;
  nop1->desc = NULL;
  nop1->itab = NULL;
  nop1->rtab = NULL;
  nop1->dtab = NULL;
  nop1->ctab = NULL;
  return nop1;
}
t_nop2 *init_nop2(){
  t_nop2 *nop2;
  allocate(nop2,t_nop2,1);
  return nop2;
}
t_nop3 *init_nop3(){
  t_nop3 *nop3;
  allocate(nop3,t_nop3,1);
  return nop3;
}
t_nop4 *init_nop4(){
  t_nop4 *nop4;
  allocate(nop4,t_nop4,1);
  nop4->coor = NULL;
  return nop4;
}
t_nop5 *init_nop5(){
  t_nop5 *nop5;
  allocate(nop5,t_nop5,1);
  nop5->table = NULL;
  return nop5;
}

/* ARRET */

void stop_nop (t_nop  *nop ) {}
void stop_nop0(t_nop0 *nop0) {}
void stop_nop1(t_nop1 *nop1) {
  if (nop1->indice) free(nop1->indice);
  if (nop1->desc)   free(nop1->desc);
  if (nop1->itab)   free(nop1->itab);
  if (nop1->rtab)   free(nop1->rtab);
  if (nop1->dtab)   free(nop1->dtab);
  if (nop1->ctab)   free(nop1->ctab);
}
void stop_nop2(t_nop2 *nop2) {}
void stop_nop3(t_nop3 *nop3) {}
void stop_nop4(t_nop4 *nop4) {
  if (nop4->coor) free(nop4->coor);
}
void stop_nop5(t_nop5 *nop5) {
  if (nop5->table) free(nop5->table);
}
