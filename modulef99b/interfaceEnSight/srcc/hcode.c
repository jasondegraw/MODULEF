#include "macro.h"
#include "eio.h"
#include "element.h"
#include "m_nopo.h"
#include "m_geom.h"

int nhcode;
t_element **hcode;

void Init_Hcode(int n) {
  nhcode = n;
  if (hcode) free(hcode);
}
void Nullify_Hcode() {
  register int i;
  if (hcode==NULL) allocate(hcode,t_element *,nhcode);

  for (i=0;i<nhcode;i++) hcode[i] = NULL;
}
void Stop_Hcode() {
  free(hcode);
}
int InList(t_element *elem) {
  t_element *elem0;
  int in,nno;
  int nomax;
  register int i,j;

  elem->prox2 = NULL;

  nno = ELEMENT[elem->type].nb_nodes;
  nomax = 0;
  for (i=0;i<nno;i++) if (elem->noeuds[i] > nomax) nomax = elem->noeuds[i];

  elem0 = hcode[nomax];
  if (elem0)
    do {
      in = 0;
      for (i=0;i<nno;i++)
	for (j=0;j<nno;j++)
	  if (elem->noeuds[i]==elem0->noeuds[j]) {in++; break;}
      if (in==nno) return 1;

      if (elem0->prox2) {elem0 = elem0->prox2;}
      else              {elem0->prox2 = elem; break;}
    } while (1==1);
  else
    hcode[nomax] = elem;
  return 0;
}
      
