#include "macro.h"
#include "eio.h"
#include "element.h"
#include "m_geom.h"

#define DEBUG 0
#define IMPRESSION 1

typedef struct { /* TETE DE CHAINE */
  int ne;           /* NOMBRE DE MAILLONS */
  int type;
  t_element *elem0; /* MAILLON DE TETE */
} t_caput;


typedef struct{
  int nb_ref;
  int *ref;
  t_caput *caput;
} t_elem_part;

typedef struct{
  int nb_ElemsParts;
  int nb_FacesParts;
  int nb_EdgesParts;
  t_elem_part *ElemsParts;
  t_elem_part *FacesParts;
  t_elem_part *EdgesParts;
} t_domain_part;

static t_domain *LinkSd(t_domain *Domain,
			int *nb_sd, int **liste_sd,
			int sdParts);

static t_elem_part *LinkParts(t_element *elem, int refParts);

static Part *CollectPart(t_caput *lk_part);
static ElementSet *CollectElementSet(t_caput *caput);

static int DefineParts(t_element *elem, int **ListRef);

static void PrintDomainParts(t_domain_part *Sd, int nb_sd, int *liste_sd,
			     int sdParts);
/* 
************************************************************************** 
          CREATION DE GEOM A PARTIR DE DOMAIN
**************************************************************************
*/
Geometry *GeomDomain(char *descrip1,
		     char *descrip2,
		     int nodeID,
		     int elemID,
		     Coords *coords,
		     t_domain *Domain,
		     int sdParts,
		     int refParts,
		     int npmax) {
/* 
**************************************************************************
NB: TOUS LES ARGUMENTS SONT DES ENTREES
**************************************************************************
*/
  Geometry  *geom;

  Part      **parts;
  t_domain  *Subdomains;

  t_domain_part *Sd;
  int nb_sd;
  int *liste_sd;

  register int i,k,ipart,type;
  
  allocate(geom,Geometry,1);

  geom->descrip1 = descrip1;
  geom->descrip2 = descrip2;

  geom->nodeID   = ID_ASSIGN;
  geom->elemID   = ID_ASSIGN;

  geom->coords   = coords;

  Subdomains = LinkSd(Domain,&nb_sd,&liste_sd,sdParts);

  allocate(Sd,t_domain_part,nb_sd);

  geom->numparts = 0;
  for (k=0;k<nb_sd;k++) {
    if (DEBUG) puts("LinkParts...");
    Sd[k].ElemsParts = LinkParts(Subdomains[k].elem0, 0);
    if (sdParts) {
      allocate(Sd[k].ElemsParts->ref,int,1);
      Sd[k].ElemsParts->ref[0] = liste_sd[k];
    }
    if (DEBUG) puts("LinkParts.");
    if (DEBUG) puts("LinkParts...");
    Sd[k].FacesParts = LinkParts(Subdomains[k].face0, refParts);
    if (DEBUG) puts("LinkParts.");
    if (DEBUG) puts("LinkParts...");
    Sd[k].EdgesParts = LinkParts(Subdomains[k].edge0, refParts);
    if (DEBUG) puts("LinkParts.");
    geom->numparts +=
      Sd[k].ElemsParts->nb_ref +
      Sd[k].FacesParts->nb_ref +
      Sd[k].EdgesParts->nb_ref ;
  }

  if (DEBUG&&IMPRESSION) PrintDomainParts(Sd, nb_sd, liste_sd, sdParts);

  Init_Hcode(npmax+1);

  allocate(geom->parts,Part *,geom->numparts);

  parts = geom->parts;
  ipart = 0;

  for (k=0;k<nb_sd;k++)
    for (i=0;i<Sd[k].ElemsParts->nb_ref;i++){
      if (DEBUG) printf("CollectPart %d\n",ipart+1);
      parts[ipart] = CollectPart(&Sd[k].ElemsParts->caput[i*MAXELEMTYPES]);
      allocate(parts[ipart]->descrip,char,32);
      if (sdParts)
	sprintf(parts[ipart]->descrip,
		"Subdomain %d\0",
		Sd[k].ElemsParts->ref[i]);
      else
	sprintf(parts[ipart]->descrip,
		"Whole domain\0");
      if (DEBUG) puts(parts[ipart]->descrip);
      if (DEBUG) puts(" ... done");
      ipart++;
    }
  for (k=0;k<nb_sd;k++)
    for (i=0;i<Sd[k].FacesParts->nb_ref;i++) {
      if (DEBUG) printf("CollectPart %d\n",ipart+1);
      parts[ipart] = CollectPart(&Sd[k].FacesParts->caput[i*MAXELEMTYPES]);
      allocate(parts[ipart]->descrip,char,32);
      if (sdParts)
	sprintf(parts[ipart]->descrip,
		"Subdomain %d, faces ref. %d\0",
		liste_sd[k],
		Sd[k].FacesParts->ref[i]);
      else
	sprintf(parts[ipart]->descrip,
		"Faces ref. %d\0",
		Sd[k].FacesParts->ref[i]);
      if (DEBUG) puts(parts[ipart]->descrip);
      if (DEBUG) puts(" ... done");
      ipart++;
    }
  for (k=0;k<nb_sd;k++)
    for (i=0;i<Sd[k].EdgesParts->nb_ref;i++){
      if (DEBUG) printf("CollectPart %d\n",ipart+1);
      parts[ipart] = CollectPart(&Sd[k].EdgesParts->caput[i*MAXELEMTYPES]);
      allocate(parts[ipart]->descrip,char,32);
      if (sdParts)
	sprintf(parts[ipart]->descrip,
		"Subdomain %d, edges ref. %d\0",
		liste_sd[k],
		Sd[k].EdgesParts->ref[i]);
      else
	sprintf(parts[ipart]->descrip,
		"Edges ref. %d\0",
		Sd[k].EdgesParts->ref[i]);
      if (DEBUG) puts(parts[ipart]->descrip);
      if (DEBUG) puts(" ... done");
      ipart++;
    }

  if (IMPRESSION) PrintDomainParts(Sd, nb_sd, liste_sd, sdParts);
  return geom;
}
/* 
************************************************************************** 
          CHAINAGE DES ELEMENTS PAR SOUS-DOMAINE
************************************************************************** 
*/

t_domain *LinkSd(t_domain *Domain,
		 int *nb_sd, int **liste_sd,
		 int sdParts) {
/* 
**************************************************************************
SORTIES
- nb_sd    : NOMBRE DE SOUS-DOMAINES 
- liste_sd : LISTE DES NUMEROS DE SOUS-DOMAINES DANS L'ORDRE CROISSANT
- LinkSd   : POINTEUR SUR LE TABLEAU DES SOUS-DOMAINES
**************************************************************************
*/

  t_domain *Subdomains;
  t_domain *subdomain;

  t_element *elem,*elem1;
  t_element *face,*face1;
  t_element *edge,*edge1;

  register int i;

  if (sdParts==0) {
    *nb_sd = 1;
    *liste_sd = NULL;
    return Domain;
  }

  /* compactage des references */
  if (DEBUG) puts("DefineParts...");
  *nb_sd = DefineParts(Domain->elem0,liste_sd);
  if (DEBUG) puts("DefineParts.");

  allocate(Subdomains,t_domain,*nb_sd);

  if (DEBUG) printf("Nb of subdomains : %d\n",*nb_sd);

  for (i=0;i<*nb_sd;i++) {
    Subdomains[i].nb_elems = 0;
    Subdomains[i].nb_faces = 0;
    Subdomains[i].nb_edges = 0;
    Subdomains[i].elem0 = NULL;
    Subdomains[i].face0 = NULL;
    Subdomains[i].edge0 = NULL;
  }

  if (Domain->elem0) {
    elem = Domain->elem0;
    do {
      subdomain = &Subdomains[elem->ref];
      subdomain->nb_elems++;
      elem1            = elem->prox;
      elem->prox       = subdomain->elem0;
      subdomain->elem0 = elem;
    } while ((elem=elem1));
  }
  if (Domain->face0) {
    face = Domain->face0;
    do {
      subdomain = &Subdomains[face->prox2->ref];
      subdomain->nb_faces++;
      face1            = face->prox;
      face->prox       = subdomain->face0;
      subdomain->face0 = face;
    } while ((face=face1));
  }
  if (Domain->edge0) {
    edge = Domain->edge0;
    do {
      subdomain = &Subdomains[edge->prox2->ref];
      subdomain->nb_edges++;
      edge1            = edge->prox;
      edge->prox       = subdomain->edge0;
      subdomain->edge0 = edge;
    } while ((edge=edge1));
  }

  return Subdomains;
  
}
t_elem_part *LinkParts(t_element *elem0, int refParts) {

  t_elem_part *elemPart;

  t_element   *elem,*elem1;

  t_caput *lk_part;
  t_caput *caput;

  int *liste_ref;

  register int i,ie,type;
  int nb_parts;

  if (refParts) {
    if (DEBUG) puts("DefineParts...");
    /* compactage des references */
    nb_parts = DefineParts(elem0,&liste_ref);
    if (DEBUG) puts("DefineParts.");
  }
  else {
    nb_parts = 1;
    liste_ref = NULL;
  }

  if (DEBUG) printf("Nb of Parts : %d\n",nb_parts);

  allocate(lk_part,t_caput,MAXELEMTYPES*nb_parts);

  for (i=0;i<nb_parts;i++)
    for (type=0;type<MAXELEMTYPES;type++) {
      lk_part[i*MAXELEMTYPES+type].ne    = 0;
      lk_part[i*MAXELEMTYPES+type].type  = type;
      lk_part[i*MAXELEMTYPES+type].elem0 = NULL;
    }
  elem = elem0;
  if (refParts)
    while (elem) {
      caput    = &lk_part[elem->ref*MAXELEMTYPES+elem->type];
      caput->ne ++;
      elem1         = elem->prox;
      elem->prox    = caput->elem0;
      caput->elem0  = elem;
      elem = elem1;
      }
  else
    while (elem) {
      caput    = &lk_part[elem->type];
      caput->ne ++;
      elem1         = elem->prox;
      elem->prox    = caput->elem0;
      caput->elem0  = elem;
      elem = elem1;
    }

  allocate(elemPart,t_elem_part,1);

  elemPart->nb_ref = nb_parts;
  elemPart->ref    = liste_ref;
  elemPart->caput  = lk_part;

  return elemPart;
}

/* 
************************************************************************** 
           CONSTRUCTION DES SOUS-PARTIES DE GEOM A PARTIR DU CHAINAGE
************************************************************************** 
*/
Part *CollectPart(t_caput *lk_part){

  Part *part;
  t_element *element;

  register int i,iset,type;

  allocate(part,Part,1);

  iset = 0;
  for (type=0;type<MAXELEMTYPES;type++) if (lk_part[type].elem0) iset ++;

  part->numelemsets = iset;
  allocate(part->elemSets,ElementSet *,iset);

  iset = 0;
  for (type=0;type<MAXELEMTYPES;type++) if (lk_part[type].elem0) 
    part->elemSets[iset++] = CollectElementSet(&lk_part[type]);

  return part;
}
static ElementSet *CollectElementSet(t_caput *caput) {
  
  ElementSet *elemSets=NULL;
  t_element *element;
  t_element *elem0;
  int ne,nno;
  register int i,k,iset,type;
  
  Nullify_Hcode();

  element = caput->elem0;
  elem0   = element;

  while (element) {
    if (InList(element)) {
      elem0->prox = element->prox;
      caput->ne--;
    }
    else
      elem0 = element;
    element = element->prox;
  }

  element = caput->elem0;
  if (element) {
    ne      = caput->ne;
    nno     = ELEMENT[caput->type].nb_nodes;
    if (DEBUG) printf("ne nno %d %d\n",ne,nno);
    allocate(elemSets,ElementSet,1);
    elemSets->type     = caput->type;
    elemSets->numelems = caput->ne;
    elemSets->id       = NULL;
    allocate(elemSets->nindx,int,ne*nno);
    k = 0;
    do for (i=0;i<nno;i++) elemSets->nindx[k++] = element->noeuds[i];
    while ((element= element->prox));
  }
  return elemSets;
}

/* 
************************************************************************** 
                  COMPACTAGE DES REFERENCES DE ELEM 
************************************************************************** 
*/

static int DefineParts(t_element *elem0, int **ListRef){

  int *masque_ref;
  int *liste_ref;
  int nb_parts;
  register int i;

  t_element *elem;

  int ref,refmax;

  if (elem0==NULL) {
    *ListRef = NULL;
    return 0;
  }

  refmax = 0;
  elem = elem0;

  do {
    ref = elem->ref;
    if (ref < 0) { fprintf(stderr," % REFERENCE NEGATIVE !"); return -1;}
    if (ref > refmax) refmax = ref;
  } while ((elem = elem->prox));

  if (refmax==0) {
    allocate(liste_ref,int,1);
    liste_ref[0] = 0;
    return 1;
  }

  allocate(masque_ref,int,refmax+1);

  for (i=0;i<refmax;i++) masque_ref[i] = -1;

  elem = elem0;
  do masque_ref[elem->ref] = elem->ref; while ((elem = elem->prox));

  nb_parts = 1;
  for (i=0;i<refmax;i++) if (masque_ref[i] >= 0) nb_parts++;
  allocate(liste_ref,int,nb_parts);

  if (DEBUG) {
    for (i=0;i<refmax+1;i++)
      if (masque_ref[i] >= 0) printf("%d ",i);
    printf("\n");
  }
  nb_parts = 0;
  for (i=0;i<refmax+1;i++)
    if (masque_ref[i] >= 0) liste_ref[nb_parts++] = masque_ref[i];

  for (i=0;i<nb_parts;i++) masque_ref[liste_ref[i]] = i;

  if (DEBUG) {
    for(i=0;i<nb_parts;i++) printf(" %d",liste_ref[i]); printf("\n");
  }
  elem = elem0;
  do elem->ref = masque_ref[elem->ref]; while ((elem = elem->prox));

  free(masque_ref);
  (*ListRef) = liste_ref;
  return nb_parts;
}

/* 
************************************************************************** 
                  IMPRESSION DES SOUS-PARTIES
************************************************************************** 
*/

void PrintDomainParts(t_domain_part *Sd, int nb_sd, int *liste_sd,
		      int sdParts) {

  register int i,k,ipart,type;

  ipart = 0;
  puts(" ELEMENTS");

  for (k=0;k<nb_sd;k++)
    for (i=0;i<Sd[k].ElemsParts->nb_ref;i++) {
      for (type=0;type<MAXELEMTYPES;type++)
	if (Sd[k].ElemsParts->caput[i*MAXELEMTYPES+type].ne) {
	  if (sdParts)
	    printf(" Part %2d SD %2d ................ %-8s : %8d\n",
		   ipart+1,
		   Sd[k].ElemsParts->ref[i],
		   elemTypes[type].name,
		   Sd[k].ElemsParts->caput[i*MAXELEMTYPES+type].ne);
	  else
	    printf(" Part %2d ................ %-8s : %8d\n",
		   ipart+1,
		   elemTypes[type].name,
		   Sd[k].ElemsParts->caput[i*MAXELEMTYPES+type].ne);
	}
      ipart++;
    }
  
  puts(" FACES");

  for (k=0;k<nb_sd;k++)
    for (i=0;i<Sd[k].FacesParts->nb_ref;i++) {
      for (type=0;type<MAXELEMTYPES;type++)
	if (Sd[k].FacesParts->caput[i*MAXELEMTYPES+type].ne)
	  if (sdParts)
	    printf(" Part %2d SD %2d Faces ref. %3d - %-8s : %8d\n",
		   ipart+1,
		   liste_sd[k],
		   Sd[k].FacesParts->ref[i],
		   elemTypes[type].name,
		   Sd[k].FacesParts->caput[i*MAXELEMTYPES+type].ne);
	  else
	    printf(" Part %2d Faces ref. %3d - %-8s : %8d\n",
		   ipart+1,
		   Sd[k].FacesParts->ref[i],
		   elemTypes[type].name,
		   Sd[k].FacesParts->caput[i*MAXELEMTYPES+type].ne);
      ipart++;
    }

  puts(" ARETES");
  for (k=0;k<nb_sd;k++)
    for (i=0;i<Sd[k].EdgesParts->nb_ref;i++) {
      for (type=0;type<MAXELEMTYPES;type++)
	if (Sd[k].EdgesParts->caput[i*MAXELEMTYPES+type].ne)
	  if (sdParts)
	    printf(" Part %2d SD %2d Edges ref. %3d - %-8s : %8d\n",
		   ipart+1,
		   liste_sd[k],
		   Sd[k].EdgesParts->ref[i],
		   elemTypes[type].name,
		   Sd[k].EdgesParts->caput[i*MAXELEMTYPES+type].ne);
	  else
	    printf(" Part %2d Edges ref. %3d - %-8s : %8d\n",
		   ipart+1,
		   Sd[k].EdgesParts->ref[i], elemTypes[type].name,
		   Sd[k].EdgesParts->caput[i*MAXELEMTYPES+type].ne);
      ipart++;
    }
}
