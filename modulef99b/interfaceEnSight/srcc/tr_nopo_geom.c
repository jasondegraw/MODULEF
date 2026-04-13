#include "macro.h"
#include "eio.h"
#include "m_nopo.h"
#include "m_geom.h"
#include "element.h"
#include "tr_nopo_geom.h"

#define DEBUG 0
#define IMPRESSION 1
#define MAXNCGE 12
#define MAXNNO  30

char *nfgeom;
char *nfnopo;

int sdParts;
int refParts;

/* ROUTINES INTERNES */

static char *GetDescrip1Nopo(t_nopo *nopo);
static char *GetDescrip2Nopo(t_nopo *nopo);
static Geometry  *NopoToGeom(t_nopo *nopo, int sdParts, int refParts);
static Coords    *CoordsNop4(t_nopo *nopo);
static t_domain  *DomainNop5(t_nopo *nopo, int refParts);

static int GetElementTypeFromNopo(int ncge, int nno);

static int GetReferencedFaces(t_element *elem, int **ref,
			      t_element **refelem, int **noeuds);
static int GetReferencedEdges(t_element *elem, int **ref,
			      t_element **refelem, int **noeuds);
static void Show_Intrus();
static void Init_Intrus();

/* POINTEURS GLOBAUX */

int       *Nodes;
t_element *Edges;
t_element *Faces;
t_element *Elems;

/* TABLEAUX GLOBAUX */

int Intrus[MAXNCGE][MAXNNO];

/* DEFINITION DES ROUTINES */

void SetOptionsGeom(char *nfnopo0, char *nfgeom0,
		    int sdParts0, int refParts0){
  if (nfnopo0) nfnopo = strdup(nfnopo0);
  if (nfgeom0) nfgeom = strdup(nfgeom0);
  refParts = refParts0;
  sdParts  = sdParts0;
}
char *GetGeofname() { return nfgeom;}

ParticleGeometry *GetParticleGeometry(){ return NULL;}

/* nopo -> geom */

Geometry *GetGeometry(){
  
  t_nopo *nopo;
  static count=0;

  if (!nfnopo)   return NULL;
  if (count++>0) return NULL;

  if (DEBUG) puts(nfnopo);
  if (DEBUG) puts(nfgeom);
  if (DEBUG) puts("ReadNopo...");
  nopo = ReadNopo(nfnopo);
  if (DEBUG) puts("ReadNopo.");

  if (!nopo) return NULL;

  if (DEBUG) puts("NopoToGeom...");
  if (DEBUG) printf("sdParts, refParts : %d, %d\n",sdParts,refParts);
  return NopoToGeom(nopo,sdParts,refParts);
}
int tr_nopo_geom(char *nfnopo, char *nfgeom,
		 int sdParts, int refParts) {
  
  t_nopo   *nopo;
  Geometry *geom;

  if (!nfnopo) return -2;

  if (DEBUG) puts(nfnopo);
  if (DEBUG) puts(nfgeom);
  if (DEBUG) puts("ReadNopo...");
  nopo = ReadNopo(nfnopo);
  if (DEBUG) puts("ReadNopo.");

  if (!nopo) return -1;

  SetOptionsGeom(nfnopo,nfgeom,sdParts,refParts);
  if (DEBUG) puts("NopoToGeom...");
  if (DEBUG) printf("sdParts, refParts : %d, %d\n",sdParts,refParts);
  geom = NopoToGeom(nopo,sdParts,refParts);
  if (DEBUG) puts("NopoToGeom.");
  if (!geom) return -1;

  if (DEBUG) puts(geom->descrip1);

  return WriteGeometry(nfgeom,geom);
}

static Geometry *NopoToGeom(t_nopo *nopo, int sdParts, int refParts){

  Geometry  *geom;

  char *descrip1;
  char *descrip2;
  Coords    *Gcoords;
  t_domain  *Domain;

  int nodeID;
  int elemID;
  int nhcode;

  descrip1 = GetDescrip1Nopo(nopo);
  descrip2 = GetDescrip2Nopo(nopo);

  nodeID   = ID_ASSIGN;
  elemID   = ID_ASSIGN;

  Gcoords  = CoordsNop4(nopo);

  if (DEBUG) puts("DomainNop5...");
  Domain   = DomainNop5(nopo, refParts);
  if (DEBUG) puts("DomainNop5.");

  if (DEBUG) puts("GeomDomain...");
  geom = GeomDomain(descrip1, descrip2,
		    nodeID, elemID,
		    Gcoords, Domain,
		    sdParts, refParts, nopo->t2->np);
  if (DEBUG) puts("GeomDomain.");

  return geom;
}

/* 
************************************************************************** 
           RECUPERE LES COORDONNEES DANS NOP4
************************************************************************** 
*/
static Coords *CoordsNop4(t_nopo *nopo) {
  Coords *coords;
  float  *coor;
  register int i,k;

  allocate(coords,Coords,1);
  coords->num    = nopo->t2->np;
  coords->id     = NULL;
  if (nopo->t2->ndim ==3 && nopo->t2->ntycoo==2) {
    coords->coords = nopo->t4->coor;
    nopo->t4->coor = NULL;
  }
  else {
    allocate(coor,float,3*coords->num);
    coords->coords = coor;
    k = 0;
    switch (nopo->t2->ndim) {
    case 1:
      for (i=0;i<coords->num;i++) {
	coor[k++] = nopo->t4->coor[i];
	coor[k++] = 0;
	coor[k++] = 0;
      }
      break;
    case 2:
      for (i=0;i<2*coords->num;) {
	coor[k++] = nopo->t4->coor[i++];
	coor[k++] = nopo->t4->coor[i++];
	coor[k++] = 0;
      }
      break;
    case 3:
      for (i=0;i<3*coords->num;i++)
	coor[i] = nopo->t4->coor[i];
    }
    free (nopo->t4->coor);
    nopo->t4->coor = NULL;
  }
  return coords;
}
/* 
************************************************************************** 
           RECUPERE LES INFORMATIONS PRINCIPALES DE NOP5
************************************************************************** 
*/
static t_domain *DomainNop5(t_nopo *nopo, int refParts) {

  t_domain  *Domain;
  t_element *elem,*elem0;
  t_element *face;
  t_element *edge;

  int ncge,nmae,ndsde,nno,type;
  int *table,*noeuds;
  register int i,j,ie;
  int nb_nodes=0;
  int nb_faces=0;
  int nb_edges=0;
  int nb_elems=0;

  Init_Intrus();
    
  elem0 = NULL;
  allocate(Elems,t_element,nopo->t2->ne);
  i=0;
  table = nopo->t5->table;

  elem = Elems;
  for (ie=0;ie<nopo->t2->ne; ie++) {
    ncge  = table[i++];
    nmae  = table[i++];
    ndsde = table[i++];
    nno   = table[i++];
    type  = GetElementTypeFromNopo(ncge,nno);
    if (type<0) {
      Intrus[ncge][nno]++;
      printf("inconnu : %d %d",ncge,nno);
      i+=nno;
      if (nopo->t2->ncopnp == 0) i+= table[i++];
      i+=nmae;
      continue;
    }
    /*printf("%2d %2d %2d %2d\n",ncge,nmae,ndsde,nno);*/
    elem->ref    = ndsde;
    elem->type   = type;
    elem->noeuds = &table[i];
    elem->prox   = NULL;
    i+= nno;
    if (nopo->t2->ncopnp == 0) i+= table[i++];
    if (nmae) {
      if (refParts) { /* COMPTAGE DES FACES ET ARETES REFERENCEES */
	switch (table[i++]) {
	case 1:
	  for (j=0;j<ELEMENT[type].nb_faces;j++) if (table[i++]>0) {
	    nb_faces++;
	    nb_nodes+= ELEMENT[ELEMENT[type].subfaces[j].type].nb_nodes;
	  }
	case 2:
	  for (j=0;j<ELEMENT[type].nb_edges;j++) if (table[i++]>0) {
	    nb_edges++;
	    nb_nodes+= ELEMENT[ELEMENT[type].subedges[j].type].nb_nodes;
	  }
	  elem->prox = elem0;
	  elem0      = elem;
	case 3:
	  i+=nno;
	}
      }
      else
	i+= nmae;
    }
    elem++;
  }
  nb_elems = elem-Elems;

  if (nb_elems<nopo->t2->ne) {
    if (DEBUG) printf(" %d :: %d \n",nb_elems,nopo->t2->ne);
    if (DEBUG) puts("Show_Intrus...");
    Show_Intrus();
    if (DEBUG) puts("Show_Intrus.");
  }
  else if (nb_elems>nopo->t2->ne)
    return 0;

  if (DEBUG) printf("faces edges nodes %d %d %d\n",nb_faces,nb_edges,nb_nodes);

  allocate(Domain,t_domain,1);
  Domain->elem0 = NULL;
  Domain->face0 = NULL;
  Domain->edge0 = NULL;

  if (elem0) {
    allocate(Nodes,int,nb_nodes);
    noeuds = Nodes;
    if (nb_faces) {
      allocate(Faces,t_element,nb_faces);
      Faces[0].prox = NULL;
      Domain->face0 = &Faces[nb_faces-1];
      for (ie=1;ie<nb_faces;ie++) Faces[ie].prox = &Faces[ie-1];
    }
    if (nb_edges) {
      allocate(Edges,t_element,nb_edges);
      Edges[0].prox = NULL;
      Domain->edge0 = &Edges[nb_edges-1];
      for (ie=1;ie<nb_edges;ie++) Edges[ie].prox = &Edges[ie-1];
    }
    face = Faces;
    edge = Edges;
    do {
      table = elem0->noeuds + ELEMENT[elem0->type].nb_nodes;
      if (nopo->t2->ncopnp == 0) table+=*table;

      switch (*table++) {
      case 1: 
	GetReferencedFaces(elem0,&table,&face,&noeuds);
      case 2: 
	GetReferencedEdges(elem0,&table,&edge,&noeuds);
      }
    } while ((elem0=elem0->prox));
    if (DEBUG) printf(" %d :: %d \n",nb_faces,face-Faces);
    if (DEBUG) printf(" %d :: %d \n",nb_edges,edge-Edges);
  }
  Elems[0].prox = NULL;
  Domain->elem0 = &Elems[nb_elems-1];
  for (ie=1;ie<nb_elems;ie++) Elems[ie].prox = &Elems[ie-1];


  Domain->nb_elems = nb_elems;
  Domain->nb_faces = nb_faces;
  Domain->nb_edges = nb_edges;

  return Domain;
}


static int GetElementTypeFromNopo(int ncge, int nno) {

  switch (ncge) {
  case 1: /* noeud */
    return -1;
  case 2: /* segment */
    switch(nno) {
    case 2: return BAR2;
    case 3: return BAR3;
    }
    return -2;
  case 3: /* triangle */
    switch(nno) {
    case 3: return TRIA3;
    case 6: return TRIA6;
    }
    return -3;
  case 4: /* quadrangle */
    switch(nno) {
    case 4: return QUAD4;
    case 8: return QUAD8;
    }
    return -4;
  case 5: /* tetraedre */
    switch(nno) {
    case  4: return TETRA4;
    case 10: return TETRA10;
    }
    return -5;
  case 6: /* pentaedre */
    switch(nno) {
    case 6: return PENTA6;
    }
    return -6;
  case 7: /* hexaedre */
    switch(nno) {
    case  8: return HEXA8;
    case 20: return HEXA20;
    }
    return -7;
  case 8: /* super_element */
    return -8;
  }
  return -10;
}
static int GetReferencedFaces(t_element *elem, int **ref,
			      t_element **refelem,
			      int **noeuds){
  register int i,j;
  t_item *subfaces;
  int nb_faces;
  int nb_nodes;
  int subtype;

  subfaces = ELEMENT[elem->type].subfaces;
  nb_faces = ELEMENT[elem->type].nb_faces;
  
  for (i=0;i<nb_faces;i++) if ((*ref)[i] > 0) {
    subtype = subfaces[i].type;
    /*printf("-%d",(*ref)[i]);*/
    (*refelem)->ref    = (*ref)[i];
    (*refelem)->type   = subtype;
    (*refelem)->noeuds = *noeuds;
    (*refelem)->prox2  = elem;
    (*refelem)++;
    nb_nodes = ELEMENT[subtype].nb_nodes;
    for (j=0;j<nb_nodes;j++)
      *((*noeuds))++ = elem->noeuds[subfaces[i].nodes[j]-1];
  }
  (*ref)+=nb_faces;
  return 1;
}

static int GetReferencedEdges(t_element *elem, int **ref,
			      t_element **refelem, int **noeuds) {
  register int i,j;
  t_item *subedges;
  int nb_edges;
  int nb_nodes;
  int subtype;
  
  subedges = ELEMENT[elem->type].subedges;
  nb_edges = ELEMENT[elem->type].nb_edges;
  
  for (i=0;i<nb_edges;i++) if ((*ref)[i] > 0) {
    subtype = subedges[i].type;
    /*printf("-%d",(*ref)[i]);*/
    (*refelem)->ref    = (*ref)[i];
    (*refelem)->type   = subtype;
    (*refelem)->noeuds = *noeuds;
    (*refelem)->prox2  = elem;
    (*refelem)++;
    nb_nodes = ELEMENT[subtype].nb_nodes;
    for (j=0;j<nb_nodes;j++)
      *((*noeuds))++ = elem->noeuds[subedges[i].nodes[j]-1];
  }
  (*ref)+=nb_edges;
  return 1;
}
static char *GetDescrip1Nopo(t_nopo *nopo) {
  char *descrip;
  allocate(descrip,char,80);
  
  strncpy(descrip,nopo->t0->titre,79);
  strcpy(&descrip[79],"\0");

  return descrip;
}
static char *GetDescrip2Nopo(t_nopo *nopo) {
  char *descrip;

  allocate(descrip,char,80);
  
  strncpy( descrip,nopo->t0->type_sd,4);
  strcpy (&descrip[4]," ");
  strncpy(&descrip[5],nopo->t0->date,8);
  strcpy (&descrip[13]," ");
  strncpy(&descrip[14],nopo->t0->nomcre,24);
  strcpy (&descrip[38],"\0");

  return descrip;
}

static void Init_Intrus(){
  register int i,j;
  for (i=0;i<MAXNCGE;i++) for (j=0;j<MAXNNO;j++) Intrus[i][j]=0;
}
static void Show_Intrus(){
  register int i,j;
  for (i=0;i<MAXNCGE;i++) for (j=0;j<MAXNNO;j++) if (Intrus[i][j])
    printf("ATTENTION, ELEMENTS NON PROGRAMMES !\n"
	   " - NCGE = %d, NNO = %d : %d ELEMENTS\n",
	   i,j,Intrus[i][j]);
}
