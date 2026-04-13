#include "macro.h"
#include "eio.h"
#include "m_variable.h"
#include "m_b.h"
#include "m_ddl.h"
#include "tr_b_variable.h"

#define DEBUG 0

char *nfb;
char *nfvar;
char *nfddl;
char fname[128];

Vector *vectors;
Scalar *scalars;

static t_variables *BToVariables(t_b *bbbb,t_ddl *ddl, int nb_var, int ism);

static Result *BToResult(t_b *bbbb,t_ddl *ddl, int nb_var, int ism);

static char *GetDescripB(t_b *bbbb);
char *GetGeofname();

void SetOptionsResult(char *nfb0, char *nfddl0, char *nfvar0){
  if (nfb0)   nfb   = strdup(nfb0);
  if (nfddl0) nfddl = strdup(nfddl0);
  if (nfvar0) nfvar = strdup(nfvar0);
}

Scalar *GetScalar(Result *pilote, int i) { return &scalars[i];}
Vector *GetVector(Result *pilote, int i) { return &vectors[i];}

Result *GetResult(char **nfres){

  t_b    *bbbb   = NULL;
  t_ddl  *ddl    = NULL;
  Result *pilote  = NULL;
  Result *pilote0 = NULL;

  char nfvarcase[88];
  static int ism=-1;

  register int i;
  int nb_var,nb_sm;
  int retour;
  

  pilote0 = init_result();
  pilote0->geofname = GetGeofname();
  pilote0->nsteps   = 1;


  if (!nfb )  return pilote0;
  if (!nfvar) return pilote0;


  if (DEBUG) puts("ReadB...");
  bbbb = ReadB(nfb);
  if (!bbbb) return pilote0;
  if (DEBUG) puts("ReadB");

  if (nfddl) {
    if (DEBUG) puts("ReadDdl...");
    ddl  = ReadDdl(nfddl,&nb_var);
    if (DEBUG) puts("ReadDdl");
  }

  nb_sm = GetNbOfLoadCasesB(bbbb);

  if (++ism==nb_sm) return NULL;

  printf("\n IL Y A %d CAS DE CHARGE :\n",nb_sm);

  printf("\n");
  if (nb_sm>1) printf("CAS (%d)\n",ism+1);

  if (DEBUG) puts("BToVariables...");
  pilote = BToResult(bbbb,ddl,nb_var,ism);
  if (DEBUG) puts("BToVariables");
  
  if (nb_sm==1) sprintf(nfvarcase,"%s",nfvar);
  else          sprintf(nfvarcase,"%s_%02d",nfvar,ism+1);
  
  sprintf(fname,"%s.res",nfvarcase);
  *nfres = strdup(fname);
  
  for (i=0;i<pilote->nscl;i++) {

    if (nb_sm==1) sprintf(fname,"%s.%s",nfvar,pilote->sclvname[i]);
    else          sprintf(fname,"%s_%02d.%s",nfvar,ism+1,pilote->sclvname[i]);

    if (DEBUG) puts(fname);

    pilote->sclfname[i] = strdup(fname);
  }
  for (i=0;i<pilote->nvec;i++) {
    
    if (nb_sm==1) sprintf(fname,"%s.%s",nfvar,pilote->vecvname[i]);
    else          sprintf(fname,"%s_%02d.%s",nfvar,ism+1,pilote->vecvname[i]);
    
    if (DEBUG) puts(fname);
    
    pilote->vecfname[i] = strdup(fname);
  }
  
  stop_b(bbbb);
  stop_ddl(ddl);

  pilote->geofname = pilote0->geofname;

  return pilote;
}
 





Result *BToResult(t_b   *bbbb,
		  t_ddl *ddl,
		  int nb_var,
		  int ism)
{

  Result *pilote;
  Vector *vect;
  Scalar *scal;

  float *rtab;
  register int i,j,k,idl,ivar,idata,bdata;
  int ndsm,ndl,nb_data,noe,nsteps;
  int *masque;

  ndsm    = bbbb->t2->m1;
  ndl     = bbbb->t2->nd;
  noe     = bbbb->t2->noe;
  nsteps  = bbbb->t2->nbbloc;

  if (DEBUG)
    printf("\n ndsm   :",
	   "\n ndl    :",
	   "\n noe    :",
	   "\n nbbloc :",
	   "\n",
	   ndsm,ndl,noe,nsteps);

  if (ndl==0) {
    printf(" ** LE NOMBRE DE DDL PAR NOEUD N'EST PAS FIXE");
    return NULL;
  }

  if (DEBUG) puts("init_result()...");
  pilote = init_result();
  if (DEBUG) puts("init_variables()");

  pilote->nsteps = nsteps;

  nb_data = bbbb->t2->m2 * bbbb->t2->nbbloc;
  switch (bbbb->t2->ntyp){
  case 2:
    allocate(rtab,float,nb_data);
    for (i=0;i<nb_data;i++) rtab[i] = bbbb->t4->rtab[i*ndsm+ism];
    break;
  case 5:
    allocate(rtab,float,nb_data);
    for (i=0;i<nb_data;i++) rtab[i] = bbbb->t4->dtab[i*ndsm+ism];
    break;
  default :
    printf("TYPE DONNE :%d -- LE TYPE DES VALEURS DOIT ETRE REEL\n",
	   bbbb->t2->ntyp);
    return NULL;
  }
  nb_data  = bbbb->t2->noe * bbbb->t2->nbbloc;

  allocate(pilote->time,float,nsteps);
  for (i=0;i<nsteps;i++) pilote->time[i] = 0;

  if (ddl) {

    allocate(masque,int,ndl);

    for (i=0;i<ndl;i++) masque[i] = 0;

    for (i=0;i<nb_var;i++) {
      if (ddl[i].id) {
	switch(ddl[i].num) {
	case 1: pilote->nscl++; break;
	case 2: pilote->nvec++; break;
	case 3: pilote->nvec++; break;
	default: continue;
	}
	for (j=0;j<ddl[i].num;j++) masque[ddl[i].id[j]] = 1;
      }
    }
    for (i=0;i<ndl;i++) if (masque[i] ==0) pilote->nscl++;

    allocate(vect,Vector,pilote->nvec);
    allocate(scal,Scalar,pilote->nscl);

    vectors = vect;
    scalars = scal;

    for (i=0;i<ndl;i++){
      if (masque[i] == 0) {
	sprintf(fname,"ddl_%02d",ivar+1);
	scal->varname = strdup(fname);
	scal->descrip = strdup(fname);

	scal->num = noe;
	allocate(scal->scl,float,nsteps*noe);
	for (j=0;j<nsteps*noe;j++)
	  scal->scl[j] = rtab[ndl*j+i];
	scal++;
      }
    }
    
    for (ivar=0;ivar<pilote->nscl+pilote->nvec;ivar++){

      idata = 0;
      bdata = 0;

      switch (ddl[ivar].num) {

      case 1:

	scal->varname = strdup(ddl[ivar].name);
	scal->descrip = strdup(ddl[ivar].descrip);

	scal->num = noe;
	allocate(scal->scl,float,nsteps*noe);

	for (k=0;k<nsteps;k++) {
	  for (j=0;j<noe;j++) {
	    scal->scl[idata++] = rtab[bdata + ddl[ivar].id[0]];
	    bdata += ndl;
	  }
	  bdata += ndl*noe;
	}
	scal++;
	break;

      case 2:

	vect->varname = strdup(ddl[ivar].name);
	vect->descrip = strdup(ddl[ivar].descrip);

	vect->num = noe;
	allocate(vect->vec,float,nsteps*noe*3);

	for (k=0;k<nsteps;k++) {
	  for (j=0;j<noe;j++) {
	    for (idl=0;idl<2;idl++) {
	      vect->vec[idata++] = rtab[bdata + ddl[ivar].id[idl]];
	    }
	    vect->vec[idata++] = 0;
	    bdata += ndl;
	  }
	  bdata += ndl*noe;
	}
	vect++;
	break;

      case 3:

	vect->varname = strdup(ddl[ivar].name);
	vect->descrip = strdup(ddl[ivar].descrip);

	vect->num = noe;
	allocate(vect->vec,float,nsteps*noe*3);

	for (k=0;k<nsteps;k++) {
	  for (j=0;j<noe;j++) {
	    for (idl=0;idl<3;idl++) {
	      vect->vec[idata++] = rtab[bdata + ddl[ivar].id[idl]];
	    }
	    bdata += ndl;
	  }
	  bdata += ndl*noe;
	}
	vect++;
	break;
	
	default:;
      }
    }
    free(masque);
  }

  else { 

    /* un fichier par ddl */

    if (DEBUG) puts(" -- UN FICHIER PAR DDL");
    pilote->nscl = ndl;
    pilote->nvec = 0;

    allocate(scal,Scalar,ndl);

    scalars = scal;
    vectors = NULL;

    for (ivar=0;ivar<pilote->nscl;ivar++) {

      sprintf(fname,"ddl_%02d",ivar+1);
      scal->varname = strdup(fname);
      scal->descrip = strdup(fname);

      scal->num = noe;
      allocate(scal->scl,float,nsteps*noe);
      for (j=0;j<nsteps*noe;j++)
	scal->scl[j] = rtab[ndl*j+ivar];
      scal++;
    }
  }
  allocate(pilote->sclfname,char*,pilote->nscl);
  allocate(pilote->sclvname,char*,pilote->nscl);
  allocate(pilote->vecfname,char*,pilote->nvec);
  allocate(pilote->vecvname,char*,pilote->nvec);
  for (i=0;i<pilote->nscl;i++) pilote->sclvname[i] = scalars[i].varname;
  for (i=0;i<pilote->nvec;i++) pilote->vecvname[i] = vectors[i].varname;
  for (i=0;i<pilote->nscl;i++) pilote->sclfname[i] = NULL;
  for (i=0;i<pilote->nvec;i++) pilote->vecfname[i] = NULL;

  free(rtab);
  return pilote;
}
char *GetDescripB(t_b *bbbb) {
  char *descrip;

  allocate(descrip,char,34);

  strncpy(&descrip[0],bbbb->t0->date,8);
  strcpy( &descrip[8]," ");
  strncpy(&descrip[9],bbbb->t0->nomcre,24);

  return descrip;
}
int GetNbOfLoadCasesB(t_b *bbbb) { return bbbb->t2->m1;}







int tr_b_variable(char *nfb, char *nfddl, char *nfvar){

  t_b         *bbbb     = NULL;
  t_ddl       *ddl      = NULL;
  t_variables *resultat = NULL;

  char nfres[96];

  register int i,ism;
  int nb_var,nb_sm;
  int retour;
  
  if (nfb   == NULL) return -2;
  if (nfvar == NULL) return -2;

  if (DEBUG) puts("ReadB...");
  bbbb = ReadB(nfb);
  if (bbbb  == NULL) return -1;
  if (DEBUG) puts("ReadB");

  if (nfddl) {
    if (DEBUG) puts("ReadDdl...");
    ddl  = ReadDdl(nfddl,&nb_var);
    if (DEBUG) puts("ReadDdl");
  }

  nb_sm = bbbb->t2->m1;

  printf("\n IL Y A %d CAS DE CHARGE :\n",nb_sm);

  for (ism=0;ism<nb_sm;ism++){

    printf("\n");
    if (nb_sm>1) printf(" (%d)\n",ism+1);

    if (DEBUG) puts("BToVariables...");
    resultat = BToVariables(bbbb,ddl,nb_var,ism);
    if (DEBUG) puts("BToVariables");

    if (nb_sm==1) sprintf(resultat->name,"%s",nfvar);
    else          sprintf(resultat->name,"%s_%02d",nfvar,ism+1);

    sprintf(nfres,"%s.res",resultat->name);
    write_results(nfres, resultat);

    for (i=0;i<resultat->nb_var;i++) {
      if (nb_sm==1)
	sprintf(resultat->variable[i].filename,
		"%s.%s",nfvar,resultat->variable[i].name);
      else
	sprintf(resultat->variable[i].filename,
		"%s_%02d.%s",nfvar,ism+1,resultat->variable[i].name);
      if (DEBUG) puts(resultat->variable[i].filename);
    }

    if (DEBUG) puts("WriteVariables...");
    retour = WriteVariables(resultat);
    if (DEBUG) puts("WriteVariables");
  }
  stop_b(bbbb);
  stop_ddl(ddl);

  return retour;
}
 


t_variables *BToVariables(t_b *bbbb, t_ddl *ddl, int nb_var, int ism){

  t_variables *resultat;
  t_variable  *var;

  float *rtab;
  register int i,j,k,idl,ivar,idata,bdata;
  int ndsm,ndl,nb_data,noe,nb_temps;
  int *masque;

  ndsm     = bbbb->t2->m1;
  ndl      = bbbb->t2->nd;
  noe      = bbbb->t2->noe;
  nb_temps = bbbb->t2->nbbloc;

  if (DEBUG)
    printf("\n ndsm   :",
	   "\n ndl    :",
	   "\n noe    :",
	   "\n nbbloc :",
	   "\n",
	   ndsm,ndl,noe,nb_temps);

  if (ndl==0) {
    printf(" ** LE NOMBRE DE DDL PAR NOEUD N'EST PAS FIXE");
    return NULL;
  }

  if (DEBUG) puts("init_variables()...");
  resultat = init_variables();
  if (DEBUG) puts("init_variables()");

  resultat->nb_temps = nb_temps;

  nb_data = bbbb->t2->m2 * bbbb->t2->nbbloc;
  switch (bbbb->t2->ntyp){
  case 2:
    allocate(rtab,float,nb_data);
    for (i=0;i<nb_data;i++) rtab[i] = bbbb->t4->rtab[i*ndsm+ism];
    break;
  case 5:
    allocate(rtab,float,nb_data);
    for (i=0;i<nb_data;i++) rtab[i] = bbbb->t4->dtab[i*ndsm+ism];
    break;
  default :
    printf("TYPE DONNE :%d -- LE TYPE DES VALEURS DOIT ETRE REEL\n",
	   bbbb->t2->ntyp);
    return NULL;
  }
  nb_data = bbbb->t2->noe * bbbb->t2->nbbloc;

  strncpy( resultat->descrip,    bbbb->t0->date,8);
  strcpy( &resultat->descrip[9]," ");
  strncpy(&resultat->descrip[10],bbbb->t0->nomcre,24);

  allocate(resultat->temps,float,nb_temps);
  for (i=0;i<nb_temps;i++) resultat->temps[i] = 0;

  if (ddl) {

    allocate(masque,int,ndl);

    for (i=0;i<ndl;i++) masque[i] = 0;
    for (i=0;i<nb_var;i++) {
      if (ddl[i].id) {
	if (ddl[i].num <1 || ddl[i].num>3) continue;
	resultat->nb_var++;
	for (j=0;j<ddl[i].num;j++) masque[ddl[i].id[j]] = 1;
      }
    }
    for (i=0;i<ndl;i++) if (masque[i] ==0) resultat->nb_var++;

    allocate(resultat->variable,t_variable,resultat->nb_var);

    var = resultat->variable;

    for (i=0;i<ndl;i++){
      if (masque[i] == 0) {
	sprintf(var->name,   "ddl_%02d",i+1);
	sprintf(var->descrip,"ddl_%02d",i+1);
	var->num      = bbbb->t2->noe;
	allocate(var->data,float,nb_temps*var->num);
	for (j=0;j<nb_temps*var->num;j++)
	  var->data[j] = rtab[ndl*j+i];
	var++;
      }
    }

    for (ivar=0;ivar<resultat->nb_var;ivar++){

      strcpy(var->name   ,ddl[ivar].name);
      strcpy(var->descrip,ddl[ivar].descrip);

      idata = 0;
      bdata = 0;

      var->num = bbbb->t2->noe;

      switch (ddl[ivar].num) {

      case 1:
	var->ndl = 1;
	allocate(var->data,float,nb_temps*var->num);
	for (k=0;k<nb_temps;k++) {
	  for (j=0;j<var->num;j++) {
	    var->data[idata++] = rtab[bdata + ddl[ivar].id[0]];
	    bdata += ndl;
	  }
	  bdata += ndl*var->num;
	}
	var++;
	break;

      case 2:
	var->ndl = 3;
	allocate(var->data,float,nb_temps*var->num*3);
	for (k=0;k<nb_temps;k++) {
	  for (j=0;j<var->num;j++) {
	    for (idl=0;idl<2;idl++) {
	      var->data[idata++] = rtab[bdata + ddl[ivar].id[idl]];
	    }
	    var->data[idata++] = 0;
	    bdata += ndl;
	  }
	  bdata += ndl*var->num;
	}
	var++;
	break;

      case 3:
	var->ndl = 3;
	allocate(var->data,float,nb_temps*var->num*3);
	idata = 0;
	bdata = 0;
	for (k=0;k<nb_temps;k++) {
	  for (j=0;j<var->num;j++) {
	    for (idl=0;idl<3;idl++) {
	      var->data[idata++] = rtab[bdata + ddl[ivar].id[idl]];
	    }
	    bdata += ndl;
	  }
	  bdata += ndl*var->num;
	}
	var++;
	break;

      default:;
      }
    }
    free(masque);
  }

  else { 

    /* un fichier par ddl */

    if (DEBUG) puts(" -- UN FICHIER PAR DDL");
    resultat->nb_var = ndl;

    allocate(resultat->variable,t_variable,resultat->nb_var);

    var = resultat->variable;

    for (ivar=0;ivar<resultat->nb_var;ivar++) {

      sprintf(var->name   ,"ddl_%02d",ivar+1);
      sprintf(var->descrip,"ddl_%02d",ivar+1);

      var->ndl = 1;
      var->num = bbbb->t2->noe;
      allocate(var->data,float,nb_temps*var->num);
      for (j=0;j<nb_temps*var->num;j++)
	var->data[j] = rtab[ndl*j+ivar];
      var++;
    }
  }
  free(rtab);
  return resultat;
}


