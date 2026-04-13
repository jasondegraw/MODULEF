#include "macro.h"
#include "eio.h"
#include "m_variable.h"

#define DEBUG 0

t_variables *init_variables() {
  t_variables *variables;

  allocate(variables,t_variables,1);
  strcpy(variables->name,    "\0");
  strcpy(variables->descrip, "\0");
  strcpy(variables->geom_nom,"\0");
  variables->geom_change = 0;
  variables->nb_var   = 0;
  variables->nb_temps = 0;
  variables->temps    = NULL;
  variables->variable = NULL;
  return variables;
}

Result *init_result() {
  Result *resultat;

  allocate(resultat,Result,1);

  resultat->nscl      = 0;
  resultat->nvec      = 0;
  resultat->nsteps    = 0;
  resultat->geochange = 0;
  resultat->time      = NULL;
  resultat->start     = 0;
  resultat->inc       = 0;
  resultat->geofname  = NULL;
  resultat->sclfname  = NULL;
  resultat->sclvname  = NULL;
  resultat->vecfname  = NULL;
  resultat->vecvname  = NULL;

  return resultat;
}
void freeResult(Result *pilote) {

  pilote->nscl      = 0;
  pilote->nvec      = 0;
  pilote->nsteps    = 0;
  pilote->geochange = 0;
  if(pilote->time) free(pilote->time);
  pilote->start     = 0;
  pilote->inc       = 0;
  if(pilote->geofname) free(pilote->geofname);
  if(pilote->sclfname) free(pilote->sclfname);
  if(pilote->sclvname) free(pilote->sclvname);
  if(pilote->vecfname) free(pilote->vecfname);
  if(pilote->vecvname) free(pilote->vecvname);

}

int WriteVariables(t_variables *resultat) {

  t_variable *var;
  
  char filename[100];
  int  nb_temps;
  register int i,iter;

  if (resultat->nb_temps > 1000) {
    printf("@@ 1000 fichiers sur %d\n",resultat->nb_temps);
    nb_temps = 1000;
  }
  else
    nb_temps = resultat->nb_temps;

  if (DEBUG) printf("nb temps %d\n",nb_temps);


  var = resultat->variable;

  for (i=0;i<resultat->nb_var;i++) {

    if (var->ndl==1) {
      for (iter=0;iter<nb_temps;iter++) {

	sprintf(filename,"%s.%03d",var->filename,iter);
	printf(" --> %s (%s AU TEMPS %d)\n",filename,var->descrip,iter);

	WriteRawScalar(filename,var->descrip,var->name,var->num,
		       &var->data[var->num*iter]);
      }
    }
    else if (var->ndl==3) {
      for (iter=0;iter<nb_temps;iter++) {

	sprintf(filename,"%s.%03d",var->filename,iter);
	printf(" --> %s (%s AU TEMPS %d)\n",filename,var->descrip,iter);

	WriteRawVector(filename,var->descrip,var->name,var->num,
		       &var->data[var->num*3*iter]);
      }
    }
    var++;
  }
  return 1;
}

int write_results(char *nfres, t_variables *resultat) {

  int no_depart,pas=1;
  char suffixe[5];
  char *c;
  FILE *fres;
  register int i;
  int nb_scl,nb_dis;

  no_depart = 0;
  pas = 1;

  nb_scl = 0;
  nb_dis = 0;
  for (i=0;i<resultat->nb_var;i++) {
    while ((c = strpbrk(resultat->variable[i].descrip," "))) strncpy(c,"_",1);
    switch (resultat->variable[i].ndl) {
    case 1: nb_scl++; break;
    case 3: nb_dis++; break;
    default: break;
    }
  }

  if ((fres=fopen(nfres,"w"))==NULL) fres=stdout;
  else
    printf(" --> %s (PILOTE)\n",nfres);

  if (DEBUG) printf("%d %d\n",nb_scl,nb_dis);

  fprintf(fres,"%d %d %d\n",nb_scl,nb_dis,resultat->geom_change);

  fprintf(fres,"%d\n",resultat->nb_temps);

  fprintf(fres,"%f\n",resultat->temps);

  if (resultat->nb_temps > 1) {
    fprintf(fres,"%d %d\n",no_depart,pas);
    strcpy(suffixe,".***");
  }
  else
    strcpy(suffixe,".000");

  if (resultat->geom_change==1) fprintf(fres,"%s",resultat->geom_nom);

  for (i=0;i<resultat->nb_var;i++)
    if (resultat->variable[i].ndl==1)
      fprintf(fres," %s.%s%s %s\n",
	      resultat->name,resultat->variable[i].name,suffixe,
	      resultat->variable[i].descrip);
  for (i=0;i<resultat->nb_var;i++)
    if (resultat->variable[i].ndl==3)
      fprintf(fres," %s.%s%s %s\n",
	      resultat->name,resultat->variable[i].name,suffixe,
	      resultat->variable[i].descrip);

  if (fres!=stdout) fclose(fres);

  return 1;
}

