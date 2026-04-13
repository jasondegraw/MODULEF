#include "macro.h"
#include "eio.h"
#include "m_ddl.h"

#define MAXCARACT 100
#define MAXVAR    20
#define SEPARATOR " "

#define DEBUG 0

/*
main() {
  char fddl[10];
  t_ddl *ddl;
  strcpy(fddl,"aile1.ddl");

  ddl = ReadDdl(fddl);
}
*/

t_ddl *init_ddl() {
  t_ddl *ddl;
  register int i;
  allocate(ddl,t_ddl,MAXVAR);
  for (i=0;i<MAXVAR;i++) ddl[i].id = NULL;
  return ddl;
}
  
void stop_ddl(t_ddl *ddl) {
  register int i;
  if (ddl) {
    for (i=0;i<MAXVAR;i++) if (ddl[i].id) free(ddl[i].id);
    free(ddl);
  }
}


t_ddl *ReadDdl(char *nfddl, int *nb_var) {

  t_ddl *ddl,*idl;

  char ligne[MAXCARACT+1];
  char *c,*fin;
  FILE *fddl;
  int id[3];
  int ldescrip;
  register int i,k;

  *nb_var = 0;

  if ((fddl = fopen(nfddl,"r"))==NULL) return NULL;

  ddl = init_ddl();
  idl = ddl;

  if (DEBUG) puts("while...");

  while (fgets(ligne,MAXCARACT+1,fddl)) {

    if ((c = strpbrk(ligne,SEPARATOR))) {

      if (DEBUG) printf("Variable %d : ",idl-ddl+1);
      strncpy(idl->name,ligne,c-ligne);
      strcpy(&idl->name[c-ligne],"\0");
      k = 0;
      do {
	while (*c ==' ') c++;
	if (*c =='\0' || *c =='\n') {
	  strcpy(idl->descrip,idl->name);
	  break;
	}
	if (*c < '0' || *c > '9') {
	  ldescrip = strlen(c);
	  if (ldescrip > MAXDESCRIP) ldescrip = MAXDESCRIP;
	  strncpy(idl->descrip,c,ldescrip);
	  strcpy(&idl->descrip[ldescrip-1],"\0");
	  break;
	}
	sscanf(c,"%d",&id[k++]);
      } while ((c = strpbrk(c,SEPARATOR))) ;

      if (DEBUG) printf("%s (%s)\n",idl->name,idl->descrip);

      if (k) {
	idl->num = k;
	allocate(idl->id,int,idl->num);
	for (i=0;i<idl->num;i++) idl->id[i] = id[i]-1;
	if (DEBUG) {
	  for (i=0;i<idl->num;i++) printf(" %d",idl->id[i]); printf("\n");
	}
	idl++;
      }
    }
  }
  if (DEBUG) puts("end while");
  *nb_var = idl-ddl;
  fclose(fddl);
  return ddl;
}
