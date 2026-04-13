#include "macro.h"
#include "eio.h"

#include "m_nopo.h"
#include "m_b.h"
#include "m_ddl.h"
#include "m_variable.h"

#include "tr_nopo_geom.h"
#include "tr_b_variable.h"

main(){
  p_interf();
}

int p_interf(){

  char generique[73];
  char nftemp[81];

  char *nfnopo=NULL;
  char *nfgeom=NULL;
  char *nfb   =NULL;
  char *nfddl =NULL;
  char *nfvar =NULL;

  char line[10];

  FILE *fnopo;
  FILE *fb;
  FILE *fddl;

  char cOption,cFormat,cSdParts,cTemp;

  int interactif=1;
  int sdParts =0; /* 1 si Part par sous-domaine */
  int refParts=1; /* 1 si Part par reference */


  if (interactif) {

    do {
      printf("\n"
	     " INTERFACE POUR ENSIGHT...\n"
	     " NOM GENERIQUE : [DEFAUT]\n"
	     " NOPO OU DES   : [1]\n"
	     " B             : [2]\n"
	     " -------------    -\n"
	     " REPONSE       :  ");
      gets(line);
    } while (strlen(line)>1);

    strncpy(&cOption,line,1);

    printf("\n"
	   " SORTIE  : BINAIRE [DEFAUT] OU ASCII [1]\n"
	   " REPONSE : ");
    gets(line);

    switch (line[0]) {
    default:  SetFileType(BINARY); break;
    case '1': SetFileType(ASCII);
    }
    printf("\n");
    
    switch(cOption) {
      
    default:
      printf(" NOM GENERIQUE : "); gets(generique);
      sprintf(nftemp,"%s.nopo",generique);
      if ( (fnopo=fopen(nftemp,"r"))==NULL) {
	sprintf(nftemp,"%s.des",generique);
	fnopo=fopen(nftemp,"r");
      }
      if (fnopo) {
	fclose(fnopo);
	nfnopo = strdup(nftemp);
	sprintf(nftemp,"%s.geom",generique);
	nfgeom = strdup(nftemp);
      }
      sprintf(nftemp,"%s.b",generique);
      if ((fb=fopen(nftemp,"r"))) {
	fclose(fb);
	nfb   = strdup(nftemp);
	nfvar = strdup(generique);
      }
      break;
    case '1':
      printf(" NOM DU FICHIER DE MAILLAGE 'nopo' : "); gets(nftemp);
      if ( (fnopo=fopen(nftemp,"r"))) {
	fclose(fnopo);
	nfnopo = strdup(nftemp);
	printf(" NOM DU FICHIER 'geom' : "); gets(nftemp);
	scanf("%s%c",nftemp,&cTemp);
	nfgeom = strdup(nftemp);
      }
      break;
    case '2':
      printf(" NOM DU FICHIER DE RESULTATS 'b'   : "); gets(nftemp);
      if ((fb=fopen(nftemp,"r"))) {
	fclose(fb);
	nfb   = strdup(nftemp);
	printf(" NOM GENERIQUE DES RESULTATS : "); gets(generique);
	nfvar = strdup(generique);
      }
      break;
    }
    if (nfb) {
      printf("\n");
      printf(" NOM DU FICHIER DESCRIPTEUR\n"
	     " DES DEGRES DE LIBERTE : ");
      gets(nftemp);
      if (strlen(nftemp)>0)
	if ((fddl=fopen(nftemp,"r"))) {
	  fclose(fddl);
	  nfddl = strdup(nftemp);
	}
    }
    if (nfnopo) {
      printf("\n");
      printf(" CREER UNE PARTIE (Part) PAR SOUS-DOMAINE ? [NON] : ");
      gets(line);
      switch (line[0]) {
      case '1': case 'o': case 'O': case 'y': case 'Y': sdParts = 1;
      }
      printf("\n");
      printf(" CREER UNE PARTIE (Part) PAR REFERENCE ? [OUI] : ");
      gets(line);
      switch (line[0]) {
      default: break;
      case '0': case 'n': case 'N': refParts = 0; break;
      }
    }
    printf("\n");
  }

  printf(" FICHIERS D'ENTREE TROUVES :\n");
  if (nfnopo)
    printf(" nopo : %s\n",nfnopo);
  if (nfb)    {
    printf(" b    : %s\n",nfb);
    if (nfddl)  printf(" ddl  : %s\n",nfddl);
    else        printf(" ddl  : << AUCUN >>\n");
  }

  SetOptionsGeom(nfnopo,nfgeom,sdParts,refParts);
  SetOptionsResult(nfb,nfddl,nfvar);

  if (nfnopo) {
    printf(" CREATION D'UN FICHIER DE MAILLAGE <<EnSight>> :\n");
    if (tr_nopo_geom(nfnopo, nfgeom, sdParts, refParts))
      printf("\n --> %s (GEOMETRIE)\n",nfgeom);
    else
      printf("\n ## %s : ECHEC\n",nfgeom);
    printf("\n");
  }

  if (nfb) {
    printf(" CREATION DE FICHIERS DE RESULTATS <<EnSight>> :\n");
    if (tr_b_variable(nfb, nfddl, nfvar))
      puts("\n"
	   " > LES FICHIERS DE VARIABLES SONT CREES.\n"
	   " > IL Y A UN FICHIER PILOTE PAR CAS DE CHARGE.");
    else
      puts("\n ## VARIABLES : ECHEC");
  }
  
  printf("\n > FIN DE L'INTERFACE.\n");
}

