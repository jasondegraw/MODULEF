/* prepatch : Pascale Pate, INRIA, juillet 92 */

#include <stdio.h>
#include <string.h>

char *index(), *indexblanc, nomfileout[ BUFSIZ];
char ligne[ BUFSIZ], ligneold[ BUFSIZ], cmd[ BUFSIZ],  pcom[ BUFSIZ], ppwd[ BUFSIZ];
FILE *filein, *fileout ;
int nl ;


traiter()
{
	char *nomlib;
	char nomfic[BUFSIZ];

	fclose(fileout) ;
	if (nl >= 2 ) {
		indexblanc = index(ligneold+25, ' ') ;
		if (indexblanc == NULL) {
			fprintf(stderr, "%s : blanc non trouve : %s\n", "prepatch", ligneold) ;
			return ;
		}
		*indexblanc = '\0' ;

		strcpy(nomfic,ligneold+25) ;
		nomlib = index(nomfic, '/') ;
		*nomlib = '\0' ;
		sprintf(cmd, "chmod 755 %s %s; %s -c -N %s  < %s 1>>%s/patch.log 2>&1 ;chmod  555 %s %s", nomfic, ligneold+
		    25,pcom,ligneold+25,nomfileout,ppwd,nomfic,ligneold+25) ;
		system(cmd) ; 
	/*	fprintf(stderr,"cmd = %s\n",cmd); */

	}
}


main(argc,argv)
int argc ;
char *argv[] ;
{

	if (argc < 4) {
		fprintf(stderr, "Exemple : prepatch maj.fo ascii/com.util/patch ascii/com.util/patch/Commande/distrib/patch \n") ;
		exit (1) ;
	}


	/* Nom complet de la commande patch */
	strcpy(ppwd , argv[2]);
	strcpy(pcom, argv[3]);


	strcpy(nomfileout, ppwd) ;
	strcat(nomfileout,"/patch.tmp");

	filein = fopen(argv[1], "r") ;
	if (filein == NULL) {
		fprintf(stderr, "%s : impossible d'ouvrir %s\n", argv[0], argv[1]) ;
		exit (1) ;
	}

	ligneold[0] = '\0' ;
	nl = 0 ;

	while (fgets(ligne, BUFSIZ, filein) != NULL) {
		if (strncmp(ligne, "/udd/modulef/ascii/sta/s/", 25) == 0) {
			if (ligneold[0] != '\0') traiter() ;
			nl = 0 ;
			strcpy(ligneold, ligne) ;
			fileout = fopen(nomfileout, "w") ;
		} else {
			fputs(ligne, fileout) ;
			nl++ ;
		}
	}

	if (ligneold[0] != '\0') traiter() ;
	exit (0) ;
}

