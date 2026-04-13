      SUBROUTINE ALLMAX (M,NOM,NBVARI,ITYPE,IADRES)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :
C     ALLOCATION DYNAMIQUE - ALLOUER UN TABLEAU DE TAILLE MAXIMALE
C
C PARAMETRES :
C     M      : SUPER-TABLEAU
C     NOM    : NOM DU TABLEAU
C     NBVARI : EN SORTIE, NOMBRE DE VARIABLES DU TABLEAU
C     ITYPE  : TYPE DU TABLEAU (CF ZALDY1)
C     IADRES : EN SORTIE, INDICE DU TABLEAU DANS LE SUPER-TABLEAU
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : F. HECHT - INRIA - AVRIL 86
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER*(*) NOM
      DIMENSION M(*)
C      NBC=LEN(NOM)     OPTIM
      NBM=NBMCHA(NOM)
      CALL MAXTAM (M,IA,LMAX)
      LMAX=LMAX-NBM
      IF (ITYPE.LE.4) GOTO 10
      IF (ITYPE.LE.6) GOTO 20
      NBVARI=LMAX/4
      LMAX=NBVARI*4
      GOTO 30
   10 CONTINUE
      LMAX=LMAX+3
      NBVARI=LMAX
      GOTO 30
   20 CONTINUE
      LMAX=LMAX+2
      NBVARI=LMAX/2
      LMAX=NBVARI*2
   30 CONTINUE
      CALL ZALDY1 ('ALLMAX',ITYPE,NOM,IADRES,LMAX,M,NSORT)
      END
