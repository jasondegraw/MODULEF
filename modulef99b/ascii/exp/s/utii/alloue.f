      SUBROUTINE ALLOUE (M,NOM,LONG,ITYPE,IADRES)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :
C     ALLOCATION DYNAMIQUE - ALLOUER UN TABLEAU
C
C PARAMETRES :
C     M      : SUPER-TABLEAU
C     NOM    : NOM DU TABLEAU
C     LONG   : NOMBRE D'ELEMENTS DU TABLEAU
C     ITYPE  : TYPE DU TABLEAU (CF ZALDY1)
C     IADRES : EN SORTIE, INDICE DU TABLEAU DANS LE SUPER-TABLEAU
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : F. HECHT - INRIA - AVRIL 86
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER*(*) NOM
      DIMENSION M(*)
      LG=LONG
      IF(ITYPE.GE.5) LG=LG+LG
      IF(ITYPE.GE.7) LG=LG+LG
      CALL ZALDY1('ALLOUE',ITYPE,NOM,IADRES,LG,M,NSORT)
      END
