      SUBROUTINE ADRESS(ITYPE,NOM,IA,L,M)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :
C     ALLOCATION DYNAMIQUE - ALLOUER UN TABLEAU
C     CE SOUS-PROGRAMME EST OBSOLETE : UTILISER READRE
C
C PARAMETRES :
C     ITYPE  : TYPE DU TABLEAU (CF ZALDY1)
C     NOM    : NOM DU TABLEAU
C     IA     : EN SORTIE, INDICE DU TABLEAU DANS LE SUPER-TABLEAU
C     L      : LONGUEUR EN MOTS DU TABLEAU
C     M      : SUPER-TABLEAU
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : F. HECHT - INRIA - AVRIL 86
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      INTEGER M(*)
      CHARACTER*4 NOM
      CALL ZALDY1 ('ADRESS',ITYPE,NOM,IA,L,M,NSORT)
      END
