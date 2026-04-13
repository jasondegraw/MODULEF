      SUBROUTINE TROUVE(ITYPE,NOM,IADRES,LONG,NUMC,M)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :
C     ALLOCATION DYNAMIQUE - TROUVER UN TABLEAU
C
C PARAMETRES :
C     ITYPE  : EN SORTIE, TYPE DU TABLEAU (CF ZALDY1)
C     NOM    : NOM DU TABLEAU
C     IADRES : EN SORTIE, INDICE DU TABLEAU DANS LE SUPER-TABLEAU
C     LONG   : EN SORTIE, LONGUEUR DU TABLEAU EN MOTS
C     NUMC   : EN SORTIE, 0 (RESERVE A UNE UTILISATION FUTURE)
C     M      : SUPER-TABLEAU
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : F. HECHT - INRIA - AVRIL 86
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER*(*) NOM
      INTEGER M(*)
      NNN = LIBINQ('A')
      NUMC=0
      CALL ZALDY3(M,NOM,LONG,ITYPE,IADRES,IPO,IPOPRE)
      IF (NNN.EQ.0) RETURN
      IF(IADRES.EQ.0) GOTO 10
      IF(NNN.LE.2) RETURN
      WRITE(IINFO('I'),10001)M(4),NOM,ITYPE,LONG,IADRES
10001 FORMAT(' TROUVE:                          '
     +        ,A4,2X,A16,1X,I1,1X,I9,1X,I9)
      RETURN
   10 IF(NNN.EQ.1) RETURN
      WRITE(IINFO('I'),10000)M(4),NOM
10000 FORMAT(' TROUVE:                          ',A4
     +      ,'  LE TABLEAU ',A16,' N EXISTE PAS')
      END
