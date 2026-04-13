      SUBROUTINE CHERCH (M,NOM,NBVARI,ITYPE,IADRES)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :
C     ALLOCATION DYNAMIQUE - CHERCHER UN TABLEAU
C
C PARAMETRES :
C     M      : SUPER-TABLEAU
C     NOM    : NOM DU TABLEAU
C     NBVARI : EN SORTIE, NOMBRE DE VARIABLES DU TABLEAU
C     ITYPE  : EN SORTIE, TYPE DU TABLEAU (CF ZALDY1)
C     IADRES : EN SORTIE, INDICE DU TABLEAU DANS LE SUPER-TABLEAU
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : F. HECHT - INRIA - AVRIL 86
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER*(*) NOM
      DIMENSION M(*)
      NNN = LIBINQ('A')
      CALL ZALDY3(M,NOM,LG,ITYPE,IADRES,IPO,IPOPRE)
      IF(IADRES.EQ.0) GOTO 10
      NBVARI=LG
      IF(ITYPE.GE.5) NBVARI=NBVARI/2
      IF(ITYPE.GE.7) NBVARI=NBVARI/2
      IF(NNN.LE.1) RETURN
      WRITE(IINFO('I'),10001)M(4),NOM,ITYPE,LG,IADRES
10001 FORMAT(' CHERCH:                          '
     +        ,A4,2X,A16,1X,I1,1X,I9,1X,I9)
      RETURN
   10 CONTINUE
      IF (NNN.LE.0) RETURN
      WRITE(IINFO('I'),10000)M(4),NOM
10000 FORMAT(' CHERCH:                          '
     +       ,A4,' LE TABLEAU ',A16,' N EXISTE PAS ')
      END
