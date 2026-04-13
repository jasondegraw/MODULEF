      SUBROUTINE RENOMM(NOMOLD,NOMNEW,IADRES,LONG,M)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :
C     ALLOCATION DYNAMIQUE - RENOMMER UN TABLEAU
C
C PARAMETRES :
C     NOMOLD : ANCIEN  NOM DU TABLEAU
C     NOMNEW : NOUVEAU NOM DU TABLEAU
C     IADRES : EN SORTIE, INDICE DU TABLEAU DANS LE SUPER-TABLEAU
C     LONG   : LONGUEUR DU TABLEAU EN MOTS
C     M      : SUPER-TABLEAU
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : F. HECHT - INRIA - AVRIL 86
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      INTEGER M(*)
      CHARACTER*(*) NOMOLD,NOMNEW
      NNN = LIBINQ('A')
      CALL ZALDY3 (M,NOMNEW,LONG,ITYPE,IADRES,IPOINT,IPOPRE)
      IF(IADRES.NE.0) THEN
         CALL TUER(NOMNEW,M)
      ENDIF
      CALL ZALDY3 (M,NOMOLD,LONG,ITYPE,IADRES,IPOINT,IPOPRE)
      IF(IADRES.EQ.0) THEN
        IF(NNN.GT.1) WRITE(IINFO('I'),*)' RENOMM:   LE TABLEAU '
     +                       ,NOMOLD,' N''EXISTE PAS ! ',NOMNEW
        RETURN
      END IF
      CALL CHAINT(NOMNEW,M(IPOINT+1),NBMCHA(NOMOLD),LGS)
      IF(NNN.GT.2) WRITE(IINFO('I'),10000)NOMOLD,NOMNEW,LONG,IADRES
10000 FORMAT(' RENOMM:   ',A4,' ===>  ',A4,
     +  '   LONGUEUR = ',I10,'   ADRESSE  = ',I10)
      END
