      SUBROUTINE LIBERE (M,NOM)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :
C     ALLOCATION DYNAMIQUE - LIBERER UN TABLEAU
C
C PARAMETRES :
C     M      : SUPER-TABLEAU
C     NOM    : NOM DU TABLEAU
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : F. HECHT - INRIA - AVRIL 86
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER*(*) NOM
      DIMENSION M(*)
      NNN = LIBINQ('A')
      CALL ZALDY3 (M,NOM,LONG,ITYPE,IADRES,IPOINT,IPOPRE)
      IF(IADRES.EQ.0) GOTO 100
      IF(NNN.GT.1)  WRITE(IINFO('I'),1001)M(4),NOM,ITYPE,LONG,IADRES
      CALL ZALDY2(M,IPOINT,IPOPRE)
      RETURN
  100 CONTINUE
      IF(NNN.EQ.0) RETURN
      WRITE(IINFO('I'),1000)M(4),NOM
C
C1000 FORMAT (' LIBERE:                         '                       #GB
C    +       ,A4,'  ARRAY ',A16,' DOES NOT EXIST')                      #GB
C1001 FORMAT(' LIBERE:                          '                       #GB
C    +       ,A4,2X,A16,1X,I1,1X,I9,1X,I9)                              #GB
C
 1000 FORMAT (' LIBERE:                         '                       #F
     +       ,A4,'  LE TABLEAU ',A16,' N''EXISTE PAS')                  #F
 1001 FORMAT(' LIBERE:                          '                       #F
     +       ,A4,2X,A16,1X,I1,1X,I9,1X,I9)                              #F
C
      END
