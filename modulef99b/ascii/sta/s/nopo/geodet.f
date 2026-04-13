      SUBROUTINE GEODET(M,XM,DM,TYPESD,NFNOPE,NINOPE)
C  ..................................................................
C  SUBROUTINE GEODET : TEST DES VOLUMES OU SURFACES DES ELEMENTS
C  ..................................................................
C  PARAMETRES D ENTREE :
C  ---------------------
C  M,XM,DM   : LE SUPER TABLEAU
C  NF(NI)NOPE: LA S.D.E. NOPO OU GEOM
C  TYPESD    : NOPO OU GEOM
C  PARAMETRES DE SORTIE :
C  ----------------------
C  IER       : 0 OK    1 : UN ELEMENT AU MOINS EST INCORRECT
C  ..................................................................
C   P.L. GEORGE .  INRIA . FEVRIER 1984
C  ..................................................................
      CHARACTER*4 CHAR4,TYPESD
      DOUBLE PRECISION DM(*)
      DIMENSION M(*),XM(*),NZNOPO(19)
      COMMON/TRAVA1/NTITRE(20),IFIL1(9),IMPRE,IFIL(3)
  100 FORMAT(1X,78('&'),/,' MODULE GEODET : ',20A4,/,1X,78('&'))
  110 FORMAT(1X,' %% ERREUR GEODET : UN ELEMENT AU MOINS EST FAUX ')
  210 FORMAT(1X,' %% ERROR GEODET : ONE ELEMENT IS AT LEAST WRONG ')
  120 FORMAT(1X,' ** INFO GEODET : TEST OK ')
  220 FORMAT(1X,' ** INFO GEODET : ALL IS RIGHT ')
  140 FORMAT(1X,78('&'),/,' FIN DU MODULE GEODET',/,1X,78('&'))
  240 FORMAT(1X,78('&'),/,' ENF OF MODULE GEODET',/,1X,78('&'))
      IMPRIM = IINFO('IMPRIMANTE')
      ILANG  = IINFO('LANGUE')
      IF (IMPRE.GT.0) WRITE (IMPRIM,100) NTITRE
C
      IF ( TYPESD .EQ. 'NOPO' ) THEN
         CALL SDREST(M,'NOPO',NFNOPE,NINOPE,NZNOPO,19,NCNOPO,ICNOPO) 
         IANOP2 = M( ICNOPO + 8 )
         IANOP4 = M( ICNOPO + 14 )
         IANOP5 = M( ICNOPO + 17 )
         NDIM  = M(IANOP2)
         IF ( NDIM .EQ. 2 ) THEN
              CALL VOLU2D(M(IANOP2),M(IANOP4),M(IANOP5),IER)
         ELSE IF ( NDIM .EQ. 3 ) THEN
              CALL VOLU3D(M(IANOP2),M(IANOP4),M(IANOP5),IER)
         END IF
      ELSE IF ( TYPESD .EQ. 'GEOM' ) THEN
C
      ELSE
C
      END IF
C
       IF ( IER .EQ. 0 ) THEN
          IF ( ILANG.EQ.1 ) THEN
             WRITE (IMPRIM,220)
          ELSE
            WRITE (IMPRIM,120)
         END IF
      ELSE
         IF ( ILANG.EQ.1 ) THEN
            WRITE (IMPRIM,210)
         ELSE
            WRITE (IMPRIM,110)
         END IF
      END IF
      IF (IMPRE.GT.0) THEN
         IF ( ILANG.EQ.1 ) THEN
            WRITE (IMPRIM,240)
         ELSE
            WRITE (IMPRIM,140)
         END IF
      END IF
      END
