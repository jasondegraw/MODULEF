      SUBROUTINE MAOBJE(M,XM,NCGE,NDIM1,IREF,NFNOPO,NINOPO)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   : MAILLER LE TRIANGLE UNITE , LE QUADRANGLE UNITE
C  ---       UNE CHARNIERE UNITEE ... ( A DEVELOPPER )
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN :
C  --
C  M,XM       : LE SUPER TABLEAU
C  NCGE       : TYPE DE L'ELEMENT 
C  NDIM1       : SA DIMENSION (2 OU 3 AU CHOIX POUR NCGE < 5)
C  IREF       : 0 , TOUTES LES REFERENCES SONT MISES A ZERO
C               1 , CHAQUE REFERENCE EST DIFFERENCIEE  ( COMME GEL3D1 )
C  NF(NI)NOPO : FICHIER ET NIVEAU DE LA S.D.S. NOPO
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR :  P.L. GEORGE .  INRIA .  JANVIER 85
C  ..................................................................
      CHARACTER*4 CHAR4,NOM11,NOM22,NOM33
      DIMENSION M(*),XM(*),NZNOPO(19)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVA1/NTITRE(20),IFIL1(9),IMPRE,IFIL(3)
      COMMON/ALNOPO/NENOPO,NNOP0,IANOP0,LNOP0,NNOP1,IANOP1,LNOP1,
     +                     NNOP2,IANOP2,LNOP2,NNOP3,IANOP3,LNOP3,
     +                     NNOP4,IANOP4,LNOP4,NNOP5,IANOP5,LNOP5
      EQUIVALENCE (NZNOPO(1),NENOPO)
  100 FORMAT(1X,78('&'),/,' MODULE MAOBJE : ',20A4,/,1X,78('&'))
  110 FORMAT(/' MAILLAGE D''UN ELEMENT UNITE DE CODE (NCGE) : ',I6)
  150 FORMAT( ' TYPE DE L''ELEMENT    : ',3A4)
  120 FORMAT( ' DIMENSION DE L''ESPACE               (NDIM) : ',I6)
  130 FORMAT(' %% ERREUR MAOBJE : CAS NON PREVU   (NCGE) : ',I6)
  140 FORMAT(1X,78('&'),/,' FIN DU MODULE MAOBJE',/,1X,78('&'))
C
      IF (IMPRE.GT.0) WRITE (IMPRIM,100) NTITRE
      IF ( IMPRE .GE. 2 ) WRITE (IMPRIM,110) NCGE
      CALL TYPGEL(NCGE,NOM1,NOM2,NOM3)
      NOM11 = CHAR4(NOM1)
      NOM22 = CHAR4(NOM2)
      NOM33 = CHAR4(NOM3)
      IF ( IMPRE .GE. 2 ) WRITE (IMPRIM,150) NOM11,NOM22,NOM33
C
C  ADRESSAGES
C
      NE    = 1
      NP    = NBSOME(NCGE)
      NA    = NBARET(NCGE)
      NF    = NBFACE(NCGE)
      NDIM = 2
      IF ( NCGE .GE. 5  .AND.  NCGE .LT. 8 ) NDIM = 3
      NDIM = MAX(NDIM,NDIM1)
      IF ( IMPRE .GE. 2 ) WRITE (IMPRIM,120) NDIM
      LCOO  = NDIM * NP
      IACOO = 0
      CALL READRE(2,'XCOO',IACOO,LCOO,M,NRET)
      IADES = 0
      LDES  = 2 + 2*NP + NA + NF
      CALL READRE(1,'AUX ',IADES,LDES,M,NRET)
      IAREFF = IADES + 2 + NP
      IAREFA = IAREFF + NF
      IAREFS = IAREFA + NA
C
      DO 1 J=1,LDES
         M(IADES+J-1) = 0
    1 CONTINUE
      DO 2 J=1,LCOO
         XM(IACOO+J-1) = 0.0
    2 CONTINUE
C
      M( IADES     ) = NCGE
      M( IADES + 1 ) = 1
      DO 3 J=1,NP
         M( IADES + J + 1 ) = J
    3 CONTINUE
      IF ( IREF .EQ. 1 ) THEN
         LONG = LDES - NP - 2
         DO 4 J=1,LONG
            M( IADES + J + NP + 1 ) = J
    4    CONTINUE
      END IF
      IF ( NCGE .EQ. 2 ) THEN 
         IF ( NDIM .EQ. 2 ) THEN
            XM( IACOO + 2 ) = 1. 
         ELSE
            XM( IACOO + 3 ) = 1. 
         END IF
      ELSE IF ( NCGE .EQ. 3 ) THEN
         IF ( NDIM .EQ. 2 ) THEN
            XM( IACOO + 2 ) = 1.
            XM( IACOO + 5 ) = 1.
         ELSE
            XM( IACOO + 3 ) = 1.
            XM( IACOO + 7 ) = 1.
         END IF
      ELSE IF ( NCGE .EQ. 4 ) THEN
         IF ( NDIM .EQ. 2 ) THEN
            XM( IACOO + 2 ) = 1.
            XM( IACOO + 4 ) = 1.
            XM( IACOO + 5 ) = 1.
            XM( IACOO + 7 ) = 1.
         ELSE
            XM( IACOO + 3 ) = 1.
            XM( IACOO + 6 ) = 1.
            XM( IACOO + 7 ) = 1.
            XM( IACOO + 10 ) = 1.
         END IF
      ELSE IF ( NCGE .EQ. 5 ) THEN
         DO 5 J=3,11,4
            XM( IACOO + J ) = 1.
    5    CONTINUE
      ELSE IF ( NCGE .EQ. 6 ) THEN
         DO 6 J=3,11,4
            XM( IACOO + J ) = 1.
    6    CONTINUE
         DO 7 J=12,16,2
            XM( IACOO + J ) = 1.
    7    CONTINUE
         XM( IACOO + 17 ) = 1.
      ELSE IF ( NCGE .EQ. 7 ) THEN
         DO 8 J=17,20
            XM( IACOO + J ) = 1.
    8    CONTINUE
         XM( IACOO +  3 ) = 1.
         XM( IACOO +  6 ) = 1.
         XM( IACOO +  7 ) = 1.
         XM( IACOO + 10 ) = 1.
         XM( IACOO + 14 ) = 1.
         XM( IACOO + 15 ) = 1.
         XM( IACOO + 22 ) = 1.
         XM( IACOO + 23 ) = 1.
      ELSE IF ( NCGE .EQ. 9 ) THEN
         XM( IACOO    ) = -1.
         XM( IACOO + 3 ) = 1.
         XM( IACOO + 4 ) = 1.
      ELSE IF ( NCGE .NE. 1 ) THEN
         WRITE (IMPRIM,130) NCGE
      END IF
C
C      APPEL DE CONOPO
C      ---------------
      IMPRES = IMPRE
      IMPRE  = MAX ( IMPRE-5,0)
      CALL CONOPO(M,M,NDIM,NE,NP,IADES,IAREFS,IAREFA,IAREFF,IACOO,
     +            NFNOPO,NINOPO)
      IMPRE = IMPRES
      CALL TUER('XCOO',M)
      CALL TUER('AUX ',M)
      IF (IMPRE.GT.0) WRITE (IMPRIM,140)
      END
