      SUBROUTINE TRMQ10(NOCAL,NOTELM,NMMAST,NTYTA,NINDI,NSTOC,
     +                  NDSDE,X,Y,
     +                  SURF,LSURF,ARET,LARET,NOREF,AE)
C   ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT  : CALCULE LA MATRICE ELEMENTAIRE DE RIGIDITE POUR UN PROBLEME
C   ---    THERMIQUE EN FORMULATION MIXTE , ELEMENT : QUADMQ10
C   PARAMETRES D'ENTREE :  VOIR TR2P1D
C   -------------------
C   PARAMETRE RESULTAT :
C   ------------------
C   AE : MATRICE ELEMENTAIRE DE RIGIDITE DE L ELEMENT
C        SEULE LA PARTIE SUPERIEURE DE HAUT EN BAS,
C        DE LA GAUCHE VERS LA DROITE,EST STOCKEE
C   ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : DUPUY J M LAN189 JANVIER 1980
C   ....................................................................
      DOUBLE PRECISION AE,ARET,AA,BB,CC,AA1,AA2,AA3,XK,DET,D,SURF
      INTEGER  NOREF(*),NOTELM(*)
      DIMENSION X(*),Y(*),SURF(*),ARET(*),AE( *)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON /THELA0/INDICV,INDICS,INDICA,INDICP(7),XK(3),XX(4)
     +    ,YY(4),SENS(4),AA1(4),AA2(4),AA3(4),AA(3),BB(4),CC(3),
     +     A,B,C,INT,D,DET,I,J,II,K,ZZ,D1,D2,D3,D4,VAL(935)
  200 FORMAT(' %% ERREUR TRMQ10 : DETERMINANT DE LA CONDUCTIVITE = 0 ')
C
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      NMMAST = 10*NBREMO
      NSTOC  = 1
      IF ( NOCAL .LE. 1 ) THEN
         NINDI = 1
         LSURF = 3*NBREMO
         LARET = NBREMO
         RETURN
      END IF
C
      IF (ABS(NOTELM(1)) .GE. 20) THEN
         LVAL   = 1
         IF (NOTELM(1) .LT. 0) LVAL = 3
         CALL SPUTTH('COND',NDSDE,(X(1)+X(2)+X(3)+X(4))/4.,
     +      (Y(1)+Y(2)+Y(3)+Y(4))/4.,0.,LVAL,VAL)
         DO 1 I = 1,LVAL
    1    SURF(I) = VAL(I)
      END IF
C
      IF ( NOTELM(1) .GT. 0 ) THEN
C        --  CAS ISOTROPE
         XK(1)=1.D0/SURF(1)
         XK(2)=0.D0
         XK(3)=XK(1)
      ELSE
C        -- CAS ANISOTROPE
         XK(1)=SURF(1)*SURF(3)-SURF(2)**2
         IF ( XK(1) .EQ. 0 ) THEN
            WRITE (IMPRIM,200)
            STOP
         END IF
         XK(2)=-SURF(2)/XK(1)
         XK(3)=SURF(1)/XK(1)
         XK(1)=SURF(3)/XK(1)
      END IF
C
      CALL CRMQ10(X,Y,ARET,AE,NOREF,NOTELM)
      INDICA=1
      END
