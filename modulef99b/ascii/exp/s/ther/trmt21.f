      SUBROUTINE TRMT21(NOCAL,NOTELM,NMMAST,NTYTA,NINDI,NSTOC,
     +                  NDSDE,X,Y,
     +                  SURFAC,LSURFA,ARET,LARET,NOREF,AE)
C   +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   BUT : CALCULE LA MATRICE ELEMENTAIRE DE RIGIDITE POUR UN PROBLEME
C   ---   THERMIQUE EN FORMULATION MIXTE , ELEMENT : TRIAMT21
C   PARAMETRES D'ENTREE :  VOIR TR2P1D
C   -------------------
C   PARAMETRE RESULTAT :
C   ------------------
C   AE : MATRICE ELEMENTAIRE DE RIGIDITE DE L ELEMENT
C        SEULE LA PARTIE SUPERIEURE DE HAUT EN BAS,
C        DE LA GAUCHE VERS LA DROITE,EST STOCKEE
C   ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR :  DUPUY J M LAN189 PARIS JANVIER 1980
C   ....................................................................
      PARAMETER (LVALMX=810)
      INTEGER    NOREF(*),NOTELM(*)
      DOUBLE PRECISION AI,AAE,AT,CT,BT,TB,CI,A,XK,DETAI
     +                ,SURFAC,ARET,AE
      DIMENSION X(*),Y(*),SURFAC(*),ARET(*),AE( *)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/THELA0/INDICV,INDICS,INDICA,INDICP(7),XK(3),A(3),DETAI,
     +AI(2,2),AAE(6,2),AT(6),CT(6),BT(6,3),TB(3,6),CI(6,3),D,NTM,NA,NL,
     +SENS(3),I,J,K,II,JJ,I1,J1,I2,J2,XX(3),YY(3),D1,D2,D3,N1,
     +VAL(LVALMX)
C
  200 FORMAT(' %% ERREUR TRMT21 : DETERMINANT DE LA CONDUCTIVITE = 0 ' )
C
      NTYTA  = IINFO('REEL2')
      CALL TYPMOT(NTYTA,NBREMO)
C
      NMMAST = 21*NBREMO
      NSTOC  = 1
      IF ( NOCAL .LE. 1 ) THEN
         NINDI  = 1
         LSURFA = 3*NBREMO
         LARET  = 2*NBREMO
         RETURN
      END IF
C
      IF (ABS(NOTELM(1)) .GE. 20) THEN
         LVAL   = 1
         IF (NOTELM(1) .LT. 0) LVAL = 3
         CALL SPUTTH('COND',NDSDE,(X(1)+X(2)+X(3))/3.,
     +      (Y(1)+Y(2)+Y(3))/3.,0.,LVAL,VAL)
         DO 1 I = 1,LVAL
    1    SURFAC(I) = VAL(I)
      END IF
C
      IF ( NOTELM(1) .GT. 0 ) THEN
C        -- CAS ISOTROPE
         XK(1)=1.D0/SURFAC(1)
         XK(2)=0.D0
         XK(3)=XK(1)
      ELSE
C        --  CAS ANISOTROPE
         XK(1)=SURFAC(1)*SURFAC(3)-SURFAC(2)**2
         IF ( XK(1) .EQ. 0 ) THEN
            WRITE (IMPRIM,200)
            STOP
         END IF
         XK(2)=-SURFAC(2)/XK(1)
         XK(3)=SURFAC(1)/XK(1)
         XK(1)=SURFAC(3)/XK(1)
      END IF
C
      CALL CRMT21(X,Y,ARET,AE,NOREF,NOTELM)
      INDICA=0
      END
