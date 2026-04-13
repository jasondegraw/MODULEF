      SUBROUTINE PROJER(XM,NARET,NA,XYZ,XYZINT,LXINT,NBFRON,NNFRON,
     +   FONINT,FFRONT)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                     S.P. PROJER ( RETRIN )
C                     -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCUL DES COORDONNEES DES POINTS PROJETES POUR RETRIN
C -----
C
C PARAMETRES D'ENTREE :
C ---------------------
C XM        : SUPER TABLEAU
C NARET     : TABLEAU DES ARETES
C NA        : NOMBRE D'ARETES
C XYZ       : TABLEAU DES COORDONNEES
C LXINT     : LONGUEUR DISPONIBLE POUR LE TABLEAU XYZINT
C NBFRON    : NOMBRE DE NUMEROS DE COURBES FRONTIERES
C NNFRON    : TABLEAU DES NUMEROS DE COURBES FRONTIERES
C FFRONT    : NOM DE LA FONCTION FFRONT
C
C PARAMETRES DE SORTIE :
C ----------------------
C XYZINT    : TABLEAU DES COORDONNEES INTERMEDIAIRES
C LXINT     : LONGUEUR DU TABLEAU XYZINT
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : F.PISTRE   INRIA    08/83
C ....................................................................
      LOGICAL FONINT
      EXTERNAL FFRONT
      DIMENSION XM(*),NARET(7,*),XYZ(3,*),XYZINT(3,*),NNFRON(*)
 1000 FORMAT(' %% ERREUR PROJER : TABLEAU M TROP PETIT')
      IF (NBFRON .EQ. 0) RETURN
      IXINT = 0
      LXI   = 1
      DO 30 I=1,NA
         NREF = NARET(6,I)
         DO 5 J=1,NBFRON
            IF (NREF .EQ. NNFRON(J)) GO TO 10
    5    CONTINUE
         GO TO 30
   10    CONTINUE
         NN  = NARET(4,I)
         NN1 = NN - 1
         NN2 = NN - 2
         NARET(3,I) = 1000000 + LXI
         LXI = LXI + 3*NN2
            IF (LXI .GT. LXINT) THEN
               WRITE(IINFO('I'),1000)
               STOP
            END IF
         NP1 = NARET(1,I)
         NP2 = NARET(2,I)
         X1  = XYZ(1,NP1)
         Y1  = XYZ(2,NP1)
         X2  = XYZ(1,NP2)
         Y2  = XYZ(2,NP2)
         CALL PROJE2(XM,XYZ(1,NP1),XYZ(2,NP1),X1,Y1,X2,Y2,X1,Y1,NREF,
     +               FFRONT,I,FONINT)
         CALL PROJE2(XM,XYZ(1,NP2),XYZ(2,NP2),X1,Y1,X2,Y2,X2,Y2,NREF,
     +               FFRONT,I,FONINT)
         X1  = XYZ(1,NP1)
         Y1  = XYZ(2,NP1)
         X2  = XYZ(1,NP2)
         Y2  = XYZ(2,NP2)
         HX  = (X2 - X1) / NN1
         HY  = (Y2 - Y1) / NN1
         DO 20 J=1,NN2
            X = X1 + J*HX
            Y = Y1 + J*HY
            IXINT = IXINT + 1
            CALL PROJE2(XM,XYZINT(1,IXINT),XYZINT(2,IXINT),X1,Y1,X2,Y2,
     +                  X,Y,NREF,FFRONT,I,FONINT)
            XYZINT(3,IXINT) = 0.
   20    CONTINUE
   30 CONTINUE
      LXINT = LXI - 1
      END
