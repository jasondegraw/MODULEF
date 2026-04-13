      SUBROUTINE TNCLTR(NDSM,BE,SURFAF,X,Y)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DES SECONDS MEMBRES ELEMENTAIRES
C  ---   (ELEMENT DE CLOUGH-TOCHER REDUIT)
C  PARAMETRES D'ENTREE
C        NDSM - NBRE DES CAS DE CHARGE
C        SURFAF - VALEURS DE LA PRESSION AUX SOMMETS DE L'ELEMENT
C        X,Y    - COORDONNEES DES POINTS DE L'ELEMENT
C  PARAMETRE RESULTAT
C        BE - TABLEAU DES SECONDS MEMBRES
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C        PROGRAMMEUR - ** C. CHINOSI ** - ISTITUTO DI MATEMATICA -
C                                         PAVIA - OCTOBRE 1982
C ....................................................................
      DOUBLE PRECISION BE,SURFAF,F
      DIMENSION BE(NDSM,*),SURFAF(*),X(*),Y(*),F(3),XI(3),YI(3),P(3)
      COMMON/THELA0/NN(14),SOL(30,9),NNN(740)
      XI(1)=(X(2)+X(3))*0.5
      YI(1)=(Y(2)+Y(3))*0.5
      XI(2)=(X(3)+X(1))*0.5
      YI(2)=(Y(3)+Y(1))*0.5
      XI(3)=(X(1)+X(2))*0.5
      YI(3)=(Y(1)+Y(2))*0.5
      DO 3 K=1,NDSM
      J1 = K
      J2 = K + NDSM
      J3 = K + 2 * NDSM
      F(1)=0.5*(SURFAF(J2)+SURFAF(J3))
      F(2)=0.5*(SURFAF(J3)+SURFAF(J1))
      F(3)=0.5*(SURFAF(J1)+SURFAF(J2))
      DO 2 J=1,9
      BE(K,J)=0.D0
      KI=0
      DO 1 I=1,3
      X1=XI(I)
      Y1=YI(I)
      X11=X1*X1
      Y11=Y1*Y1
      P(I)=SOL(KI+1,J)+SOL(KI+2,J)*X1+SOL(KI+3,J)*Y1+SOL(KI+4,J)*X11+
     +SOL(KI+5,J)*X1*Y1+SOL(KI+6,J)*Y11+SOL(KI+7,J)*X11*X1+SOL(KI+8,J)*
     +Y11*Y1+SOL(KI+9,J)*X11*Y1+SOL(KI+10,J)*X1*Y11
      KI=KI+10
      BE(K,J)=BE(K,J)+P(I)*F(I)
    1 CONTINUE
    2 CONTINUE
    3 CONTINUE
      END
