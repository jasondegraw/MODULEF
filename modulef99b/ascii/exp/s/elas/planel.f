      SUBROUTINE PLANEL(NOP5,NCOPNP,NDIM,NE,COOR,X,PIZ)
C ******************************************************* C
C                 S.P. PLANEL                             C
C                 -----------                             C
C ******************************************************* C
C                                                         C
C BUT : CALCULER, POUR CHAQUE ELEMENT, L EQUATION DE SON  C
C ---   PLAN SOUS LA FORME (NORMALISEE):                  C
C       A*X + B*Y + C*Z + D = 0                           C
C                                                         C
C PARAMETRES D ENTREE                                     C
C -------------------                                     C
C   NOP5: (CFR. S.D.E. NOPO)                              C
C NCOPNP: =1 =>COINCIDENCE DE NOEUDS ET POINTS PARTOUT    C
C         =0   SINON                                      C
C   NDIM: DIMENSION DE L ESPACE (NDIM=3 )                 C
C     NE: NBRE TOTAL D ELEMENTS                           C
C   COOR: TABLEAU DES COORDONNEES DES POINTS(S.D.E. COOR) C
C      X: TABLEAU AUXILIAIRE DES COORDONNEES DES SOMMETS  C
C         DANS CHAQUE ELEMENT                             C
C                                                         C
C PARAMETRES RESULTATS                                    C
C --------------------                                    C
C    PIZ: TABLEAU REEL DOUBLE PRECISION DES PLANS DES     C
C         ELEMENTS. DANS L ELEMENT IE ON A:               C
C         PIZ((IE-1)*3+1)= A                              C
C         PIZ((IE-1)*3+2)= B                              C
C         PIZ((IE-1)*3+3)= C                              C
C ******************************************************* C
C                                                         C
C  PROGRAMMEURS: LUCIA DELLA CROCE-DONATELLA MARINI       C
C                IAN-CNR  PAVIA MAI 1981              C
C ******************************************************* C
      DOUBLE PRECISION PIZ,A,B,C,AUS,X1,X2,X3,Y1,Y2,Y3,
     +                 Z1,Z2,Z3
      DIMENSION NOP5(*),COOR(*),PIZ(*),X(3,*)
      IZ=0
      IA=0
      DO 4 IE=1,NE
      NMAE=NOP5(IA+2)
      NNO=NOP5(IA+4)
      IF(NCOPNP.EQ.1) GO TO 1
      IA=IA+NNO+1
    1 NPO=NOP5(IA+4)
      DO 3 I=1,3
      J=NOP5(IA+4+I)
      IAC=NDIM*(J-1)
      DO 2 K=1,NDIM
    2 X(I,K)=COOR(IAC+K)
    3 CONTINUE
C
C  CONSTRUCTION DE PIZ
C
      X1=DBLE(X(1,1))
      Y1=DBLE(X(1,2))
      Z1=DBLE(X(1,3))
      X2=DBLE(X(2,1))
      Y2=DBLE(X(2,2))
      Z2=DBLE(X(2,3))
      X3=DBLE(X(3,1))
      Y3=DBLE(X(3,2))
      Z3=DBLE(X(3,3))
      A=Y1*(Z2-Z3)-Y2*(Z1-Z3)+Y3*(Z1-Z2)
      B=-X1*(Z2-Z3)+X2*(Z1-Z3)-X3*(Z1-Z2)
      C=X1*(Y2-Y3)-X2*(Y1-Y3)+X3*(Y1-Y2)
C
C  EQUATION NORMALISEE
C
      AUS=DSQRT(A*A+B*B+C*C)
      PIZ(IZ+1)=A/AUS
      PIZ(IZ+2)=B/AUS
      PIZ(IZ+3)=C/AUS
      IZ=IZ+3
      IA=IA+NPO+4+NMAE
    4 CONTINUE
      END
