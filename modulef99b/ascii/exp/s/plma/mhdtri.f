      SUBROUTINE MHDTRI(JT,C,NU,TORUS,A,AIRA,AIRB)
C ----------------------------------------------------------------------
C
C     SOUS-PROGRAMME MHDTRI
C
C ----------------------------------------------------------------------
C
C     BUT:
C     ---
C     CALCULS ELEMENTAIRES SUR UN TRIANGLE
C
C     ARGUMENTS D'ENTREE:
C     ------------------
C     JT=NUMERO DU TRIANGLE,C=VECTEUR DES COORDONNEES DES SOMMETS DE LA
C     TRIANGULATION,NU=NUMEROS DES SOMMETS DE CHAQUE TRIANGLE
C     TORUS (T/F) :CAS TORIQUE OU CAS CYLINDRIQUE
C
C     ARGUMENTS DE SORTIE:
C     -------------------
C     A(9): PRODUITS SCALAIRES DES GRADIENTS DES FONCTIONS DE BASE
C     AIRA: INTEGRALE DE X1 (CAS TORIQUE) OU INTEGRALE DE 1.(CAS CYLINDR
C     AIRB: INTEGRALE DE 1/X1 (CAS TORIQUE) OU INTEGRALE DE 1. (CYLINDRE
C
C     REMARQUES:
C     ---------
C
C     A,AIRA,AIRB SONT EN DOUBLE PRECISION
C
C ----------------------------------------------------------------------
C     PROGRAMMEUR: MICHEL SERMANGE,INRIA,JANVIER 82
C ----------------------------------------------------------------------
C
C
      DOUBLE PRECISION X(6),GRAD(6),A(9),AIRA,AIRB,DET
      LOGICAL TORUS
      DIMENSION C(*),NU(*),IP1(6),IP2(6)
      DATA IP1/4,5,6,1,2,3/
      DATA IP2/6,3,2,5,4,1/
      JT3=JT*3-3
      I2=-2
      DO 1 I = 1 , 3
      II=NU(I+JT3)*2-2
      I2=I2+2
      X(1+I2)=C(1+II)
      X(2+I2)=C(2+II)
    1 CONTINUE
      DET=X(1)*X(4)+X(2)*X(5)+X(3)*X(6)-X(1)*X(6)-X(2)*X(3)-X(4)*X(5)
      AIRA=DABS(DET)*0.5D0
      AIRB=AIRA
      DO 6 I=1,6
    6 GRAD(I)=(X(IP1(I))-X(IP2(I)))/DET
      J=0
      I2=-2
      DO 7 I = 1 , 3
      I2=I2+2
      K2=-2
      DO 7 K = 1 , 3
      J=J+1
      K2=K2+2
    7 A(J)=GRAD(1+I2)*GRAD(1+K2)+GRAD(2+I2)*GRAD(2+K2)
      IF(.NOT.TORUS) RETURN
      AIRB=1.D0/X(1)+1.D0/X(3)+1.D0/X(5)
      AIRB=AIRA*AIRB/3.D0
      AIRA=AIRA*(X(1)+X(3)+X(5))/3.D0
C
      RETURN
C
      END
