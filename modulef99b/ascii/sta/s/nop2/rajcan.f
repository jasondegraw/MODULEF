      SUBROUTINE RAJCAN(XC,YC,XMIL,YMIL,XA,YA,XB,YB,DISTAB,DISOPT,
     +                  MAXCAN,NBCAND,NOCAND,XYCAND,DISTC)

C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : RAJOUTE A LA FIN DE LA LISTE DES CANDIDATS LE(S) POINT(S) CI,
C ---   I=1,NBPCI, INTERIEUR(S) AU TRIANGLE ABC ET PLACE(S) SUR LA
C       HAUTEUR ISSUE DE C (C1=C).
C
C IN :
C --
C XC,YC  : COORDONNEES DU SOMMET IDEAL C.
C XMIL,YMIL : COORDONNEES DU MILIEU DU SEGMENT [AB].
C MAXCAN : TAILLE MAXIMALE DES TABLEAUX DES CANDIDATS.
C
C IN / OUT :
C --------
C NBCAND : NOMBRE DE CANDIDATS.
C NOCAND : TABLEAU DES NUMEROS DES CANDIDATS.
C XYCAND : TABLEAU DES COORDONNEES DES CANDIDATS.
C DISTC  : TABLEAU DES DISTANCES DES CANDIDATS AU SOMMET IDEAL C.
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : E. SEVENO - INRIA 1992
C ......................................................................
              
      INTEGER MAXCAN,NBCAND,NOCAND(MAXCAN)
      REAL XC(3),YC(3),XMIL,YMIL,XYCAND(2,MAXCAN),DISTC(MAXCAN)
      REAL XA,YA,XB,YB,DISTAB,DISOPT
      INTEGER I,J,NBPCI
      PARAMETER (NBPCI=1)
      REAL DX,DY
C      INTEGER TAB(3,0:5)
C      INTEGER IC
C      SAVE IC
C      DATA IC/0/
C      DATA TAB/1,2,3 ,1,3,2 ,2,3,1 ,2,1,3 ,3,2,1 ,3,1,2/
       
C      IC=MOD(IC+1,6)
C      DO 99 L=1,3
C      K=TAB(L,IC)
C      GOTO(1,2,3),K
C1     CONTINUE
      DX = (XMIL-XC(1)) / NBPCI
      DY = (YMIL-YC(1)) / NBPCI
      DO 10 I = 1,NBPCI
        J = NBCAND + I
        NOCAND(J) = 0
        XYCAND(1,J) = XC(1) + (I-1)*DX
        XYCAND(2,J) = YC(1) + (I-1)*DY
        DISTC(J) = SQRT((XYCAND(1,J)-XC(1))*(XYCAND(1,J)-XC(1))
     +                 +(XYCAND(2,J)-YC(1))*(XYCAND(2,J)-YC(1)))
10    CONTINUE
      NBCAND = NBCAND + NBPCI
C      GOTO 99

C     RAJOUTE DES POINTS EN FACE DES 2 EXTREMITEES DE A B
C2     CONTINUE
      DX = (XA-XC(2)) / NBPCI
      DY = (YA-YC(2)) / NBPCI
      DO 11 I = 1,NBPCI
        J = NBCAND + I
        NOCAND(J) = 0
        XYCAND(1,J) = XC(2) + (I-1)*DX
        XYCAND(2,J) = YC(2) + (I-1)*DY
        DISTC(J) = SQRT((XYCAND(1,J)-XC(2))*(XYCAND(1,J)-XC(2))
     +                 +(XYCAND(2,J)-YC(2))*(XYCAND(2,J)-YC(2)))
11    CONTINUE
      NBCAND = NBCAND + NBPCI
C      GOTO 99
             
C3     CONTINUE
      DX = (XB-XC(3)) / NBPCI
      DY = (YB-YC(3)) / NBPCI
      DO 12 I = 1,NBPCI
        J = NBCAND + I
        NOCAND(J) = 0
        XYCAND(1,J) = XC(3) + (I-1)*DX
        XYCAND(2,J) = YC(3) + (I-1)*DY
        DISTC(J) = SQRT((XYCAND(1,J)-XC(3))*(XYCAND(1,J)-XC(3))
     +                 +(XYCAND(2,J)-YC(3))*(XYCAND(2,J)-YC(3)))
12    CONTINUE
      NBCAND = NBCAND + NBPCI

C99    CONTINUE
      END

