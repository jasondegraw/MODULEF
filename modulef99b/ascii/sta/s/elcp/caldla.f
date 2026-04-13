      SUBROUTINE CALDLA(CB,DLA,X21)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                  S.P.CALDLA
C                 ------------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCULE LA VALEUR DU VECTEUR LAMBDA ET EVENTUELLEMENT CELLES DE
C ----- SES DERIVEES PREMIERES ET SECONDES EN X AU POINT DE COORDONNEES
C       BARICENTRIQUES(CB). CALCUL PAR BLOC:
C        [LAMBDA1] P1-LAGRANGE
C        [LAMBDAH] P3-HERMITE
C PARAMETRES D'ENTREES :
C ----------------------
C    CB   :LA VALEUR DE LAMBDA (COORDONNEES BARICENTRIQUES) EN 1
C          POINT D'INTEGRATION NUMERIQUE
C    X21  :LA LONGUEUR DU SEGMENT
C PARAMETRES DE SORTIES :
C -----------------------
C    DLA  :MATRICE DLA(8,7)CONTENENT LES VALEURS DU VECTEUR LAMBDA
C          P1-LAGRANGE,P3-HERMITE ET DE SES DERIVEES
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR: S.MEHREZ UNIV. DE NICE ET INRIA OCT. 1986
C ......................................................................
      DOUBLE PRECISION CB,DLA1(2,2),DLAH(4,3),DLA(8,7),CB1,CB2,C1(4),
     +                 C2(4),C3(4),C4(4),X21
      DATA C1/2.D0,-2.D0,1.D0,-1.D0/,C2/-3.D0,3.D0,-2.D0,1.D0/
      DATA C3/0.D0,0.D0,1.D0,0.D0/,C4/1.D0,0.D0,0.D0,0.D0/
      CALL AZEROD(2,2,1,DLA1)
      CALL AZEROD(4,3,1,DLAH)
      CALL AZEROD(8,7,1,DLA)
C
C        P1-LAGRANGE :
C       --------------
      DLA1(2,1)=CB
      DLA1(1,1)=1.D0-CB
      DLA1(2,2)=1.D0/X21
      DLA1(1,2)=-1.D0/X21
C
C        P3-HERMITE :
C       -------------
      CB1=CB**2
      CB2=CB**3
      DO  10  I=1,4
      DLAH(I,1)=C1(I)*CB2+C2(I)*CB1+C3(I)*CB+C4(I)
      DLAH(I,2)=(3.D0*C1(I)*CB1+2.D0*C2(I)*CB+C3(I))/X21
      DLAH(I,3)=(6.D0*C1(I)*CB+2.D0*C2(I))/(X21**2)
   10 CONTINUE
C
C        P1-LAGRANGE + P3-HERMITE :
C       ---------------------------
      DO  20  I=1,2
      DO  20  J=1,2
      I1=I+2
      J1=J+2
      DLA(I,J)=DLA1(I,J)
      DLA(I1,J1)=DLA1(I,J)
   20 CONTINUE
      DO  30 I=1,4
      DO  25  J=1,3
      I2=I+4
      J2=J+4
      DLA(I2,J2)=DLAH(I,J)
   25 CONTINUE
   30 CONTINUE
      END
