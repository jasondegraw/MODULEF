      SUBROUTINE CDLAMC(CB,DLAM2,DLAM3)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                      S.P.  CDLAMC (ELEMENT DE COQUE 'TRIA DKTC')
C                      ------------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCULE DE LA MATRICE  ^ LAMBD ^  PAR BLOCS :
C ---                                34*13
C       ^ DLAM2 ^  ,  ^ DLAM3 ^
C              6*3          10*1
C       AU POINT DE COORDONNES BARYCENTRIQUES (CB(1),CB(2),CB(3))
C
C PARAMETRES D'ENTREE :
C -------------------
C  CB   : TABLEAU DES 3 COORDONNEES BARYCENTRIQUES
C
C PARAMETRES DE SORTIE :
C --------------------
C  ^ DLAM2 ^ , ^ DLAM3 ^
C         6*3        10*1
C
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : PILAR MATO (SANTIAGO DE COMPOSTELA) * INRIA, AOUT 1986 *
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
      DIMENSION IA(4),ISIG(2)
      DOUBLE PRECISION CB(3),BG,DELTA,DELI,DLA,DLAM2(6,3),DLAM3(10)
      COMMON/THELA0/NW1(12),DELTA,BG(2,3),NW2(998)
      DATA IA/2,3,1,2/
      DATA ISIG/-1,1/
C
      DELI = 1.D0/DELTA
      DO 1 J = 2, 3
        DO 2 I = 1, 3
          I1 = IA(I)
          I2 = IA(I+1)
          IF(J.EQ.3) GO TO 3
          DLAM2(I,1)   = CB(I)*CB(I)
          DLA = DLAM2(I,1)
          DLAM2(I+3,1) = CB(I1)*CB(I2)
          DLAM3(I)     = DLA*CB(I)
          DLAM3(2+2*I) = DLA*CB(I2)
          DLAM3(3+2*I) = DLA*CB(I1)
    3     DLAM2(I,J)   = 2.D0*DELI*ISIG(J-1)*BG(-J+4,I)*CB(I)
          DLAM2(I+3,J) = ISIG(J-1)*DELI*(CB(I1)*BG(-J+4,I2)+
     &                   CB(I2)*BG(-J+4,I1))
    2   CONTINUE
    1 CONTINUE
      DLAM3(10) = CB(1)*CB(2)*CB(3)
      RETURN
      END
