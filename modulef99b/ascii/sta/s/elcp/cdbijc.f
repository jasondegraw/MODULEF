      SUBROUTINE CDBIJC(X,Y)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                      S.P.  CDBIJC (ELEMENT DE COQUE 'TRIA DKTC')
C                      ------------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCULE LE MATRICE  ^ B ^   PAR BLOCS
C ---                         21*34
C
C         ^ DA2  0   DKV1 ^
C ^ B ^ = ^  0  DA2  DKV2 ^ / ^ DA2 ^, ^ DKV1 ^, ^ DKV2 ^, ^ DKV3 ^
C         ^  0   0   DKV3 ^        6*6       6*22      6*22      9*22
C
C
C PARAMETRES D'ENTREE :
C -------------------
C  X , Y : TABLEAUX DES COORDONNEES DES 3 SOMMETS DE L' ELEMENT
C
C PARAMETRES DE SORTIE :
C --------------------
C  MATRICES  ^ DA2 ^ , ^ DKV1 ^ , ^ DKV2 ^ , ^ DKV3 ^
C
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : PILAR MATO (SANTIAGO DE COMPOSTELA) * INRIA, AOUT 1986 *
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
      DOUBLE PRECISION X21,X31,Y21,Y31,BG,DA2,DKV1,DKV2,DKV3,
     &       A3(9,10),D(9,9),DKT1(21,6),DKT2(21,6),DKT3(21,9),
     &       XI,YI,PHI(3,11,6),RA(6),ACON(3),BMIX(4,6),PVEC(3),
     &       G(4,13),R(4,13),ACOV(3,6),BCOV(3),DK3(21,10),
     &       DK1(21,6),DK2(21,6),CMVT(3),AUX,AUX1,AUX2,
     &       AUXI(21,9)
      DIMENSION X(3),Y(3),IA(4),IB(9),IC(6),ID(3),IE(3),SG(2)
      COMMON/THELA0/IF1(4),X21,X31,Y21,Y31,IF(2),BG(2,3),DA2(6,6),
     &              DKV1(6,22),DKV2(6,22),DKV3(9,22),NWW(2)
      DATA IA/2,3,1,2/
      DATA IB/2,3,4,1,3,5,1,2,6/
      DATA IC/14,15,13,15,13,14/
      DATA ID/5,4,4/
      DATA IE/6,6,5/
      DATA SG/-1.,1./
C
      DO 1 I = 1, 3
        I1       = IA(I)
        I3       = IA(I+1)
C
C                ^  X32  X13  X21 ^
C       ^ BG ^ = ^                ^
C           2*3  ^  Y32  Y13  Y21 ^
C
        BG(1,I)  = X(I3) - X(I1)
        BG(2,I)  = Y(I3) - Y(I1)
    1 CONTINUE
C
C          D'ABORD ON CALCULE :
C
C          ^ DA2 ^ , ^ A3 ^ , ^ D ^ , ^ DKT1 ^ , ^ DKT2 ^ , ^ DKT3 ^
C               6*6      9*10    9*9       21*6       21*6       21*9
C
C          APRES :
C
C          ^ DK3 ^ = ^ DKT3 ^ * ^ D ^ * ^ A3 ^
C              21*10      21*9     9*9      9*10
C
C          ^ DK1 ^ = ^ DKT1 ^ * ^ DA2 ^
C              21*6       21*6       6*6
C
C          ^ DK2 ^ = ^ DKT2 ^ * ^ DA2 ^
C              21*6       21*6       6*6
C
C          FINALLEMENT :
C
C          ^ DKV1 ^  ,  ^ DKV2 ^  ,  ^ DKV3 ^
C                6*22         6*22         9*22
C
           CALL AZEROD(6,6,1,DA2)
           CALL AZEROD(9,10,1,A3)
           CALL AZEROD(9,9,1,D)
           CALL AZEROD(21,9,1,DKT3)
           CALL AZEROD(21,6,1,DKT1)
           CALL AZEROD(21,6,1,DKT2)
C
C                      1   1   2   2
C          CALCUL DE  B  ,B  ,B  ,B   MIXTE SUR  A  ,A  ,A  ,
C                      1   2   1   2              1   2   3
C
C          B  ,B  ,B    ==>  BMIX(4,6)
C           1   2   3
C
C          NOP = 1 : ON N'UTILISERA PAS TOTALMENT LES SUBROUTINES
C                               CARTFI ET CALGEC
C
      NOP   = 1
C
      DO 2 I = 1, 6
        IF (I .GE. 4) GO TO 3
        XI = X(I)
        YI = Y(I)
        GO TO 4
    3   XI = (X(IA(I-3))+X(IA(I-2)))*.5D0
        YI = (Y(IA(I-3))+Y(IA(I-2)))*.5D0
    4   CALL CARTFI(XI,YI,PHI(1,1,I),NOP)
        CALL CALGEC(PHI(1,1,I),RA,ACON,BMIX(1,I),PVEC,G,R,
     &              ACOV,BCOV,NOP)
    2 CONTINUE
C
C
      DO 5 I = 1, 3
C
C     MATRICE ^ DA2 ^
C                  6*6
C
      DA2(I,I)     = 1.D0
      DA2(I+3,I+3) = 4.D0
      I1 = ID(I)
      I2 = IE(I)
      DA2(I,I1)    =-1.D0
      DA2(I,I2)    =-1.D0
C
C     MATRICE ^ A3 ^
C                 9*10
C
      A3(I,I)     = 1.D0
      A3(I+3,I+3) = 1.D0
      A3(I+6,I+6) = 1.D0
      A3(I,2+2*I) = 3.D0
      A3(I,3+2*I) = 3.D0
      A3(I,10)    = 2.D0
      A3(I+3,10)  = .5D0
      A3(I+6,10)  = .5D0
C
C     MATRICE ^ D ^
C                9*9
C
      D(I,I)         = 1.D0
      I1 = IA(I+1)
      I2 = IA(I)
      D(2*I+2,2*I+2) = X(I1)-X(I)
      D(2*I+2,2*I+3) = X(I2)-X(I)
      D(2*I+3,2*I+2) = Y(I1)-Y(I)
      D(2*I+3,2*I+3) = Y(I2)-Y(I)
C
C     MATRICE ^ DKT3 ^
C                  21*9
C
      DKT3(12+I,I)      = 1.D0
      DO 6 J = 1, 2
        IJ1 = I+(J-1)*6
        DKT3(IJ1,2*I+2) = -BMIX(2*J-1,I)
        DKT3(IJ1,2*I+3) = -BMIX(2*J,I)
        IJ1 = 12+I+3*J
        IJ2 = 2*I+J+1
        DKT3(IJ1,IJ2)   = -1.D0
    6 CONTINUE
C
C                                                    ----->
C     CMVT(I) = CARREE DU MODULE DU VECTEUR TANGENTE  A   A   , I=1,2,3 
C                                                      I+1 I-1
C
      CMVT(I) = BG(1,I)*BG(1,I)+BG(2,I)*BG(2,I)
C
C
C     ON CALCULE  ^ DKT1 ^ ET ^ DKT2 ^
C                      21*6        21*6
C
C     TERMES PAS NECESSARIEMENT EGAL ZERO DANS
C            LES 12 PREMIERES FILES
C
C     I : INDICE DE COLONNE
C     J : INDICE DE FILE
C     L : INDICE DES FILES 1 A 6 (L=1) OU
C         DES FILES 7 A 12 (L=2)
C     M : INDICE DE DKT1 (M=1) OU DKT2 (M=2)
C
      DO 9 J = 1, 3
        I1 = IB(J+(I-1)*3)
        DO 9 L = 1, 2
          I2 = I1+6*(L-1)
          DO 9 M = 1, 2
            I3 = IA(5-M)
            AUX = 0.D0
C
C           K : SOMME
C
            DO 10 K = 1, 2
              I4 = IA(5-K)
              AUX = AUX+(2.D0*SG(I3)*BG(I3,I)*SG(I4)*BG(I4,I)-
     &        BG(M,I)*BG(K,I))*BMIX(K+(L-1)*2,I1)/(4.D0*CMVT(I))
   10       CONTINUE
            IF (M .EQ. 2) GO TO 11
            IF (J .EQ. 3) GO TO 12
            DKT1(I2,I+3) = AUX
            GO TO 9
   12       DKT1(I2,I+3) = -BMIX(M+(L-1)*2,I1)
            GO TO 9
   11       IF (J .EQ. 3) GO TO 13
            DKT2(I2,I+3) = AUX
            GO TO 9
   13       DKT2(I2,I+3) = -BMIX(M+(L-1)*2,I1)
    9 CONTINUE
C
C     CALCUL DES FILES 13-->21, DE TROIS EN TROIS
C
C     I : INDICE DE COLONNE
C     J : INDICE DE FILE
C     M : INDICE DE DKT1 (M=1) OU DKT2 (M=2)
C
      DKT1(15+I,I) = 1.D0
      DKT2(18+I,I) = 1.D0
      DO 14 J = 1, 2
        I1 = 2*((I+J)/2.-((I+J)/2))+1
        I2 = IC(J+(I-1)*2)
        I3 = I2+3
        I4 = I2+6
        DO 14 M = 1, 2
          I5 = IA(5-M)
          AUX  = -3.D0*SG(I1)*BG(M,I)/(2.D0*CMVT(I))
          AUX1 = (2.D0*BG(I5,I)*BG(I5,I)-BG(M,I)*BG(M,I))/
     &           (4.D0*CMVT(I))
          AUX2 = -3.D0*BG(1,I)*BG(2,I)/(4.D0*CMVT(I))
          IF(M.EQ.2) GO TO 15
          DKT1(I2,I+3) = AUX
          DKT1(I3,I+3) = AUX1
          DKT1(I4,I+3) = AUX2
          GO TO 14
   15     DKT2(I2,I+3) = AUX
          DKT2(I4,I+3) = AUX1
          DKT2(I3,I+3) = AUX2
   14 CONTINUE
C
    5 CONTINUE
C
C
C          ^ DK3 ^ = ^ DKT3 ^ * ^ D ^ * ^ A3 ^
C              21*10      21*9     9*9      9*10
C
C          ( ^ AUXI ^ = ^ DKT3 ^ * ^ D ^
C                 21*9       21*9     9*9
C            ^ DK3 ^ = ^ AUXI ^ * ^ A3 ^ )
C                21*10      21*9      9*10
C
           CALL AB0D(21,9,9,DKT3,D,AUXI)
           CALL AB0D(21,9,10,AUXI,A3,DK3)
C
C          ^ DK1 ^ = ^ DKT1 ^ * ^ DA2 ^
C              21*6       21*6      6*6
C
           CALL AB0D(21,6,6,DKT1,DA2,DK1)
C
C          ^ DK2 ^ = ^ DKT2 ^ * ^ DA2 ^
C              21*6       21*6      6*6
C
           CALL AB0D(21,6,6,DKT2,DA2,DK2)
C
C          CALCUL DES MATRICES ^ DKV1 ^  , ^ DKV2 ^  , ^ DKV3 ^
C                                    6*22        6*22        9*22
C
      DO 16 I = 1, 6
        DO 17 J = 1, 10
          DKV1(I,J) = DK3(I,J)
          DKV2(I,J) = DK3(I+6,J)
   17   CONTINUE
        DO 16 J = 1, 6
          DKV1(I,J+10) = DK1(I,J)
          DKV2(I,J+10) = DK1(I+6,J)
          DKV1(I,J+16) = DK2(I,J)
          DKV2(I,J+16) = DK2(I+6,J)
   16 CONTINUE
      DO 18 I = 1, 9
        DO 19 J = 1, 10
          DKV3(I,J) = DK3(I+12,J)
   19   CONTINUE
        DO 18 J = 1, 6
          DKV3(I,J+10) = DK1(I+12,J)
          DKV3(I,J+16) = DK2(I+12,J)
   18 CONTINUE
      RETURN
      END
