      SUBROUTINE CALGEC(PHI,RA,ACON,BMIX,PVEC,GLAM,GM,ACOV,BCOV,NOP)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                      S.P. CALGEC (ELEMENT DE COQUE 'TRIA DKTC')
C                      ------------
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCUL DE GEOMETRIE DIFFERENTIELLE.(EVALUER LES 33 FONCTIONS
C ---   EN UN POINT .CF. BERNADOU 1.5.11). UTILITAIRE COQUE DKTC
C
C PARAMETRES D'ENTREE :
C -------------------
C  PHI     : TABLEAU PHI(3,11) AU POINT CONSIDERE (DONNE PAR LA CARTE)
C
C PARAMETRES DE SORTIE : REMPLIR LE COMMON GEODIF
C --------------------
C  RA       : RACINE DETERMINANT (CF. 1.5.13)
C  ACON     : A11,A12,A22-CONTRAVARIANT (CF. 1.5.14)
C  ACOV     : A11,A12,A22-COVARIANT
C  BCOV     : B11,B12,B22-COVARIANT
C  BMIX     : B11,B12,B21,B22-MIXTE (CF. 1.5.15)
C  PVEC     : A3 (CF. 1.1.3)
C  GLAM     : TABLEAU GLAM(4,13)
C  GM       : TABLEAU GM(4,13)
C
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGAMMEUR : PILAR MATO (SANTIAGO DE COMPOSTELA) * INRIA, AOUT 1986 *
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
      DOUBLE PRECISION PHI(3,11),ACOV(3),A,RA,ACON(3),BCOV(3),BMIX(4),
     &       BCON(3),COUR(4),TOFF(6),DBCON(6),AUX(3),PVEC(3),GM(4,13),
     &       GLAM(4,13),DABS,DSQRT,T111,T112,T122,T222
C
C  INITIALISATION
C
      DO 1 I = 1, 3
        ACOV(I)   = 0.D0
        BCOV(I)   = 0.D0
        TOFF(I)   = 0.D0
        TOFF(I+3) = 0.D0
    1 CONTINUE
C
C  CALCUL DE A  ,A  ,A  -COVARIANT ==> ACOV(3) (CF.1.5.12)
C             11  12  22
C
      DO 2 J = 1, 3
        I1 = J + 1 - J/3
        I2 = J + 1 - J/2
        DO 3 I = 1, 3
          ACOV(J) = ACOV(J) + PHI(I,I1) * PHI(I,I2)
    3   CONTINUE
    2 CONTINUE
C
C  CALCUL DE A (CF. 1.5.13)
C
      A   = ACOV(1) * ACOV(3) - ACOV(2) * ACOV(2)
      RA  = DABS(A)
      RA  = DSQRT(RA)
C
C             11  12  22
C  CALCUL DE A  ,A  ,A  -CONTRAVARIANT ==> ACON(3) (CF.1.5.14)
C
      ACON(1) =   ACOV(3) / A
      ACON(2) = - ACOV(2) / A
      ACON(3) =   ACOV(1) / A
C
C  PVEC(1 A 3) = ( PRODUIT VECTORIEL (PHI), * (PHI), ) / RA
C                                          1        2
C
      PVEC(1) = ( PHI(2,2) * PHI(3,3) - PHI(3,2) * PHI(2,3) ) / RA
      PVEC(2) = ( PHI(3,2) * PHI(1,3) - PHI(1,2) * PHI(3,3) ) / RA
      PVEC(3) = ( PHI(1,2) * PHI(2,3) - PHI(2,2) * PHI(1,3) ) / RA
C
C  CALCUL DE B  ,B  ,B  -COVARIANT ==> BCOV(3) (CF.1.5.15)
C             11  12  22
C
      DO 4 I = 1, 3
        BCOV(1) = BCOV(1) + PVEC(I) * PHI(I,4)
        BCOV(2) = BCOV(2) + PVEC(I) * PHI(I,6)
        BCOV(3) = BCOV(3) + PVEC(I) * PHI(I,5)
    4 CONTINUE
C
C             1   1   2   2
C  CALCUL DE B , B , B , B -MIXTE ==> BMIX(4) (CF.1.5.15)
C             1   2   1   2
C
      BMIX(1) = ACON(1) * BCOV(1) + ACON(2) * BCOV(2)
      BMIX(2) = ACON(1) * BCOV(2) + ACON(2) * BCOV(3)
      BMIX(3) = ACON(2) * BCOV(1) + ACON(3) * BCOV(2)
      BMIX(4) = ACON(2) * BCOV(2) + ACON(3) * BCOV(3)
C
C     NOP = 1 : POUR UTILISER PARTIALLEMENT LE SUBROUTINE
C
      IF (NOP .EQ. 1) RETURN
C
C             11   12    22
C  CALCUL DE B  , B   , B  -CONTRAVARIANT ==> BCON(3) (CF.1.5.15)
C
      BCON(1) = ACON(1) * BMIX(1) + ACON(2) * BMIX(2)
      BCON(2) = ACON(1) * BMIX(3) + ACON(2) * BMIX(4)
      BCON(3) = ACON(2) * BMIX(3) + ACON(3) * BMIX(4)
C
C             1    1    2    2
C  CALCUL DE C  , C  , C  , C -COURBURE ==> COUR(4) (CF.1.5.17)
C             1    2    1    2
C
      COUR(1) = BMIX(1) * BMIX(1) + BMIX(2) * BMIX(3)
      COUR(2) = BMIX(1) * BMIX(2) + BMIX(2) * BMIX(4)
      COUR(3) = BMIX(3) * BMIX(1) + BMIX(4) * BMIX(3)
      COUR(4) = BMIX(3) * BMIX(2) + BMIX(4) * BMIX(4)
C
C               1    1    1    2    2    2
C  CALCUL DE  T    T    T    T    T    T  -CHRISTOFFEL ==> TOFF(6)
C              11   12   22   11   12   22               (CF.1.5.16)
C
      DO 5 I = 1, 3
        AUX(I)  = ACON(1) * PHI(I,2) + ACON(2) * PHI(I,3)
        TOFF(1) = TOFF(1) + AUX(I) * PHI(I,4)
        TOFF(2) = TOFF(2) + AUX(I) * PHI(I,6)
        TOFF(3) = TOFF(3) + AUX(I) * PHI(I,5)
        AUX(I)  = ACON(2) * PHI(I,2) + ACON(3) * PHI(I,3)
        TOFF(4) = TOFF(4) + AUX(I) * PHI(I,4)
        TOFF(5) = TOFF(5) + AUX(I) * PHI(I,6)
        TOFF(6) = TOFF(6) + AUX(I) * PHI(I,5)
    5 CONTINUE
C
C             11   12   22   11   12   22
C  CALCUL DE B  , B  , B  , B  , B  , B  ==> DERIVEES DE B CONTRAVARIANT
C             /1   /1   /1   /2   /2   /2        DBCON(6) (CF.1.5.18)
C
C        TERMES ENTRE ACCOLADES DANS (1.5.18 BERNADOU)
C
      T111 = PVEC(1)*PHI(1,7) + PVEC(2)*PHI(2,7) + PVEC(3)*PHI(3,7)
     &     - 3.D0 * ( TOFF(1) * BCOV(1) + TOFF(4) * BCOV(2) )
      T112 = PVEC(1)*PHI(1,9) + PVEC(2)*PHI(2,9) + PVEC(3)*PHI(3,9)
     &     - ( TOFF(1) * BCOV(2) + TOFF(4) * BCOV(3) )
     &     - 2.D0 * ( TOFF(2) * BCOV(1) + TOFF(5) * BCOV(2) )
      T122 = PVEC(1)*PHI(1,10) + PVEC(2)*PHI(2,10) + PVEC(3)*PHI(3,10)
     &     - ( TOFF(3) * BCOV(1) + TOFF(6) * BCOV(2) )
     &     - 2.D0 * ( TOFF(2) * BCOV(2) + TOFF(5) * BCOV(3) )
      T222 = PVEC(1)*PHI(1,8) + PVEC(2)*PHI(2,8) + PVEC(3)*PHI(3,8)
     &     - 3.D0 * ( TOFF(3) * BCOV(2) + TOFF(6) * BCOV(3) )
C
      DBCON(1) =        ACON(1) * ACON(1) * T111
     &         + 2.D0 * ACON(1) * ACON(2) * T112
     &         +        ACON(2) * ACON(2) * T122
      DBCON(2) =        ACON(1) * ACON(2) * T111
     &         + ( ACON(1) * ACON(3) + ACON(2) * ACON(2) ) * T112
     &         +        ACON(2) * ACON(3) * T122
      DBCON(3) =        ACON(2) * ACON(2) * T111
     &         + 2.D0 * ACON(2) * ACON(3) * T112
     &         +        ACON(3) * ACON(3) * T122
      DBCON(4) =        ACON(1) * ACON(1) * T112
     &         + 2.D0 * ACON(1) * ACON(2) * T122
     &         +        ACON(2) * ACON(2) * T222
      DBCON(5) =        ACON(1) * ACON(2) * T112
     &         + ( ACON(1) * ACON(3) + ACON(2) * ACON(2) ) * T122
     &         +        ACON(2) * ACON(3) * T222
      DBCON(6) =        ACON(2) * ACON(2) * T112
     &         + 2.D0 * ACON(2) * ACON(3) * T122
     &         +        ACON(3) * ACON(3) * T222
C
C              1     1     2     2            1   1   2   2
C  CALCUL DE /\  , /\  , /\  , /\     ;      M , M , M , M
C              1     2     1     2            1   2   1   2
C
C                 GLAM(4,13)          ;         GM(4,13)
C
      DO 8 I = 1, 4
        DO 8 J = 1, 13
          GLAM(I,J) = 0.D0
          GM(I,J)   = 0.D0
    8 CONTINUE
      DO 9 IALPHA = 1, 2
        DO 9 IBETA = 1, 2
          I1 = IBETA + 2 * (IALPHA - 1)
C
          GLAM(I1,2) =  ACON(IALPHA)*(2-IBETA)
          GLAM(I1,7) = - BMIX(I1)
          GLAM(I1,6) =  ACON(1+IALPHA)*(IBETA-1)
C
          GM(I1,2) = -.5D0*(BCON(IALPHA)*(2-IBETA)+ACON(IALPHA)*
     &               BMIX(IBETA))
          GM(I1,3) = -.5D0*(BCON(IALPHA)*(IBETA-1)+ACON(IALPHA+1)*
     &               BMIX(IBETA))
          GM(I1,5) = -.5D0*(BCON(IALPHA+1)*(2-IBETA)+ACON(IALPHA)*
     &               BMIX(IBETA+2))
          GM(I1,6) = -.5D0*(BCON(IALPHA+1)*(IBETA-1)+ACON(IALPHA+1)*
     &               BMIX(IBETA+2))
          GM(I1,7) = COUR(I1)
          GM(I1,9) = GLAM(I1,2)
          GM(I1,13)= GLAM(I1,6)
C
          DO 10 LAMBDA = 1, 2
            I2 = IALPHA * LAMBDA - (IALPHA-1) * (LAMBDA-1)
            I3 = IBETA * LAMBDA - (IBETA-1) * (LAMBDA-1)
C
            GLAM(I1,1) = GLAM(I1,1)-ACON(I2)*TOFF(I3)
            GLAM(I1,4) = GLAM(I1,4)-ACON(I2)*TOFF(3+I3)
            GLAM(I1,3) = GLAM(I1,3)+.5D0*ACON(I2)*IABS(LAMBDA-IBETA)
C
            GM(I1,1) = GM(I1,1)+BCON(I2)*TOFF(I3)*.5D0
            GM(I1,4) = GM(I1,4)+BCON(I2)*TOFF(I3+3)*.5D0
C
            DO 11 NU = 1, 2
              I4 = IALPHA * NU - (IALPHA-1) * (NU-1)
              I5 = IBETA + 2 * (LAMBDA-1)
              I6 = LAMBDA * NU - (LAMBDA-1) * (NU-1)
C
              GM(I1,1) = GM(I1,1)+ACON(I4)*BMIX(I5)*TOFF(I6)*.5D0
              GM(I1,4) = GM(I1,4)+ACON(I4)*BMIX(I5)*TOFF(I6+3)*.5D0
C
   11       CONTINUE
   10     CONTINUE
C
          GLAM(I1,5) = GLAM(I1,3)
C
          GM(I1,8)  = GLAM(I1,1)
          GM(I1,10) = GLAM(I1,3)
          GM(I1,11) = GLAM(I1,4)
          GM(I1,12) = GM(I1,10)
C
    9 CONTINUE
C
      RETURN
      END
