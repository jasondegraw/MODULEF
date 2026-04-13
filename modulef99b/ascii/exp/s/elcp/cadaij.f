      SUBROUTINE CADAIJ(SURFAC,GLAM,GM,POIDS,EPAISS,RA,A1,A2,A3,A4,A5,
     +                  A6)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                      S.P.  CADAIJ
C                      ------------
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCUL DE POIDS * [ AIJ ]  .(CF. BOUQUIN BERNADOU  1.5.10)
C ---                         12*12
C      (ARGYRIS ET GANEV COQUE)
C PARAMETRES D ENTREE  :
C -------------------
C  SURFAC       : SURFAC(1) = MODULE D'YOUNG
C                 SURFAC(2) = COEFFICIENT DE POISSON
C  GLAM, GM, RA : CF. BERNADOU 1.5.6 , 1.5.9 , 1.5.13
C  POIDS        : POIDS DU SCHEMA D'INTEGRATION NUMERIQUE.
C  EPAISS       : EPAISSEUR DU MILIEU AU POINT D'INTEGRATION NUMERIQUE
C PARAMETRES DE SORTIE :
C --------------------
C            [ A1  A2  A4 ]  AVEC A1 , A3 , A6 SYMETRIQUES STOCKEES DE
C  [ AIJ ] = [     A3  A5 ]  GAUCHE A DROITE ET DE HAUT EN BAS. SEULES
C            [         A6 ]  LES PARTIES SUPERIEURES SONT STOCKEES.
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGAMMEUR  : A. HASSIM INRIA JANVIER 1984
C .....................................................................
      DOUBLE PRECISION SURFAC(*),EPAISS,RA,GLAM(4,12),GM(4,12),POIDS,
     +    AIJ,A1(6),A2(3,3),A3(6),A4(3,6),A5(3,6),A6(21),YOUNG,POISON
     *   ,c1,c2,p1,ti1,ti2,ti3,ti4,vi1,vi2,vi3,vi4,tj1,tj2,tj3,tj4,
     *    vj1,vj2,vj3,vj4
      YOUNG  = SURFAC(1)
      POISON = SURFAC(2)
      C1     = YOUNG * EPAISS * RA / (1.D0 - POISON**2)
      C2     = ( EPAISS**2 ) / 12.D0
      P1     = 1.D0 - POISON
      DO 14 I = 1,12
      TI1    = GLAM(1,I)
      TI2    = GLAM(2,I)
      TI3    = GLAM(3,I)
      TI4    = GLAM(4,I)
      VI1    = GM(1,I)
      VI2    = GM(2,I)
      VI3    = GM(3,I)
      VI4    = GM(4,I)
      J1     = I
      DO 13 J = J1,12
      TJ1    = GLAM(1,J)
      TJ2    = GLAM(2,J)
      TJ3    = GLAM(3,J)
      TJ4    = GLAM(4,J)
      VJ1    = GM(1,J)
      VJ2    = GM(2,J)
      VJ3    = GM(3,J)
      VJ4    = GM(4,J)
      AIJ    = C1 * (  P1 * ( TI1*TJ1 + TI2*TJ3 + TI3*TJ2 + TI4*TJ4 )
     +          +  POISON * ( TI1*TJ1 + TI1*TJ4 + TI4*TJ1 + TI4*TJ4 )
     +          + C2 * P1 * ( VI1*VJ1 + VI2*VJ3 + VI3*VJ2 + VI4*VJ4 )
     +      + C2 * POISON * ( VI1*VJ1 + VI1*VJ4 + VI4*VJ1 + VI4*VJ4 ) )
        IF(I.GE.4) GO TO 9
            IF(J.LE.3) GO TO 6
            IF(J.LE.6) GO TO 7
            GO TO 8
C       BLOC 1 ( I = 1,3 ; J = 1,3 )
    6       K1     = ( J*(J-1) ) / 2 + I
            A1(K1) = AIJ * POIDS
            GO TO 13
C       BLOC 2 ( I = 1,3 ; J = 4,6 )
    7       A2(I,J-3) = AIJ * POIDS
            GO TO 13
C       BLOC 4 ( I = 1,3 ; J = 7,12 )
    8       A4(I,J-6) = AIJ * POIDS
            GO TO 13
C
    9   IF(I.GE.7) GO TO 12
            IF(J.LE.6) GO TO 10
            GO TO 11
C       BLOC 3. ( I = 4,6 ; J = 4,6 )
   10       K1     = ( (J-3) * (J-4) ) / 2 + (I - 3)
            A3(K1) = AIJ * POIDS
            GO TO 13
C       BLOC 5 ( I = 4,6 ; J = 7,12 )
   11       A5(I-3,J-6) = AIJ * POIDS
            GO TO 13
C       BLOC 6. ( I = 7,12 ; J = 7,12 )
   12       K1     = ( (J-6) * (J-7) ) / 2 + (I-6)
            A6(K1) = AIJ * POIDS
C
   13 CONTINUE
   14 CONTINUE
      END
