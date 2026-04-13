      SUBROUTINE CDAIJC(SURFAC,GLAM,GM,POIDS,EPAISS,RA,A1,A2,A3,A4,
     &                  A5,A6,A7,A8,A9,A10,A11,A12,A13,A14,A15)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                      S.P.  CDAIJC (ELEMENT DE COQUE 'TRIA DKTC')
C                      ------------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : CALCUL DE POIDS * ^ AIJ ^
C ---                         13*13
C
C PARAMETRES D'ENTREE :
C -------------------
C  SURFAC       : SURFAC(1) = MODULE D'YOUNG
C                 SURFAC(2) = COEFFICIENT DE POISSON
C  GLAM, GM, RA : VOIR RAPPORT DE RECHERCHE  699
C  POIDS        : POIDS DU SCHEMA D'INTEGRATION NUMERIQUE.
C  EPAISS       : EPAISSEUR DU MILIEU AU POINT D'INTEGRATION NUMERIQUE
C
C PARAMETRES DE SORTIE :
C --------------------
C            ^ A1  A2  A4  A7  A11 ^   AVEC A1, A3, A6, A10, A15
C            ^     A3  A5  A8  A12 ^   SYMETRIQUES STOCKEES DE
C  ^ AIJ ^ = ^         A6  A9  A13 ^   GAUCHE A DROITE ET DE HAUT
C            ^             A10 A14 ^   EN BAS. SEULES LES PARTIES
C            ^                 A15 ^   SUPERIEURES SONT STOCKEES
C
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : PILAR MATO (SANTIAGO DE COMPOSTELA) * INRIA, AOUT 1986 *
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
      DOUBLE PRECISION  SURFAC(*),YOUNG,POISON,EPAISS,RA,C1,C2,P1,TI1,
     &       TI2,TI3,TI4,VI1,VI2,VI3,VI4,TJ1,TJ2,TJ3,TJ4,VJ1,VJ2,VJ3,
     &       VJ4,GLAM(4,13),GM(4,13),POIDS,AIJ,A1(6),A2(3,3),A3(6),
     &       A4(3,1),A5(3,1),A6(1),A7(3,3),A8(3,3),A9(1,3),A10(6),
     &       A11(3,3),A12(3,3),A13(1,3),A14(3,3),A15(6)
C
      YOUNG  = SURFAC(1)
      POISON = SURFAC(2)
      C1     = YOUNG * EPAISS * RA / (1.D0 - POISON * POISON)
      C2     = (EPAISS * EPAISS) / 12.D0
      P1     = 1.D0 - POISON
C
      DO 1 I =  1, 13
        TI1    = GLAM(1,I)
        TI2    = GLAM(2,I)
        TI3    = GLAM(3,I)
        TI4    = GLAM(4,I)
        VI1    = GM(1,I)
        VI2    = GM(2,I)
        VI3    = GM(3,I)
        VI4    = GM(4,I)
        J1     = I
      DO 1 J = J1, 13
        TJ1    = GLAM(1,J)
        TJ2    = GLAM(2,J)
        TJ3    = GLAM(3,J)
        TJ4    = GLAM(4,J)
        VJ1    = GM(1,J)
        VJ2    = GM(2,J)
        VJ3    = GM(3,J)
        VJ4    = GM(4,J)
        AIJ    = C1 * (  P1 * ( TI1*TJ1 + TI2*TJ3 + TI3*TJ2 + TI4*TJ4 )
     &           +  POISON * ( TI1*TJ1 + TI1*TJ4 + TI4*TJ1 + TI4*TJ4 )
     &           + C2 * P1 * ( VI1*VJ1 + VI2*VJ3 + VI3*VJ2 + VI4*VJ4 )
     &       + C2 * POISON * ( VI1*VJ1 + VI1*VJ4 + VI4*VJ1 + VI4*VJ4 ) )
        IF (I .GE. 4) GO TO 3
            IF (J .LE. 3) GO TO 7
            IF (J .LE. 6) GO TO 8
            IF (J .LE. 7) GO TO 9
            IF (J .LE. 10) GO TO 10
            GO TO 11
C
C       BLOC 1 ( I = 1, 3 ; J = 1, 3 )
C
    7       K1 = (J*(J-1))/2 + I
            A1(K1) = AIJ * POIDS
            GO TO 2
C
C       BLOC 2 ( I = 1, 3 ; J = 4, 6 )
C
    8       A2(I,J-3) = AIJ * POIDS
            GO TO 2
C
C       BLOC 4 ( I = 1, 3 ; J = 7 )
C
    9       A4(I,J-6) = AIJ * POIDS
            GO TO 2
C
C       BLOC 7 ( I = 1, 3 ; J = 8, 10 )
C
   10       A7(I,J-7) = AIJ * POIDS
            GO TO 2
C
C       BLOC 11 ( I = 1, 3 ; J = 11, 13 )
C
   11       A11(I,J-10) = AIJ * POIDS
            GO TO 2
    3   IF (I .GE. 7) GO TO 4
            IF (J .LE. 6) GO TO 12
            IF (J .LE. 7) GO TO 13
            IF (J .LE. 10) GO TO 14
            GO TO 15
C
C       BLOC 3 ( I = 4, 6 ; J = 4, 6 )
C
   12       K1 = ((J-3)*(J-4))/2 + I - 3
            A3(K1) = AIJ * POIDS
            GO TO 2
C
C       BLOC 5 ( I = 4, 6 ; J = 7 )
C
   13       A5(I-3,J-6) = AIJ * POIDS
            GO TO 2
C
C       BLOC 8 ( I = 4, 6 ; J = 8, 10 )
C
   14       A8(I-3,J-7) = AIJ * POIDS
            GO TO 2
C
C       BLOC 12 ( I = 4, 6 ; J = 11, 13 )
C
   15       A12(I-3,J-10) = AIJ * POIDS
            GO TO 2
    4   IF (I .GE. 8) GO TO 5
            IF (J .LE. 7) GO TO 16
            IF (J .LE. 10) GO TO 17
            GO TO 18
C
C       BLOC 6 ( I = 7 ; J = 7 )
C
   16       A6(1) = AIJ * POIDS
            GO TO 2
C
C       BLOC 9 ( I = 7 ; J = 8, 10 )
C
   17       A9(I-6,J-7) = AIJ * POIDS
            GO TO 2
C
C       BLOC 13 ( I = 7 ; J = 11, 13 )
C
   18       A13(I-6,J-10) = AIJ * POIDS
            GO TO 2
    5   IF (I .GE. 11) GO TO 6
            IF (J .LE. 10) GO TO 19
            GO TO 20
C
C       BLOC 10 ( I = 8, 10 ; J = 8, 10 )
C
   19       K1 = ((J-7)*(J-8))/2 + I - 7
            A10(K1) = AIJ * POIDS
            GO TO 2
C
C       BLOC 14 ( I = 8, 10 ; J = 11, 13 )
C
   20       A14(I-7,J-10) = AIJ * POIDS
            GO TO 2
C
C       BLOC 15 ( I = 11, 13 ; J = 11, 13 )
C
    6       K1 = ((J-10)*(J-11))/2 + I - 10
            A15(K1) = AIJ * POIDS
    2 CONTINUE
C
    1 CONTINUE
      RETURN
      END
