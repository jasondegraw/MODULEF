      SUBROUTINE INTEG2(COORBA,POIDS,I)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                      S.P. INTEG2 (ELEMENT DE COQUE 'TRIA DKTC')
C                      -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : SCHEMA D'INTEGRATION EXACT POUR LES POLYNOMES DE DEGRE 6
C ---
C
C PARAMETRES D'ENTREE :
C -------------------
C  I     : NUMERO DU NOEUD D'INTEGRATION
C
C PARAMETRES DE SORTIE : REMPLIR LE COMMON GEODIF
C --------------------
C COORBA : TABLEAU COORBA(3). COORDONNEES BARYCENTRIQUES DU I-EM POINT
C          D'INTEGRATION NUMERIQUE
C POIDS  : TABLEAU POIDS DU I-EME POINT D'INTEGRATION
C
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGAMMEUR : PILAR MATO (SANTIAGO DE COMPOSTELA) * INRIA, AOUT 1986 *
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C
      DOUBLE PRECISION COORBA(3),POIDS,AL1(3),AL2(3),AMAS(3),AM(3),AN
      DIMENSION IA(3,3)
      DATA AL1 / 5.014265096581342 D-1 , 8.738219710169965 D-1 ,
     &           6.365024991213939 D-1 /
      DATA AL2 / 2.492867451709329 D-1 , 6.308901449150177 D-2 ,
     &           5.314504984483216 D-2 /
      DATA AMAS/1.167862757263407D-1,0.508449063702055D-1,
     &          0.828510756183929D-1/
      DATA IA/1,2,3,2,3,1,3,1,2/
C
      I0 = INT((I-1)/3)
      I1 = I0+1
C
      IF (I.LE.9) GO TO 2
      I1 = I1-1
    2 AM(1) = AL1(I1)
      AM(2) = AL2(I1)
      AM(3) = 1.D0-AM(1)-AM(2)
C
      IF (I.LE.9) GO TO 3
      AN = AM(1)
      AM(1) = AM(2)
      AM(2) = AN
    3 CONTINUE
      DO 1 J = 1, 3
        I2        = I-3*I0
        I3        = IA(I2,J)
        COORBA(J) = AM(I3)
    1 CONTINUE
      POIDS       = AMAS(I1)
      RETURN
      END
