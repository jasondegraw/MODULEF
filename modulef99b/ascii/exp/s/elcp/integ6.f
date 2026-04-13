      SUBROUTINE INTEG6(COORBA,POIDS,I)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                      S.P. INTEG6 (ELEMENT DE COQUE 'TRIA DKTC')
C                      -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : SCHEMA D'INTEGRATION EXACT POUR LES POLYNOMES DE DEGRE 4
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
      DOUBLE PRECISION COORBA(3),POIDS,AL1(2),AL2(2),AMAS(2),AM(3)
      DIMENSION IA(3,3)
      DATA AL1 / 8.168475729804585 D-1 , 1.081030181680702 D-1 /
      DATA AL2 / 9.157621350977073 D-2 , 4.459484909159649 D-1 /
      DATA AMAS/ 1.099517436553218 D-1 , 2.233815896780115 D-1 /
      DATA IA/1,2,3,2,3,1,3,1,2/
C
      I0 = INT((I-1)/3)
      I1 = I0+1
      AM(1) = AL1(I1)
      AM(2) = AL2(I1)
      AM(3) = 1-AM(1)-AM(2)
      DO 1 J = 1, 3
        I2        = I-3*I0
        I3        = IA(I2,J)
        COORBA(J) = AM(I3)
    1 CONTINUE
      POIDS       = AMAS(I1)
      RETURN
      END
