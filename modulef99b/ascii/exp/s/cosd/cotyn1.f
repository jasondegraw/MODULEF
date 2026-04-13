      SUBROUTINE COTYN1(M,TYNO,NCACAR,ELEM,NTYEL ,PTNO,NNOT,NONO,IDEP,
     +                  NINCTN)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CONSTRUCTION DE LA S.D TYNO                *
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES :
C  ----------
C  PTNO  : TABLEAU QUI ADRESSE DANS TYEL LE 1 MOT AVANT LES NO DES TYPES
C          DES POINTS
C  NNOT  : TABLEAU QUI DONNE LE NOMBRE DE NOEUDS DU I-EME TYPE D'ELEMENT
C  NTYEL : TABLEAU QUI CARACTERISE LES TYPES D'ELEMENTS
C  ELEM  : TABLEAU QUI CARACTERISE LES ELEMENTS DU MAILLAGE
C  TYNO  : TABLEAU QUI ASSOCIE A CHAQUE NOEUD SON TYPE
C  NINCTN  TABLEAU DES NBRES D'INCONNUES PAR TYPE DE NOEUD
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : MARINA ROTTMAN INRIA  SEPTEMBRE 1977
C  PROGRAMMEUR : TECHSONIC           TEL : 93 74 66 58
C  ...................................................................
      INTEGER PTNO,TYNO,ELEM,TYNO0,TYNO1
      DIMENSION M(*),PTNO(*),NNOT(*),NTYEL(*),ELEM(*),TYNO(*),NONO(*),
     +          NINCTN(*)
C
  150 FORMAT(' %% ERREUR COTYN1 : NOMBRE DE POINTS DE L ELEMENT : ',I5, #F
     +       ' DANS NNOT ET ',I5,' DANS MAIL'/)                         #F
C 150 FORMAT(' %% ERROR COTYN1 : NUNMBER OF  POINTS OF THE ELEMENT : ', #GB
C    +       I5,' IN NNOT AND ',I5,' IN MAIL'/)                         #GB
C
      IMPRIM = IINFO('I')
      NNO    = ELEM(IDEP-1)
      NTYE   = ELEM(2)
      IF (NNOT(NTYE) .NE. NNO) THEN
         WRITE (IMPRIM,150) NNOT(NTYE),NNO
         STOP
      ELSE
        DO  1 J = 1,NNO
          IF (TYNO(NONO(J)).EQ.0) THEN
             TYNO(NONO(J)) = NTYEL(PTNO(NTYE)+J)
          ELSE
             TYNO0 = TYNO(NONO(J))
             NINC0 = NINCTN(TYNO0)
             TYNO1 = NTYEL(PTNO(NTYE)+J)
             NINC1 = NINCTN(TYNO1)
             IF (NINC1.GT.NINC0) TYNO(NONO(J)) = TYNO1
          END IF
    1   CONTINUE
      END IF
      END
