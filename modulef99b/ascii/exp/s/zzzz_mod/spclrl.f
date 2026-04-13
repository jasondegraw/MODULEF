      SUBROUTINE SPCLRL(M,NOEFF,NOFR,NNR,NBNOE,NUNOE,nbdl,COO4,NDIM,
     +            NCLRL,NMTRL,BDC5,LB5,BDC6,LB6,EPS)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C            SOUS-PROGRAMME A ECRIRE PAR L'UTILISATEUR
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : ECRIRE LES CONDITIONS AUX LIMITES EN RELATION LINEAIRE
C --
C IN :
C  M           : SUPER TABLEAU M
C  NOEFF       : NOMBRE DE NOEUDS REFERENCES
C  NOFR(NNR)   : LISTE DE TOUS LES NUMEROS DE REFERENCE ( NOFR(I) = I )
C  NBNOE(NNR)  : NBNOE(I) = NOMBRE DE NOEUDS SUR LA REFERENCE I
C  NUNOE(NOEFF): LISTE DES NOEUDS POUR CHAQUE REFERENCE
C  NBDL(NOEFF) : NOMBRE DE DEGREES DE LIBERTE PAR NOEUD
C  COO4        : TABLEAU DES COORDONNEES
C  NDIM        : DIMENSION DE L'ESPACE
C OUT
C   1-ERE PASSAGE : NCLRL = -1
C   NCLRL : NOMBRE DE CONDITIONS AUX LIMITES EN RELATIONS LINEAIRES
C   NMTRL : NOMBRE MAXIMUM DE TERME EN RELATION LINEAIRE
C   EPS   : EPSILON POUR TRIER LES NOEUDS (EPS < 0. => PAS DE TRIE)
C   2-EME PASSAGE
C   ON REMPLIT LE TABLEAU BDC5 ET BDC6 DE LA S.D.S. BDCL
C    LB5 = 0
C    LB6 = 0
C    BOUCLE I SUR NCLRL
C       LB5 = LB5 + 1
C       BDC5(LB5) = NOMBRE DE TERME DE LA I-EME RELATION LINEAIRE
C       LB6 = LB6 + 1
C       BDC6(LB6) = VALEUR FINALE DE LA I-EME RELATION LINEAIRE
C       BOUCLE J SUR LE NOMBRE DE TERME DE LA I-EME RELATION LINEAIRE
C          LB5 = LB5 + 1
C          BDC5(LB5)   = NUMERO DU NOEUD
C          LB5 = LB5 + 1
C          BDC5(LB5) = DEGRE DE LIBERTE ASSOCIE
C          LB6 = LB6 + 1
C          BDC6(LB6) = VALEUR DU COEFFICIENT ASSOCIE AU J-EME TERME
C       FIN BOUCLE SUR J
C    FIN BOUCLE SUR I
C    LB6 LB6 * NBREMO
C  ....................................................................
C   EXEMPLE : ON VEUT QUE LE DEPLACEMENT EN X ET EN Y SOIT LE MEME SUR
C         LES REFERENCES 7 ET 8 (CONDITIONS AUX LIMITES DE PERIODICITE)
C  ....................................................................
      INTEGER M(*),NOFR(NNR),NBNOE(NNR),NUNOE(*),NBDL(*),NCLRL,NMTRL,
     +        BDC5(*),                NOEUD1, DL1, NOEUD2, DL2
      REAL COO4(NDIM,*),EPS
      DOUBLE PRECISION BDC6(*),       ALPHA1,ALPHA2,GAMMA
C
  100 FORMAT(' ** ERREUR SPCLRL: SUBROUTINE A PROGRAMMER PAR L'
     +  ,'''UTILISATEUR')
      IMPRIM = IINFO('I')
      WRITE(IMPRIM,100)
      CALL ARRET(100)
C
C     EX: MEME DEPLACEMENT Ux SUR REF 7 ET 8
C         terme 1 de la R.L.: NOEUD1 , DL1 (= 1), APHA1 (= 0.2)
C         terme 2 de la R.L.: NOEUD2 , DL2 (= 1), APHA2 (= 1.9)
C         2nd membre        : GAMMA  (= -.15)
      IF(NCLRL .EQ. -1) THEN
C --    1-ER PASSAGE : out -> NMTRL, NCLRL et EPS
        NMTRL = 2
        NCLRL = 2*NBNOE(7)
        EPS   = 0.001
      ELSEIF(NCLRL .GT. 0) THEN
C ---   ON REMPLIT LES TABLEAUX BDC5 ET BDC6 DE LA S.D.S. BDCL
        LB5 = 0
        LB6 = 0
        IREF1 = 7
        IREF2 = 8
        IA1  = 0
        IA2  = 0
        DO 2 I = 1 , MAX(IREF1,IREF2)-1
          IA2 = IA2 + NBNOE(I)
          IF( I .EQ. MIN(IREF1,IREF2)-1 ) THEN
            IA1 = IA2
          END IF
    2   CONTINUE
        DO 3 I = 1 , NBNOE(IREF1)
          GAMMA = -.15
          LB5 = LB5 + 1
          BDC5(LB5) = 2
          LB6 = LB6 + 1
          BDC6(LB6) = GAMMA
C         - NOEUD1 , DL1 , ALPHA1
          NOEUD1 = NUNOE(IA1+I)
          DL1    = 1
          ALPHA1  = .2
          LB5 = LB5 + 1
          BDC5(LB5)   = NOEUD1
          LB5 = LB5 + 1
          BDC5(LB5) = DL1
          LB6 = LB6 + 1
          BDC6(LB6) = ALPHA1
C         - NOEUD2 , DL2 , APHA2
          NOEUD2  = NUNOE(IA2+I)
          DL2     = 1
          ALPHA2  = 1.9
          LB5 = LB5 + 1
          BDC5(LB5)   = NOEUD2
        
          LB5 = LB5 + 1
          BDC5(LB5) = DL2
          LB6 = LB6 + 1
          BDC6(LB6) = ALPHA2
 3      CONTINUE
        LB6 = LB6 * 2
      END IF
      END
