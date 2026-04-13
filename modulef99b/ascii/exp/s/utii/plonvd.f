      SUBROUTINE PLONVD(NSTOC,I1,I2,NBLOCI,NBLOCJ,IJT,GS,GN,AE,LVECT)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : PLONGER DANS LA MATRICE AE SYMETRIQUE STOCKEE TRIANGULAIREMENT
C  ---   UNE MATRICE GN(I1,I2) SI NSTOC = -1
C        UNE MATRICE GS(I1,I1) SI NSTOC =  1   STOCKEE TRIANGULAIREMENT
C        DE HAUT EN BAS ET DE LA GAUCHE VERS LA DROITE  1  2  4  ...
C                                                          3  5  ...
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D'ENTREE :
C  -------------------
C  NSTOC  : 1 SI GS(1 A I1*(I1+1)/2) , -1 SI GN(I1,I2)
C  I1     : NOMBRE DE LIGNES DE GS(N)
C  I2     : NOMBRE DE COLONNES DE GN SI NSTOC = -1
C  NBLOCI : NUMERO DU BLOC DE LIGNES I DANS LA MATRICE AE CORRESPONDANT
C           AUX I1 LIGNES DE GS(N)
C  NBLOCJ : NUMERO DU BLOC DE COLONNES DANS LA MATRICE AE CORRESPONDANT
C           AUX I2 COLONNES DE GN
C  IJT    : PERMUTATION DES D.L. PAR COMPOSANTE => PAR NOEUD
C  GS     : MATRICE POUR NSTOC = 1
C  GN     : MATRICE POUR NSTOC =-1
C  LVECT  : LONG DES VECTEURS
C  PARAMETRES DE SORTIE :
C  --------------------
C  AE     : MATRICE TRIANGULAIRE SUPERIEURE SOMMEE A GS(N)
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : MARINA VIDRASCU INRIA 1989
C  ....................................................................
      DOUBLE PRECISION GS,GN,AE
      DIMENSION GS(LVECT,*),GN(LVECT,I1,I2),AE(LVECT,*),IJT(*)
C
      NI = I1 * (NBLOCI - 1)
      NJ = I2 * (NBLOCJ - 1)
      IF (NSTOC .EQ. 1) THEN
C        ------   GS SYMETRIQUE STOCKEE TRIANGULAIREMENT   ------
         IG = 0
         DO 3 J=1,I1
         DO 3 I=1,J
            II = MIN( IJT(I+NI),IJT(J+NJ))
            JJ = MAX( IJT(I+NI),IJT(J+NJ))
            K = JJ * ( JJ - 1 ) / 2 + II
            IG = IG + 1
          DO 3 LV=1,LVECT
           AE(LV, K ) = AE(LV, K ) + GS( LV,IG )
    3    CONTINUE
      ELSE
C        ------   MATRICE NON SYMETRIQUE  GN(II,I2)   ------
         IG = I1
         DO 8 J=1,I2
         IF ( NBLOCI .EQ. NBLOCJ ) IG= J
         DO 8 I= 1,IG
            II = MIN( IJT(I+NI),IJT(J+NJ))
            JJ = MAX( IJT(I+NI),IJT(J+NJ))
            K = JJ * ( JJ - 1 ) / 2 + II
          DO 8 LV=1,LVECT
            AE(LV, K ) = AE(LV, K ) + GN(LV, I , J )
    8    CONTINUE
       END IF
      END
