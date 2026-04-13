      SUBROUTINE ADBLOC(NSTOC,I1,I2,NI,NJ,IP,GS,GN,AE,NSYM)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                   S.P. ADBLOC
C                   -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : PLONGER DANS LA MATRICE AE SYMETRIQUE STOCKEE TRIANGULAIREMENT
C ----- UNE MATRICE G(I1,I2) SI NSTOC = -1
C       UNE MATRICE G(I1,I1) SI NSTOC =  1    STOCKEE TRIANGULAIREMENT
C       DE HAUT EN BAS ET DE LA GAUCHE VERS LA DROITE
C                1  2  4  7
C                   3  5  8
C                      6  9 .....
C PARAMETRES D ENTREE :
C ---------------------
C NSTOC  : 1 SI G(1 A I1*(I1+1)/2) , -1 SI G(I1,I2)
C I1     : NBRE DE LIGNES DE G
C I2     : NBRE DE COLONNES DE G SI NSTOC = -1
C NI     : NUMERO DE LA 1-ERE LIGNE -1 DU BLOC A INSERER
C NJ     : NUMERO DE LA 1-ERE COLONNE -1 DU BLOC A INSERER
C IP     : PERMUTATION DES D.L. PAR COMPOSANTE => PAR NOEUD
C GS     : MATRICE G POUR NSTOC = 1
C GN     : MATRICE G POUR NSTOC =-1
C AE     : MATRICE TRIANGULAIRE SUPERIEURE SOMMEE A G
C NSYM   : =1 : SI NSTOC=1,ON AJOUTE LE BLOC SYMETRIQUE DANS AE
C          #1 : PAS DE CONTRIBUTION DU BLOC SYMETRIQUE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C    PROGRAMMEUR : X.DESROCHES  LAN189 PARIS SEPTEMBRE 81
C ......................................................................
      DOUBLE PRECISION GS,GN,AE
      DIMENSION GS(*),GN(I1,I2),AE(*),IP(*)
C
      IF(NSTOC) 1,1,2
C
C     G = GS SYMETRIQUE STOCKEE TRIANGULAIREMENT
C
    2 IG = 0
            DO 3 J=1,I1
            JJJ = IP( J + NJ )
      IF(NSYM.EQ.1) GOTO100
                 DO 4 I=1,J
                 II = IP( I + NI )
                 JJ = JJJ
                 IF(II .LE. JJ) GOTO 5
                 K = II
                 II= JJ
                 JJ = K
    5            K = JJ * ( JJ - 1 ) / 2 + II
                 IG = IG + 1
                 AE( K ) = AE( K ) + GS( IG )
    4            CONTINUE
      GO TO 3
  100 J1=J+1
      IF(J1.GT.I1) GOTO3
      DO 6 I=J1,I1
      II=IP(I+NI)
      JJ=JJJ
      IF(II.LE.JJ) GOTO7
      K=II
      II=JJ
      JJ=K
    7 K=JJ*(JJ-1)/2+II
      IGN=I*(I-1)/2+J
      AE(K)=AE(K)+GS(IGN)
    6 CONTINUE
    3       CONTINUE
      GOTO 101
C
C     MATRICE NON SYMETRIQUE G = GN = G(II,I2)
C
    1 IG = I1
            DO 13 J=1,I2
            JJJ = IP( J + NJ )
                 DO 14 I= 1,IG
                 II = IP( I + NI )
                 JJ = JJJ
                 IF(II .LE. JJ) GOTO 15
                 K = II
                 II= JJ
                 JJ = K
   15            K = JJ * ( JJ - 1 ) / 2 + II
                 AE( K ) = AE( K ) + GN( I , J )
   14            CONTINUE
   13       CONTINUE
C
  101 RETURN
      END
