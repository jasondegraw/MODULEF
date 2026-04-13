      SUBROUTINE BLGC1R(NOEUD1,NOEUD2,NOEUD3,ND1,ND2,ND3,V,NIVO,VTG,
     +NTDL,NCODSA,MAT4,MAT5,RMAT6,NDSM,B)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  BLOCAGE DES D.L. SUR  RMAT6 MATRICE OU SEULS LES NON ZERO SONT
C  -----  STOCKES . B EST UTILISE SEULEMENT SI NIVO EST NON NUL
C         A MATRICE SYMETRIQUE,DIAGONALE OU NON SYMETRIQUE
C         VERSION DOUBLE PRECISION
C
C PARAMETRES D'ENTREE:
C  -------------------
C  NOEUD1 : VALEUR INITIALE DE L'INDEX DE LA BOUCLE SUR LES NOEUDS
C  NOEUD2 : VALEUR FINALE   DE L'INDEX DE LA BOUCLE SUR LES NOEUDS
C  NOEUD3 : PAS             DE L'INDEX DE LA BOUCLE SUR LES NOEUDS
C  ND1    : VALEUR INITIALE DE L'INDEX DE LA BOUCLE SUR LES D.L.
C  ND2    : VALEUR FINALE   DE L'INDEX DE LA BOUCLE SUR LE D.L.
C  ND3    : PAS             DE L'INDEX DE LA BOUCLE SUR LES D.L.
C  V      : DU NOEUD NOEUD1 AU NOEUD NOEUD2 PAR PAS DE NOEUD3
C           LES D.L. ND1 AU D.L. ND2 PAR PAS DE ND3 SONT BLOQUES A LA
C           VALEUR  V
C  NIVO   : 0 =>CONDITIONS AUX LIMITES SUR A SEULEMENT
C              BLOCAGE  A(I,I) = VTG
C              BLOCAGE  A(I,J) = A(J,I) = 0.
C          #0=>CONDITIONS AUX LIMITES SUR A ET B
C              BLOCAGE B(I) = VTG * V
C              BLOCAGE B(J) = B(J) - A(J,I) * V   POUR I FIXE
C              BLOCAGE  A(I,I) = VTG
C              BLOCAGE  A(I,J) = A(J,I) = 0.
C  VTG   : SON EMPLOI EST CARACTERISE AU DESSUS
C  NTDL  : ORDRE DE LA MATRICE A ET NBRE DES COLONNES DE B
C  NCODSA: CODE DE STOCKAGE DE LA MATRICE A (1 SYMETRIQUE)
C                                           (0 DIAGONALE)
C                                           (-1 NON SYMETRIQUE)
C  MAT4  : MAT4(1)=0  MAT4(I+1) = ADRESSE DANS RMAT6 DU DERNIER
C                                 COEFFICIENT DE LA LIGNE I
C  MAT5  : MAT5(K)= NO DE LA COLONNE DU COEFFICIENT RMAT6(K)
C  RMAT6 : MATRICE A OU SEULS LES COEFFICIENTS NON NULS SONT STOCKES
C          LIGNE PAR LIGNE
C          MATRICE REELLE DOUBLE PRECISION
C  NDSM  : NBRE DE SECONDS MEMBRES
C  B     : SECONDS MEMBRES B(NDSM,NTDL) PRESENTEE AVEC 1 SEUL INDICE
C
C PARAMETRES DE SORTIE :
C  ---------------------
C  RMAT6  : EST MODIFIE EN SORTIE SELON NIVO
C  B      : EST MODIFIE EN SORTIE SELON NIVO
C  ATTENTION :
C  ----------
C  LA FONCTION LRNDL1 ADU ETRE EXECUTEE AU MOINS UNE FOIS AVANT L'ENTREE
C  DANS CETTE SUBROUTINE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR: A.PERRONNET LAN189 ET IRIA PARIS       DECEMBRE 1979
C               P.JOLY  LABO ANALYSE NUMERIQUE PARIS 6 OCTOBRE  1980
C ......................................................................
C
      DIMENSION MAT4(*),MAT5(*),RMAT6(*),B(NDSM,*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVA1/NZW(29),IMPRE,IFILL(3)
C
      X = VTG * V
C
      IF(NCODSA) 120,100,110
C
C     MATRICE DIAGONALE
C     -----------------
  100       DO 101 I=NOEUD1,NOEUD2,NOEUD3
            NO = NDL(I)
                 DO 102 IL=ND1,ND2,ND3
                 NODL = NO + IL
                 RMAT6(NODL) = VTG
                 IF(NIVO.EQ.0) GOTO 102
                      DO 103 K=1,NDSM
                      B(K,NODL) = X
  103                 CONTINUE
  102            CONTINUE
  101       CONTINUE
      GOTO 15
C
C     MATRICE SYMETRIQUE
C     -----------------
  110       DO 1 N=NOEUD1,NOEUD2,NOEUD3
            NO = NDL(N)
                 DO 2 IL=ND1,ND2,ND3
                 NODL = NO + IL
                 K1   = MAT4(NODL) + 1
                 KK2  = MAT4(NODL  + 1)
                 K2   = KK2 - 1
                 IF(K1.GT.K2) GOTO 13
                      DO 3 K=K1,K2
                      IF(NIVO.EQ.0) GOTO 10
C
C                     CONTRIBUTION DE V AUX SECONDS MEMBRES
C
                           DO 9 L=1,NDSM
                           B(L,MAT5(K)) = B(L,MAT5(K)) - RMAT6(K) * V
    9                      CONTINUE
C
C                     MISE A ZERO DE A(NODL,J) J=1,...,NODL
C
   10                 RMAT6(K) = 0.D0
    3                 CONTINUE
C
C                MISE A ZERO DE A(J,NODL) J=NODL+1,...,NTDL
C
   13            I1 = MIN(NODL+1,NTDL)
                      DO 4 I=I1,NTDL
                      K1 = MAT4(I) + 1
                      K2 = MAT4(I  + 1)
                           DO 5 K=K1,K2
                           IF(MAT5(K)-NODL) 5,6,4
    6                      IF(NIVO.EQ.0) GOTO 7
                                DO 8 L=1,NDSM
                                B(L,I) = B(L,I) - RMAT6(K) * V
    8                           CONTINUE
    7                      RMAT6(K) = 0.D0
                           GOTO 4
    5                      CONTINUE
    4                 CONTINUE
C
C                LE COEFFICIENT DIAGONAL
C
   14            IF(NIVO.EQ.0) GOTO 12
                      DO 11 L=1,NDSM
                      B(L,NODL) = X
   11                 CONTINUE
   12            RMAT6(KK2) = VTG
    2            CONTINUE
    1       CONTINUE
            GO TO 15
C
C     MATRICE NON SYMETRIQUE
C     ----------------------
  120       DO 21 N=NOEUD1,NOEUD2,NOEUD3
            NO = NDL(N)
                 DO 22 IL=ND1,ND2,ND3
                 NODL = NO + IL
                 K1   = MAT4(NODL) + 1
                 KK2  = MAT4(NODL  + 1)
                 K2   = KK2 - 1
                 IF(K1.GT.K2) GOTO 24
C                     MISE A ZERO DE A(NODL,J) J=1,...,NTDL
                      DO 23 K=K1,K2
   23                 RMAT6(K) = 0.D0
C
   24           IF(NIVO.EQ.0) GOTO 26
C                    LE SECOND MEMBRE
                      DO 25 L=1,NDSM
                      B(L,NODL) = X
   25                 CONTINUE
C                LE COEFFICIENT DIAGONAL
   26            RMAT6(KK2) = VTG
   22            CONTINUE
   21       CONTINUE
C
   15 IF(IMPRE.GE.9) WRITE (IMPRIM,50) NOEUD1,NOEUD2,NOEUD3,
     +                        ND1,ND2,ND3,V
C
C  50 FORMAT(/' SP BLGC1R : NODE',I6,' TO',I6,' BY STEPS OF',I3,        #GB
C    +' D.O.F',I3,' TO',I3,' BY STEPS OF',I3,/'   ARE FIXED TO : ',     #GB
C    + G14.6)                                                           #GB
C
   50 FORMAT(/' SP BLGC1R : DU NOEUD',I6,' A',I6,' PAR PAS DE',I3,      #F
     +' LES DL',I3,' A',I3,' PAR PAS DE',I3,/'   SONT FIXES A : ',G14.6)#F
C
      END
