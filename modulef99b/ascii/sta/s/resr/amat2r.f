      SUBROUTINE AMAT2R(NTDL,NCODS1,MAT41,MAT51,AMAT61,ALFA1,
     +                       NCODS2,MAT42,MAT52,AMAT62,ALFA2,
     +                       NCODS3,MAT43,MAT53,AMAT63,LMAT53)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                     S.P. AMAT2R
C                     -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : FAIRE LA COMBINAISON LINEAIRE DE 2 MATRICES DE TYPE AMAT
C ----- OU SEULS LES NON ZERO SONT STOCKES
C       VERSION REELLE SIMPLE PRECISION
C
C PARAMETRES D ENTREE :
C ---------------------
C NTDL   : ORDRE DE LA MATRICE AMAT61
C NCODS1 : MODE DE STOCKAGE DE AMAT61 0 DIAGONALE
C                                     1 SYMETRIQUE
C MAT41  : MAT41(1)=0 MAT41(I+1)=ADRESSE DU COEFFICIENT DIAGONAL DE LA
C          LIGNE I DANS LES TABLEAUX MAT51 ET AMAT61
C MAT51  : MAT51(K)=NO DE LA COLONNE DU COEFFICIENT AMAT61(K)
C AMAT61 : COEFFICIENTS DE LA MATRICE RANGES PAR LIGNE
C          LE COEFFICIENT DIAGONAL EN DERNIER
C ALFA1  : LE COEFFICIENT REEL DOUBLE PRECISION DE AMAT51
C NCODS2 : MODE DE STOCKAGE DE AMAT62 0 DIAGONALE
C                                     1 SYMETRIQUE
C          ATTENTION SEULS CAS PERMIS (NCODS1,NCODS2)=(0,0) (0,1) (1,1)
C          ---------
C MAT42  : MAT42(1)=0 MAT42(I+1)=ADRESSE DU COEFFICIENT DIAGONAL DE LA
C          LIGNE I DANS LES TABLEAUX MAT52 ET AMAT62
C MAT52  : MAT52(K)=NO DE LA COLONNE DU COEFFICIENT AMAT62(K)
C AMAT62 : COEFFICIENTS DE LA MATRICE RANGES PAR LIGNE
C          LE COEFFICIENT DIAGONAL EN DERNIER
C ALFA2  : LE COEFFICIENT REEL DOUBLE PRECISION DE AMAT52
C LMAT53 : NOMBRE DE VARIABLES DES TABLEAUX MAT53 ET AMAT63
C
C PARAMETRES RESULTATS:
C ---------------------
C NCODS3 : MODE DE STOCKAGE DE AMAT63 0 DIAGONALE
C                                     1 SYMETRIQUE
C MAT43  : MAT43(1)=0 MAT43(I+1)=ADRESSE DU COEFFICIENT DIAGONAL DE LA
C          LIGNE I DANS LES TABLEAUX MAT53 ET AMAT63
C MAT53  : MAT53(K)=NO DE LA COLONNE DU COEFFICIENT AMAT63(K)
C AMAT63 : COEFFICIENTS DE LA MATRICE RANGES PAR LIGNE
C          APRES RELATION LINEAIRE
C LMAT53 : NOMBRE DE VARIABLES DES TABLEAUX MAT53 ET AMAT63
C          A LA FIN DU TRAITEMENT
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : A.PERRONNET LAN189 PARIS ET IRIA  DECEMBRE 1979
C ......................................................................
      DOUBLE PRECISION ALFA1,ALFA2
      DIMENSION MAT41(*),MAT51(*),AMAT61(*),
     +          MAT42(*),MAT52(*),AMAT62(*),
     +          MAT43(*),MAT53(*),AMAT63(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
  100 FORMAT('0ERREUR AMAT2R:(NCODS1,NCODS2)=(',I5,',',I5,') AU LIEU DE
     +(0,0) OU (0,1) OU (1,1)'/)
  102 FORMAT('0ERREUR AMAT2R:LMAT53=',I10,' AU LIEU DE',I10/)
  101 FORMAT('0ERREUR AMAT2R:LIGNE',I10,' LMAT53=',I10,'.AUGMENTER LA
     + TAILLE DES TABLEAUX MAT53,AMAT63'/)
C
      MAT43(1) = 0
      IF(NCODS1) 1 , 2 , 3
C
    1 WRITE (IMPRIM,100) NCODS1,NCODS2
      STOP
C
C     AMAT61 EST DIAGONALE
C     --------------------
C
    2 IF(NCODS2) 1 , 4 , 5
C
C     AMAT61 ET AMAT62 SONT DIAGONALES
C     --------------------------------
C
    4 ALFA1R = ALFA1
      ALFA2R = ALFA2
      CALL CL2VER(NTDL,ALFA1R,AMAT61,ALFA2R,AMAT62,AMAT63)
      NCODS3   = 0
      MAT43(2) = NTDL
      LMAT53   = NTDL
      GOTO 1000
C
C     AMAT61 DIAGONALE AMAT62 SYMETRIQUE
C     ----------------------------------
C
    5 IF(MAT42(NTDL+1).LE.LMAT53) GOTO 15
C
      WRITE (IMPRIM,102) LMAT53,MAT42(NTDL+1)
      STOP
C
   15 K1 = 1
            DO 6 I = 1, NTDL
            K2 = MAT42(I+1) - 1
            IF(K1 .GT. K2) GOTO 7
C
C           LES COEFFICIENTS NON DIAGONAUX
C           ------------------------------
C
                 DO 8 K = K1 , K2
                 AMAT63(K) = ALFA2 * AMAT62(K)
                 MAT53 (K) = MAT52(K)
    8            CONTINUE
C
C           LE COEFFICIENT DIAGONAL
C           -----------------------
C
    7       K2 = K2 + 1
            AMAT63(K2 ) = ALFA1 * AMAT61(I) + ALFA2 * AMAT62(K2)
            MAT53 (K2 ) = MAT52(K2)
            MAT43 (I+1) = K2
            K1          = K2 + 1
    6       CONTINUE
      LMAT53            = K2
      NCODS3            = 1
      GOTO 1000
C
C     AMAT61 SYMETRIQUE
C     -----------------
C
    3 IF(NCODS2) 1 , 1 , 9
C
C     AMAT61 ET AMAT62 SYMETRIQUES
C     ----------------------------
C
    9 L  = 0
      K1 = 1
      K2 = 1
C
C     LA BOUCLE SUR LES LIGNES
C     ------------------------
C
            DO 10 I = 1 , NTDL
            N1 = MAT51( K1 )
            N2 = MAT52( K2 )
C
   14       L  = L + 1
            IF(L .LE. LMAT53) GOTO 20
C
C           ERREUR DEBORDEMENT DES TABLEAUX MAT53 ET AMAT63
C           -----------------------------------------------
C
            WRITE (IMPRIM,101) I,L
            STOP
C
   20       IF(N1 - N2) 11 , 12 , 13
C
C           SEUL AMAT61(K1) EXISTE
C           ----------------------
C
   11       AMAT63(L) = ALFA1 * AMAT61(K1)
            MAT53 (L) = N1
            K1        = K1 + 1
            N1        = MAT51(K1)
            GOTO 14
C
C           SEUL AMAT62(K2) EXISTE
C           ----------------------
C
   13       AMAT63(L) = ALFA2 * AMAT62(K2)
            MAT53 (I) = N2
            K2        = K2 + 1
            N2        = MAT52(K2)
            GOTO 14
C
C           AMAT61(K1) ET AMAT62(K2) ONT MEME NO DE COLONNE
C           -----------------------------------------------
C
   12       AMAT63(L) = ALFA1 * AMAT61(K1) + ALFA2 * AMAT62(K2)
            MAT53 (L) = N1
            K1        = K1 + 1
            K2        = K2 + 1
            IF(N1 .EQ. I  .AND.  N2 .EQ. I) GOTO 16
            N1        = MAT51(K1)
            N2        = MAT52(K2)
            GOTO 14
C
   16       MAT43(I+1)= L
   10       CONTINUE
C
      NCODS3 = 1
      LMAT53 = L
C
 1000 RETURN
      END
