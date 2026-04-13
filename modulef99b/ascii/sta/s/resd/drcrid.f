      SUBROUTINE DRCRID(NIVEAU,NTDL,NCODSA,MAT4,MAT5,AMAT6,B,X)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                     S.P. DRCRID
C                    ---------------
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT
C ---- LA FORME  A * X = L * D * TL * X = B  DITE DE CROUT
C      LA MATRICE A EST SYMETRIQUE OU DIAGONALE
C      L EST UNE MATRICE TRIANGULAIRE INFERIEURE RANGEE SOUS FORME
C      AMAT C EST A DIRE QUE SEULS LES NON ZEROS SONT STOCKES
C      D EST UNE MATRICE DIAGONALE STOCKEE SUR CELLE DE L QUI EST UNITE
C      LE S.P. CRIN1D DOIT ETRE EXECUTE AUPARAVANT
C      LA FACTORISATION EST COMPLETE OU NON
C      UN SEUL SECOND MEMBRE EST PERMIS
C      VERSION REELLE SIMPLE PRECISION
C
C PARAMETRES D ENTREE:
C --------------------
C NIVEAU : 0  TL*X=B  REMONTEE SEULEMENT VALABLE SI X=B  SINON ERREUR
C          1  L *X=B  DESCENTE SEULEMENT
C          2  L *D*X=B DESCENTE ET PRODUIT DIAGONAL
C          3  L *D*TL*X=B DESCENTE PRODUIT DIAGONAL REMONTEE
C          4  D *TL*X=B  PRODUIT DIAGONAL ET REMONTEE
C NTDL   : ORDRE DE LA MATRICE ET DES SECONDS MEMBRES
C NCODSA : 0 MATRICE AMAT6 DIAGONALE, >0 AMAT6 SYMETRIQUE
C MAT4   : MAT4(1) = 0 , MAT4(I+1) = ADRESSE DANS A DU I-EME COEFFICIENT
C                                    DIAGONAL SI A NON DIAGONALE
C                      , MAT4( 2 ) = NBRE TOTAL DE D.L. SI A DIAGONALE
C MAT5   : MAT5(K) = NO DE LA COLONNE DU COEFFICIENT AMAT6(K)
C AMAT6  : MATRICE L D RESULTAT DE LA FACTORISATION INCOMPLETE DE CROUT
C          ISSUE DE L EXECUTION DE CRMC1D
C B      : TABLEAU B(NTDL) DU  SECOND  MEMBRE
C
C PARAMETRE DE SORTIE:
C --------------------
C X      : TABLEAU X(NTDL) SOLUTION
C
C REMARQUE:SI NIVEAU =1,2,3 X ET B PEUVENT ETRE IDENTIQUES A L APPEL
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : A.PERRONNET LAN189 PARIS ET IRIA DECEMBRE 1979
C                 MODIFIE MARINA VIDRASCU  INRIA 1991
C ......................................................................
      DOUBLE PRECISION AMAT6,B,X,S,DPDOT
      DIMENSION MAT4(*),MAT5(*),AMAT6(*),B(NTDL),X(NTDL)
 3001 FORMAT(' ERREUR DRCRID : NCODSA=',I5,' <0 AU LIEU DE >=0'/)
C
      IMPRIM = IINFO('I')
      IF ( NCODSA .GT. 0 ) THEN
C
C        AMAT6 MATRICE SYMETRIQUE
C        ------------------------
C
C        LA  DESCENTE
C        -------------
C
         IF (NIVEAU .EQ. 1 .OR. NIVEAU .EQ. 2 .OR. NIVEAU .EQ. 3 ) THEN
            DO 1 I = 1,NTDL
               N    = MAT4(I+1)-MAT4(I)-1
               X(I) = B(I)-DPDOT(N,X,MAT5(MAT4(I)+1),AMAT6(MAT4(I)+1))
 1          CONTINUE
         END IF
C        ---   ((D)) * (X) = (B)   ---
C        -----------------------------
         IF (NIVEAU .EQ. 4 .OR. NIVEAU .EQ. 2 .OR. NIVEAU .EQ. 3 ) THEN
            DO 2 I = 1,NTDL
               X(I) = X(I)/AMAT6(MAT4(I+1))
 2          CONTINUE
         END IF
C
C        LA REMONTEE
C        -----------
C
         IF (NIVEAU .EQ. 4 .OR. NIVEAU .EQ. 0 .OR. NIVEAU .EQ. 3 ) THEN
             DO 4 I = NTDL,1,-1
                N    = MAT4(I+1)-MAT4(I)-1
                CALL DPAXPY(N,-X(I),AMAT6(MAT4(I)+1),X,MAT5(MAT4(I)+1))
   4         CONTINUE
         END IF
      ELSE IF (NCODSA .EQ. 0) THEN
C
C        AMAT6 DIAGONALE
C        ---------------
C
         CALL AXEBDD(NTDL,1,AMAT6,B, X)
      ELSE IF (NCODSA .LT. 0) THEN
C
C        AMAT6 NON SYMETRIQUE
C        --------------------
C
         WRITE (IMPRIM,3001) NCODSA
         STOP
      END IF
      END
