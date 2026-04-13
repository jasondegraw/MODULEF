      SUBROUTINE DRCHID(NIVEAU,NTDL,NCODSA,MAT4,MAT5,AMAT6,B,X)
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                     S.P. DRCHID
C                    ---------------
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT: DESCENTE ET/OU REMONTEE D UN SYSTEME LINEAIRE FACTORISE SOUS
C ---- LA FORME  A * X = L * TL * X = B   DE CHOLESKY
C      LA MATRICE A EST SYMETRIQUE OU DIAGONALE
C      L EST UNE MATRICE TRIANGULAIRE INFERIEURE RANGEE SOUS FORME
C      AMAT C EST A DIRE QUE SEULS LES NON ZEROS SONT STOCKES
C      LE S.P. CHIN1D DOIT ETRE EXECUTE AUPARAVANT
C      LA FACTORISATION EST COMPLETE OU NON
C      UN SEUL SECOND MEMBRE EST PERMIS
C
C PARAMETRES D ENTREE:
C --------------------
C NIVEAU : 0  TL*X=B  REMONTEE SEULEMENT VALABLE SI X=B SINON ERREUR
C          1  L *X=B  DESCENTE SEULEMENT
C          >1 L*TL*X=B DESCENTE ET REMONTEE
C NTDL   : ORDRE DE LA MATRICE ET DU SECOND MEMBRE
C NCODSA : 0 MATRICE AMAT6 DIAGONALE, >0 AMAT6 SYMETRIQUE
C MAT4   : MAT4(1) = 0 , MAT4(I+1) = ADRESSE DANS A DU I-EME COEFFICIENT
C                                    DIAGONAL SI A NON DIAGONALE
C                      , MAT4( 2 ) = NBRE TOTAL DE D.L. SI A DIAGONALE
C MAT5   : MAT5(K) = NO DE LA COLONNE DU COEFFICIENT AMAT6(K)
C AMAT6  : MATRICE L RESULTAT DE LA FACTORISATION INCOMPLETE DE CHOLESKY
C          ISSUE DE L EXECUTION DE CHMC1D
C B      : TABLEAU B(NTDL) DU  SECOND  MEMBRE
C
C PARAMETRE DE SORTIE:
C --------------------
C X      : TABLEAU X(NTDL) SOLUTION
C
C REMARQUE:SI NIVEAU >=1 B ET X PEUVENT ETRE IDENTIQUES A L APPEL
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : A.PERRONNET LAN189 PARIS ET IRIA DECEMBRE 1979
C                 MODIFIE MARINA VIDRASCU  INRIA 1991
C.......................................................................
      DOUBLE PRECISION AMAT6,B,X,S,DPDOT
      DIMENSION MAT4(*),MAT5(*),AMAT6(*),B(NTDL),X(NTDL)
 3001 FORMAT(' ERREUR DRCHID :  NCODSA=',I5,' <0 AU LIEU DE >=0'/)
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
         IF(NIVEAU .NE. 0) THEN
            DO 1 I = 1,NTDL
               N    = MAT4(I+1)-MAT4(I)-1
               X(I) = B(I)-DPDOT(N,X,MAT5(MAT4(I)+1),AMAT6(MAT4(I)+1))
               X(I) = X(I)/AMAT6(MAT4(I+1))
 1          CONTINUE
         END IF
C
C        LA REMONTEE
C        -----------
C
         IF (NIVEAU .NE. 1) THEN
C
             DO 4 I = NTDL,1,-1
                N    = MAT4(I+1)-MAT4(I)-1
                S    = X(I)/AMAT6(MAT4(I+1))
                X(I) = S
                CALL DPAXPY(N,-S,AMAT6(MAT4(I)+1),X,MAT5(MAT4(I)+1))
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
