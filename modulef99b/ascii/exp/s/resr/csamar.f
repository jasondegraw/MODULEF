      SUBROUTINE CSAMAR(M,RAPORT,ISEQ,NPAGE,NFMUA,NEMUA,
     +                  NTDL,MUA3,MUA4,RMUA5,MAT4,MAT5,AMAT6,LE)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : ELIMINER LES COEFFICIENTS A(I,J) TELS QUE
C  ---   ABS(A(I,J)) < ABS(A(I,I)) * RAPORT
C       LES COEFFICIENTS A SONT DANS LES PAGES M.S. DIRECT OU NON
C       DU FICHIER NFMUA EN ENTREE ET CEUX GARDES SONT MIS DANS LE
C       TABLEAU AMAT6 OU SEULS LES NON ZERO SONT STOCKES (CF S.D. AMAT)
C       VERSION REELLE SIMPLE PRECISION
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D ENTREE :
C  -------------------
C  RAPORT : PARAMETRE D ELIMINATION DES COEFFICIENTS DE RMUA5 (MUA5)
C  NPAGE  : NOMBRE DE PAGES DE LA MATRICE A SUR LE FICHIER NFMUA
C  NFMUA  : NUMERO DU FICHIER SUPPORT DE LA MATRICE A ( MUA )
C  NEMUA  : NOMBRE DE PAGES AVANT LA 1-ERE DE LA MATRICE A SUR NFMUA
C  NTDL   : ORDRE DE LA MATRICE A
C  MUA3(4,5)  : TABLEAUX DE LA SD MUA
C  RMUA5  : COEFFICIENTS DE A DE LA PAGE CONTENUE EN M.C.
C  LE     : NOMBRE DE MOTS DU TABLEAU MAT5
C  PARAMETRE RESULTAT :
C  ------------------
C  MAT4   : MAT4(1)=0 MAT4(I+1)=NO DANS AMAT6 DU I-EME COEFFICIENT DIAGO
C  MAT5   : MAT5(K)=NO DE LA COLONNE DU COEFFICIENT AMAT6(K)
C  AMAT6  : COEFFICIENTS DE LA MATRICE APRES REDUCTION SELON RAPORT
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : A.PERRONNET LAN189 PARIS ET IRIA DECEMBRE 1979
C ......................................................................
      DIMENSION M(*),MUA3(*),MUA4(*),RMUA5(*),MAT4(*),MAT5(*),AMAT6(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
   11 FORMAT(' %% ERREUR CSAMAR : DEBORDEMENT DE MAT5 ET AMAT6 AVANT',
     +' LA LIGNE',I12/'    REVOIR LA TAILLE DE M'/)
C
      L  = 0
      I1 = 1
      MAT4(1) = 0
C
      DO 1 N = 1 , NPAGE
C
C        LECTURE DE LA PAGE NEMUA + N DE LA MATRICE RMUA5
C
         IF ( ISEQ .EQ. 1 ) THEN
            READ (NFMUA) LONG,(RMUA5(I),I=1,LONG)
         ELSE
            CALL LECDIR(NFMUA,NEMUA + N,RMUA5)
         END IF
         I2  = MUA3(N + 1)
         IA0 = MUA4( I1  )
         J1  = IA0 + 1
         IA  = 0
C
C        BOUCLE SUR LES LIGNES I1 A I2 DE LA PAGE LUE DANS RMUA5
C
         DO 2 I = I1 , I2
            J2  = MUA4(I + 1)
            S   = RMUA5(J2-IA0) * RAPORT
            S   = ABS( S )
            NJJ = I - J2
            DO 4 J = J1 , J2
               IA = IA + 1
               IF( ABS( RMUA5(IA) ) .LT. S) GOTO 4
C
C              LE COEFFICIENT EST STOCKE DANS AMAT6(L)
C
               L        = L + 1
               IF ( L .GT. LE ) THEN
                  WRITE (IMPRIM,11) J2
                  IF ( ISEQ .EQ. 0 ) CALL FERDIR(NFMUA,M)
                  STOP
               END IF
               MAT5 (L) = NJJ + J
               AMAT6(L) = RMUA5(IA)
    4       CONTINUE
            MAT4(I + 1) = L
            J1 = J2 + 1
    2    CONTINUE
         I1 = I2 + 1
    1 CONTINUE
C
      LE = L
      END
