      SUBROUTINE DRCR1R(MUDL,A,BE,NTDL,NDSM,NIVEAU,BS)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                     S.P. DRCR1R
C                    ---------------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT: DESCENTE ET/OU REMONTEE D UN SYSTEME LINEAIRE FACTORISE SOUS
C ---- LA FORME  A * B = L * D * TL * B = B0 DITE DE CROUT
C      L EST UNE MATRICE TRIANGULAIRE INFERIEURE A DIAGONALE UNITE
C      D EST UNE MATRICE DIAGONALE INVERSIBLE
C      STOCKEES SOUS FORME PROFIL DANS A
C      CRMC1R DOIT ETRE EXECUTE AVANT.
C      VERSION REELLE SIMPLE PRECISION
C
C PARAMETRES D ENTREE:
C --------------------
C MUDL   : POINTEUR SUR CHAQUE COEFFICIENT DIAGONAL DE A
C          MUDL(1) = 0 , MUDL(I+1) = ADRESSE DANS A DU I-EME COEFFICIENT
C                                    DIAGONAL SI A NON DIAGONALE
C                      , MUDL( 2 ) = NBRE TOTAL DE D.L. SI A DIAGONALE
C A      : MATRICE L,D RESULTATS DE LA FACTORISATION DE CROUT
C          ISSUE DE L EXECUTION DE CRMC1R
C BE     : TABLEAU BE(NDSM,NTDL) DES NDSM SECONDS MEMBRES
C NTDL   : ORDRE DE LA MATRICE A
C NDSM   : NOMBRE DE SECONDS MEMBRES
C NIVEAU : 0  TL*B=B0 REMONTEES SEULEMENT VALABLE SI B=B0 SINON ERREUR
C          1  L *B=B0 DESCENTES SEULEMENT
C          2  L*D*X=B0 DESCENTES ET PRODUITS DIAGONAUX
C          3  L*D*TL*B=B0 RESOLUTIONS TOTALES
C          4  D*TL*B=B0 PRODUITS DIAGONAUX ET REMONTEES
C                       SEULEMENT VALABLE SI B0 = B EN ENTREE
C
C PARAMETRE DE SORTIE:
C --------------------
C B      : TABLEAU B(NDSM,NTDL) DES SOLUTIONS
C          SI NIVEAU =0 OU 4 B0 ET B DOIVENT ETRE IDENTIQUES A L APPEL
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEUR : MARINA VIDRASCU INRIA 1989
C ......................................................................
      DIMENSION A(*),BE(NDSM,*),BS(NDSM,*),MUDL(0:*)
C
      II = MUDL(1)
      IF ( II .EQ. NTDL ) THEN
C     -- MATRICE DIAGONALE  --
         DO 1 NCAS=1,NDSM
         DO 1 I=1,NTDL
              BS(NCAS,I) = BE(NCAS,I) / A(I)
    1    CONTINUE
      ELSE
C     -- MATRICE SYMETRIQUE  --
         IF ( NIVEAU .NE. 0  .AND. NIVEAU .NE. 4) THEN
C        -- DESCENTES  --
            DO 20 I=1,NTDL
               IJ = II + 1
               II = MUDL(I)
               KJ = I  - II
               DO 15 NCAS=1,NDSM
                  Y = SDOT(II-IJ,A(IJ),1,BS(NCAS,IJ+KJ),NDSM)
                  BS(NCAS,I) =  BE(NCAS,I) - Y
15             CONTINUE
20          CONTINUE
         END IF
C     -- PRODUITS DIAGONAUX
         IF ( NIVEAU .GT.1) THEN
            DO 10 NCAS=1,NDSM
            DO 10 I=1,NTDL
               BS(NCAS,I) = BS(NCAS,I) / A(MUDL(I))
   10       CONTINUE
         END IF
         IF ( NIVEAU .EQ. 1 .OR. NIVEAU .EQ. 2 ) RETURN
C        --  REMONTEES  --
            IJ = MUDL(NTDL) + 1
            DO 40 I = NTDL , 1 , -1
               II = IJ - 1
               IJ = MUDL(I-1) + 1
               KJ =  II - I
               DO 35 NCAS=1,NDSM
                  CALL SAXPY(I-IJ+KJ,-BS(NCAS,I),A(IJ),1,
     &                      BS(NCAS,IJ-KJ),NDSM)
35             CONTINUE
40          CONTINUE
      ENDIF
      END
