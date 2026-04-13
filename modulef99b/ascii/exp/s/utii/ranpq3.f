      SUBROUTINE RANPQ3(NCGE,NNO,NONO,NPO,NOPOI,COORP,SOLU,XX,YY,ZZ,SOL,
     +                  NTRIP1)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : DECOMPOSER L'ELEMENT EN TRIANGLES P1 UNIQUEMENT
C        L'ELEMENT EST PLACE DANS UN ESPACE TRIDIMENSIONNEL.
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D'ENTREE :
C  -------------------
C  NCGE,NNO,NONO(*),NPO,NOPOI(*) : NOTATIONS HABITUELLES
C  COORP   : COORDONNEES DES POINTS
C  SOLU    : TABLEAU DES SOLUTIONS = B4(NDSMT,NDT,1:NOE)
C            AVEC NDSMT : LE SECOND MEMBRE CONSIDERE ( ENTRE 1 ET NDSM )
C                 NDT   : LE D.L. CONSIDERE ( ENTRE 1 ET ND )
C                 B4    : LE TABLEAU B4 CONSIDERE
C            REMARQUE   : LE SP CHARB4 CREE SOLU A PARTIR DU B4 GLOBAL
C  PARAMETRES DE SORTIE :
C  ---------------------
C  XX(*),YY(*),ZZ(*) : COORDONNEES DES POINTS P1
C  SOL     : SOLUTIONS CORRESPONDANTES
C  NTRIP1  : NOMBRE D ELEMENT P1 DANS LA DECOMPOSITION DE L ELEMENT
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR  : PL GEORGE   (A.GOLGOLAB)   INRIA  1987
C  ....................................................................
      DIMENSION NONO(*),NOPOI(*),COORP(3,*),SOLU(*),XX(*),YY(*),ZZ(*),
     +          SOL(*),SOLP1(3),SOLP2(6),SOLQ1(4),SOLQ2(9),INDIC(4)
  100 FORMAT('  %% ERREUR RANPQ3 : ELEMENT NON COMPATIBLE , STOP '/)
C
      IMPRIM = IINFO('I')
      GO TO (1,1,2,2,1,1,1,1),NCGE
    1 CONTINUE
      WRITE (IMPRIM,100)
      STOP
    2 CONTINUE
      IF ( NCGE .NE. 3 ) GO TO 10
C  --------------------------------------------------------
C  -------------------  TRIANGLE  -------------------------
C  --------------------------------------------------------
      IF ( NPO .NE. 3  .AND.  NPO .NE. 6 ) GO TO 1
      IF ( NNO .NE. 3 ) GO TO 4
C  ---- TRIANGLE  P1  ----
      NTRIP1 = 1
      NUMER = 0
      DO 3 J=1,3
         SOLP1(J) = SOLU(NONO(J))
         INDIC(J) = J
    3 CONTINUE
      CALL RAN3P1(NUMER,COORP,INDIC,SOLP1,XX,YY,ZZ,SOL)
      RETURN
    4 CONTINUE
      IF ( NNO .NE. 6 ) GO TO 1
C  ---- TRIANGLE P2  ----
      DO 5 J=1,6
         SOLP2(J)     = SOLU(NONO(J))
    5 CONTINUE
      NTRIP1 = 4
      CALL RAN3P2(NPO,COORP,SOLP2,XX,YY,ZZ,SOL)
      RETURN
C  ---------------------------------------------------------
C  --------------------- QUADRANGLE  -----------------------
C  ---------------------------------------------------------
   10 CONTINUE
      IF ( NPO .NE. 4  .AND.  NPO .NE. 8 ) GO TO 1
      IF ( NNO .NE. 4 ) GO TO 12
C  ----- QUADRANGLE Q1 ----
      DO 11 J=1,4
         SOLQ1(J) = SOLU(NONO(J))
         INDIC(J) = J
   11 CONTINUE
      NTRIP1 = 4
      NUMER = 0
      CALL RAN3Q1(NUMER,COORP,INDIC,SOLQ1,XX,YY,ZZ,SOL)
      RETURN
C  ---- QUADRANGLE Q2  ----
   12 CONTINUE
      DO 15 J=1,NNO
         SOLQ2(J) = SOLU(NONO(J))
   15 CONTINUE
      NTRIP1 = 16
      CALL RAN3Q2(NPO,NNO,COORP,SOLQ2,XX,YY,ZZ,SOL)
      END
