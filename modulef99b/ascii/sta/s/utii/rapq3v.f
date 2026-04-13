      SUBROUTINE RAPQ3V(NCGE,NNO,NONO,NPO,NOPOI,COORP,SOLU,XX,YY,ZZ,SOL,
     +                  NTRIP1,NDIM)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : DECOMPOSER L'ELEMENT EN TRIANGLES P1 UNIQUEMENT
C  ---   L'ELEMENT EST PLACE DANS UN ESPACE TRIDIMENSIONNEL.
C        LA SOLUTION EST VECTORIELLE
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
C  NDIM    : DIMENSION DE L'ESPACE
C  PARAMETRES DE SORTIE :
C  ---------------------
C  XX(*),YY(*),ZZ(*) : COORDONNEES DES POINTS P1
C  SOL     : SOLUTIONS CORRESPONDANTES
C  NTRIP1  : NOMBRE D ELEMENT P1 DANS LA DECOMPOSITION DE L ELEMENT
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR  : PL GEORGE   (A.GOLGOLAB)   INRIA  1987
C  ....................................................................
      DIMENSION NONO(*),NOPOI(*),COORP(NDIM,*),SOLU(NDIM,*),XX(*),YY(*)
     +          ,SOL(3,*),SOLP1(3,3),SOLP2(3,6),SOLQ1(3,4),
     +          INDIC(4),ZZ(*),SOLQ2(3,9)
  100 FORMAT('  %% ERREUR RAPQ3V : ELEMENT NON COMPATIBLE , STOP '/)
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
         DO 7 I = 1 , NDIM
            SOLP1(I,J) = SOLU(I,NONO(J))
    7    CONTINUE
         INDIC(J) = J
    3 CONTINUE
      CALL RA3P1V(NUMER,COORP,INDIC,SOLP1,XX,YY,ZZ,SOL,NDIM)
      RETURN
    4 CONTINUE
      IF ( NNO .NE. 6 ) GO TO 1
C  ---- TRIANGLE P2  ----
      DO 5 J=1,6
         DO 8 I = 1 , NDIM
            SOLP2(I,J)     = SOLU(I,NONO(J))
    8    CONTINUE
    5 CONTINUE
      NTRIP1 = 4
      CALL RA3P2V(NPO,COORP,SOLP2,XX,YY,ZZ,SOL,NDIM)
      RETURN
C  ---------------------------------------------------------
C  --------------------- QUADRANGLE  -----------------------
C  ---------------------------------------------------------
   10 CONTINUE
      IF ( NPO .NE. 4  .AND.  NPO .NE. 8 ) GO TO 1
      IF ( NNO .NE. 4 ) GO TO 12
C  ----- QUADRANGLE Q1 ----
      DO 11 J=1,4
         DO 6 I = 1 , NDIM
            SOLQ1(I,J) = SOLU(I,NONO(J))
    6    CONTINUE
         INDIC(J) = J
   11 CONTINUE
      NTRIP1 = 4
      NUMER = 0
      CALL RA3Q1V(NUMER,COORP,INDIC,SOLQ1,XX,YY,ZZ,SOL,NDIM)
      RETURN
C  ---- QUADRANGLE Q2  ----
   12 CONTINUE
      DO 15 J=1,NNO
         DO 9 I = 1 ,NDIM
            SOLQ2(I,J) = SOLU(I,NONO(J))
    9    CONTINUE
   15 CONTINUE
      NTRIP1 = 16
      CALL RA3Q2V(NPO,NNO,COORP,SOLQ2,XX,YY,ZZ,SOL,NDIM)
      END
