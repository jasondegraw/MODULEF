      SUBROUTINE RANGPQ(NOM1,NOM2,NCGE,NNO,NONO,NPO,NOPOI,COORP,
     +                  SOLU,XX,YY,SOL,NTRIP1)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : DECOMPOSER L'ELEMENT EN TRIANGLES P1 UNIQUEMENT
C  ---  
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D'ENTREE :
C  -------------------  
C  NOM1, NOM2 : NOMS DE L'ELEMENT
C  NCGE,NNO,NONO(*),NPO,NOPOI(*) : NOTATIONS HABITUELLES
C  COORP   : COORDONNEES DES POINTS
C  SOLU    : TABLEAU DES SOLUTIONS = B4(NDSMT,NDT,1:NOE)
C            AVEC NDSMT : LE SECOND MEMBRE CONSIDERE ( ENTRE 1 ET NDSM )
C                 NDT   : LE D.L. CONSIDERE ( ENTRE 1 ET ND )
C                 B4    : LE TABLEAU B4 CONSIDERE
C            REMARQUE   : LE SP CHARB4 CREE SOLU A PARTIR DU B4 GLOBAL
C  PARAMETRES DE SORTIE :
C  ---------------------
C  XX(*),YY(*) : COORDONNEES DES POINTS P1
C  SOL     : SOLUTIONS CORRESPONDANTES
C  NTRIP1  : NOMBRE D ELEMENT P1 DANS LA DECOMPOSITION DE L ELEMENT
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++ 
C
C  SUBROUTINE A COMPLETER POUR TOUT NOUVEL ELEMENT INTERPRETE EN P1.   
C
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR  : PL GEORGE  INRIA  1987
C  PASSE 'SEGM' : JM FAVIE  - ESEM ORLEANS - 1997
C  ....................................................................
      DIMENSION NONO(*),NOPOI(*),COORP(2,*),SOLU(*),XX(*),YY(*),
     +          SOL(*),SOLP1(3),SOLP2(6),SOLQ1(4),SOLQ2(9),INDIC(4),
     +          SOLQ5(5)
      CHARACTER*4 NOM1,NOM2
  200 FORMAT(' %% ERREUR RANGPQ : ELEMENT "',A4,A4,'" NON CONNU'///
     +       ' VOIR LE SP RANGPQ ET AJOUTER CET ELEMENT'///)
C
      IMPRIM = IINFO('I') 
C     -------------------------------------------------------
C     ------------         LES TRIANGLES         ------------
C     -------------------------------------------------------
      IF ( NOM1 .EQ. 'TRIA'  ) THEN
C        -------------   TRIANGLE :  NOM COMMENCANT PAR TRIA
         IF( NOM2 .EQ. '2P1D' ) THEN  
C        ------   TRIA 2P1D   ------
             NTRIP1 = 1
             NUMER  = 0
             DO 301 J=1,NNO
                SOLP1(J) = SOLU(NONO(J))
                INDIC(J) = J
  301        CONTINUE
             CALL RANGP1(NUMER,COORP,INDIC,SOLP1,XX,YY,SOL)
         ELSE IF( NOM2 .EQ. 'AP1D' ) THEN  
C        ------   TRIA AP1D   ------
             NTRIP1 = 1
             NUMER  = 0
             DO 339 J=1,NNO
                SOLP1(J) = SOLU(NONO(J))
                INDIC(J) = J
  339        CONTINUE
             CALL RANGP1(NUMER,COORP,INDIC,SOLP1,XX,YY,SOL)
         ELSE IF ( NOM2 .EQ. '2P2D' ) THEN  
C        ------   TRIA 2P2D   ------
             NTRIP1 = 4
             DO 302 J=1,NNO
                SOLP2(J)     = SOLU(NONO(J))
  302        CONTINUE
             CALL RANGP2(NPO,COORP,SOLP2,XX,YY,SOL)
         ELSE IF ( NOM2 .EQ. '2P2C' ) THEN  
C        ------   TRIA 2P2C   ------
             NTRIP1 = 4
             DO 303 J=1,NNO
                SOLP2(J)     = SOLU(NONO(J))
  303        CONTINUE
             CALL RANGP2(NPO,COORP,SOLP2,XX,YY,SOL) 
         ELSE IF ( NOM2 .EQ. 'AP2C' ) THEN  
C        ------   TRIA AP2C   ------
             NTRIP1 = 4
             DO 345 J=1,NNO
                SOLP2(J)     = SOLU(NONO(J))
  345        CONTINUE
             CALL RANGP2(NPO,COORP,SOLP2,XX,YY,SOL) 
         ELSE IF( NOM2 .EQ. '2P3D' ) THEN  
C        ------   TRIA 2P3D   ------
             NTRIP1 = 1
             NUMER  = 0
             DO 340 J=1,NNO
                SOLP1(J) = SOLU(NONO(J))
                INDIC(J) = J
  340        CONTINUE
             CALL RANGP1(NUMER,COORP,INDIC,SOLP1,XX,YY,SOL)
         ELSE IF( NOM2 .EQ. 'CLTR' ) THEN  
C        ------   TRIA CLTR   ------
             NTRIP1 = 1
             NUMER  = 0
             DO 348 J=1,NNO
                SOLP1(J) = SOLU(NONO(J))
                INDIC(J) = J
  348        CONTINUE
             CALL RANGP1(NUMER,COORP,INDIC,SOLP1,XX,YY,SOL)
         ELSE
             WRITE (IMPRIM,200) NOM1,NOM2  
             CALL TILT
         END IF 
C     -------------------------------------------------------
C     ------------         LES QUADRANGLES       ------------
C     -------------------------------------------------------
      ELSE IF ( NOM1 .EQ. 'QUAD' ) THEN
         IF ( NOM2 .EQ. '2Q1D' ) THEN
C        ------   QUAD 2Q1D   ------
             NTRIP1 = 4
             DO 406 J=1,NNO
               SOLQ1(J) = SOLU(NONO(J))
               INDIC(J) = J
  406        CONTINUE
             NUMER = 0
             CALL RANGQ1(NUMER,COORP,INDIC,SOLQ1,XX,YY,SOL) 
         ELSE IF ( NOM2 .EQ. '1SUP' ) THEN
C        ------   QUAD 1SUP   ------
             NTRIP1 = 4
             DO 454 J=1,NNO
               SOLQ1(J) = SOLU(NONO(J))
               INDIC(J) = J
  454        CONTINUE
             NUMER = 0
             CALL RANGQ1(NUMER,COORP,INDIC,SOLQ1,XX,YY,SOL) 
         ELSE IF ( NOM2 .EQ. 'AQ1C' ) THEN
C        ------   QUAD AQ1C   ------
             NTRIP1 = 4
             DO 440 J=1,NNO
               SOLQ1(J) = SOLU(NONO(J))
               INDIC(J) = J
  440        CONTINUE
             NUMER = 0
             CALL RANGQ1(NUMER,COORP,INDIC,SOLQ1,XX,YY,SOL) 
         ELSE IF ( NOM2 .EQ. '2Q2D' ) THEN
C        ------   QUAD 2Q2D   ------
             NTRIP1 = 16
             DO 407 J=1,NNO
                SOLQ2(J) = SOLU(NONO(J))
  407        CONTINUE
             CALL RANGQ2(NPO,NNO,COORP,SOLQ2,XX,YY,SOL)
         ELSE IF ( NOM2 .EQ. '2Q2C' ) THEN
C        ------   QUAD 2Q2C   ------
             NTRIP1 = 16
             DO 408 J=1,NNO
                SOLQ2(J) = SOLU(NONO(J))
  408        CONTINUE
             CALL RANGQ2(NPO,NNO,COORP,SOLQ2,XX,YY,SOL)  
         ELSE IF ( NOM2 .EQ. 'AQ2C' ) THEN
C        ------   QUAD AQ2C   ------
             NTRIP1 = 16
             DO 446 J=1,NNO
                SOLQ2(J) = SOLU(NONO(J))
  446        CONTINUE
             CALL RANGQ2(NPO,NNO,COORP,SOLQ2,XX,YY,SOL)  
         ELSE IF ( NOM2 .EQ. '5NOE' ) THEN
C         ----- QUAD 5NOE ----
             NTRIP1 = 4
             DO 453 J=1,NNO
                SOLQ5(J) = SOLU(NONO(J))
  453        CONTINUE
             NUMER = 0
             CALL RANGQ5(NUMER,COORP,SOLQ5,XX,YY,SOL)
         ELSE
             WRITE (IMPRIM,200) NOM1,NOM2  
             CALL TILT
         END IF
      ELSE IF ( NOM1 .EQ. 'SEGM' ) THEN
C        -------------   SEGMENT :  NOM COMMENCANT PAR SEGM
	 CONTINUE
      ELSE 
         WRITE (IMPRIM,200) NOM1,NOM2  
         CALL TILT
      END IF 
      END
