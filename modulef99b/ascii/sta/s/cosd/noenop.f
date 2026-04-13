      SUBROUTINE NOENOP(M,XM,NFNOPO,NINOPO,COOR4)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CONSTRUIRE LE TABLEAU DES COORDONNEES DES NOEUDS EN DIMENSION
C         3  A PARTIR DE LA S.D NOPO
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  LES PARAMETRES:
C  --------------
C     EN  ENTREE :
C     ------------
C    M             : SUPER TABLEAU DE TRAVAIL
C    NFNOPO,NINOPO : NUMERO DE SUPPORT ET DE NIVEAU DE LA S.D.E NOPO
C     EN SORTIE
C     ---------
C    COOR4        : TABLEAU DES COORDONNEES DES NOEUDS
C    NOEUDS        : NOMBRE DE NOEUDS
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : B. MULLER
C  ...................................................................
      CHARACTER*4 CHAR4
      DIMENSION  M(*),XM(*),COOR4(*),NZNOPO(19),NOPOI(100),NONO(100),
     +           NBTAB(3,7),COORP(200)
  100 FORMAT(' %% ERREUR NOENOP :LA VERIFICATION QUE LES POINTS ',
     +         'SONT DES NOEUDS EST INCONSISTANTE'/' NOMBRE DE POINTS '
     +          ,I6,' NOMBRE DE NOEUDS ',I6,' NOMBRE DE NOEUDS HORS ',
     +          ' EXTREMITES ',I6)
  200 FORMAT(' %% ERROR NOENOP : NUMBER OF POINTS ',I6,'NUMBER OF NODES'
     +          ,I6,' NUMBER OF NODES DIFFERENTS OF POINTS ',I6/
     +          ' THIS THREE NUMBRE ARE INCONSISTANT !')
 1001 FORMAT(/1X,78('&')/' MODULE NOENOP : ',/1X,78('&')/)
 1003 FORMAT(/1X,78('&')/' FIN DU MODULE NOENOP '/1X,78('&')/)
C
C  ADRESSER LA S.D NOPO
C  --------------------
      CALL SDREST(M,'NOPO',NFNOPO,NINOPO,NZNOPO,19,
     +            NCNOPO,IACMAI)
C
      IMPRIM = IINFO('I')
      IMPRE = IINFO('BAVARD')
      ILANG = IINFO('LANGUE')
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,1001)
C
      IANOP2 = NZNOPO(9)
      IANOP4 = NZNOPO(15)
      IANOP5 = NZNOPO(18)
      NDIM   = M(IANOP2)
      NE     = M(IANOP2+4)
      NP     = M(IANOP2+21)
      NCOPNP = M(IANOP2+3)
      IF(NCOPNP.EQ.1) THEN
C
C      NOEUD ET POINT COINCIDE : AFFECTATION SIMPLE
C
        DO 9 I = 1 , NP
          COOR4(I) = XM(IANOP4 + I - 1)
    9   CONTINUE
        RETURN
      ENDIF
C     NOMBRE DE POINTS D'UNE ARETE
C     ---------------------------
C
      NN1   = M(IANOP2 + 15)
      ISET  = M(IANOP2 + 16)
      ISEQ  = M(IANOP2 + 17)
      ISETE = M(IANOP2 + 18)
      ISEPE = M(IANOP2 + 19)
      ISEHE = M(IANOP2 + 20)
      IA = IANOP5
C     BOUCLE SUR LES ELEMENTS
C     -----------------------
      DO 10  I=1,NE
        DO 11 KK = 1 , 3
           DO 11 KK1 = 1,7
             NBTAB(KK,KK1) = 0
   11   CONTINUE
        CALL  CLNO5C(NDIM,NCOPNP,M,IA,NCGE,NDSDE,NNO,NONO,
     +                  NPO,NOPOI,XM(IANOP4),COORP)
C
C       ON CHERCHE SI LES POINTS SONT DES NOEUDS
        NBARE = NBAREG(NCGE)
        CALL TYPFAC(NCGE,NFTRI,NFQUA)
        IF (NCGE .EQ. 5) THEN
           NFINT = ISETE
        ELSE IF (NCGE .EQ. 6) THEN
           NFINT = ISEPE
        ELSE IF (NCGE .EQ. 7) THEN
           NFINT = ISEHE
        ELSE
           NFINT = 0
        ENDIF
        NOEUD = NN1*NBARE+ ISET*NFTRI + ISEQ*NFQUA +NFINT
        IF (NOEUD .EQ.NNO) THEN
          NSAMSO = 1
        ELSE IF ((NNO - NOEUD) .EQ. NPO) THEN
           NSAMSO = 0
        ELSE
           IF (ILANG .EQ. 0) THEN
             WRITE(IMPRIM,100)  NNO,NPO,NOEUD
           ELSE
             WRITE(IMPRIM,200) NNO,NPO,NOEUD
           ENDIF
           CALL ARRET(100)
        ENDIF
        CALL NOEFAC(NCGE,NN1,ISET,ISEQ,ISETE,ISEPE,ISEHE,NBTAB,
     +              NSAMSO)
        CALL CORNO1(NDIM,NN1,ISET,ISEQ,NBTAB,NCGE,NNO,
     +        NONO,NPO,NOPOI,XM(IANOP4),COOR4,NSAMSO)
   10 CONTINUE
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,1003)
      END
