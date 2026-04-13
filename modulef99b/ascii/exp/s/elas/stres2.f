      SUBROUTINE STRES2(NOEUD,NONEU,NC,NDLI,NDSM,NP,NTYBE,BE,DBE,NDLEL,
     +                  BT,NDLTH,NOPTIO,NTYSIG,SIGMAE,DSIGME,
     +                  SIGMAS,DSIGMS)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                     SOUS-PROGRAMME STRES2
C                     ---------------------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : CALCUL DES CONTRAINTES DANS LA BOUCLE SUR LES ELEMENTS
C  ---
C  LES PARAMETRES:
C  ---------------
C     NOEUD : NOMBRE DE NOEUDS DE L'ELEMENT COURANT
C     NONEU : LISTE DES NOEUDS
C     NC    : NOMBRE DE COMPOSANTES DES CONTRAINTES
C     NDLI  : NOMBRE TOTAL DE DEGRES DE LIBERTE DE L'ELEMENT COURANT
C     NDSM  : NOMBRE DE SECONDS MEMBRES (CAS DE CHARGE)
C     NP    : NOMBRE DE POINTS OU L ON CALCULE LES CONTRAINTES
C     BE,DBE: SECOND MEMBRE EN SIMPLE (DOUBLE) PRECISION ( ELASTIQUE)
C     BT    : SECOND MEMBRE EN SIMPLE          PRECISION ( THERMIQUE)
C     NOPTIO: OPTION DE CALCUL
C     NTYBE : TYPE DU TABLEAU B
C     NTYSIG: TYPE DU TABLEAU DES CONTRAINTES
C     SIGMAE,DSIGME : CONTRAINTES ELEMENTAIRES EN ENTREE
C     SIGMAS,DSIGMS : CONTRAINTES PAR ELEMENT EN SORTIE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR :  MARINA VIDRASCU         ** INRIA **   MARS 1982
C ......................................................................
      DOUBLE PRECISION DBE,DSIGME,DSIGMS
      DIMENSION NONEU(*),BE(NDSM,*),DBE(NDSM,*),NDLEL(*),NDLTH(*),
     +          SIGMAE(*),DSIGME(*),SIGMAS(NDSM,NC,*),DSIGMS(NDSM,NC,*),
     +          BT(NDSM,*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/COMNDL/NDL12(6)
  100 FORMAT(1X,131('%')/,5X,'ERREUR:LE TYPE DE B EST:',I3,' CELUI',
     +      ' DES CONTRAINTES:',I3/1X,131('%'))
C
      IF(NTYBE .NE. NTYSIG) GO TO 10
      IF(NTYSIG .EQ. 5) GO TO 5
C
C     SIMPLE PRECISION
C     ----------------
      CALL TRTATA(NDLEL,NDL12,6)
C ----  ON CHARGE LE POINTEUR ELASTIQUE  ----
      N     = 0
      DO 1 I=1,NOEUD
         I1 = NDL(NONEU(I))+1
         I2 = NDL(NONEU(I)+1)
          DO 1 J=I1,I2
             N = N+1
             DO 1 K=1,NC
             DO 1 KK=1,NP
             DO 1 NDC=1,NDSM
                KNKK = K + NC*(N-1) + NC*NDLI*(KK-1)
                SIGMAS(NDC,K,KK)=SIGMAS(NDC,K,KK)+SIGMAE(KNKK)*BE(NDC,J)
    1 CONTINUE
C
C  --  CONTRAINTES INITIALES  --
C
      IF ( NOPTIO .EQ. 0 ) RETURN
      IF ( NOPTIO .NE. 3  .AND.  NOPTIO .NE. 4 ) GO TO 3
      DO 2 K=1,NC
         DO 2 KK=1,NP
            DO 2 NDC=1,NDSM
C ----  ON SE DEPLACE DANS LE TABLEAU SIGMAE  ----
               IND = KNKK + NDC + NDSM*(K-1) + NDSM*NC*(KK-1)
               SIGMAS(NDC,K,KK)=SIGMAS(NDC,K,KK) + SIGMAE(IND)
    2 CONTINUE
      KNKK = IND
    3 CONTINUE
C
C  -- CONTRAINTES THERMIQUES  --
C
      IF ( NOPTIO .NE.2  .AND. NOPTIO .NE. 3 ) RETURN
      CALL TRTATA(NDLTH,NDL12,6)
C ---- ON CHARGE LE POINTEUR THERMIQUE  ----
      N     = 0
      NDIM  = ( NC + 1 ) / 2
      NDLIT = NDLI / NDIM
      DO 4 I=1,NOEUD
         I1 = NDL(NONEU(I))+1
         I2 = NDL(NONEU(I)+1)
         DO 4 J=I1,I2
            N = N+1
            DO 4 K=1,NC
            DO 4 KK=1,NP
            DO 4 NDC=1,NDSM
               IND = KNKK + K + NC*(N-1) + NC*NDLIT*(KK-1)
C ----  ON SE DEPLACE DANS LE TABLEAU SIGMAE  ----
               SIGMAS(NDC,K,KK)=SIGMAS(NDC,K,KK) + SIGMAE(IND)*BT(NDC,J)
    4 CONTINUE
      RETURN
    5 CONTINUE
C
C     DOUBLE PRECISION
C     ----------------
      CALL TRTATA(NDLEL,NDL12,6)
C ----  ON CHARGE LE POINTEUR ELASTIQUE  ----
      N     = 0
      DO 6 I=1,NOEUD
         I1 = NDL(NONEU(I))+1
         I2 = NDL(NONEU(I)+1)
         DO 6 J=I1,I2
            N = N+1
            DO 6 K=1,NC
            DO 6 KK=1,NP
            DO 6 NDC=1,NDSM
               KNKK = K + NC*(N-1) + NC*NDLI*(KK-1)
               DSIGMS(NDC,K,KK)=DSIGMS(NDC,K,KK)+DSIGME(KNKK)*DBE(NDC,J)
    6 CONTINUE
C
C  --  CONTRAINTES INITIALES  --
C
      IF ( NOPTIO .EQ. 0 ) RETURN
      IF ( NOPTIO .NE. 3  .AND.  NOPTIO .NE. 4 ) GO TO 8
      DO 7 K=1,NC
         DO 7 KK=1,NP
            DO 7 NDC=1,NDSM
               IND = KNKK + NDC + NDSM*(K-1) + NDSM*NC*(KK-1)
C ----  ON SE DEPLACE DANS LE TABLEAU DSIGME  ----
               DSIGMS(NDC,K,KK)=DSIGMS(NDC,K,KK) + DSIGME(IND)
    7 CONTINUE
      KNKK = IND
    8 CONTINUE
C
C  -- CONTRAINTES THERMIQUES  --
C
      IF ( NOPTIO .NE.2  .AND. NOPTIO .NE. 3 ) RETURN
      CALL TRTATA(NDLTH,NDL12,6)
C ---- ON CHARGE LE POINTEUR THERMIQUE  ----
      N     = 0
      NDIM  = ( NC + 1 ) / 2
      NDLIT = NDLI / NDIM
      DO 9 I=1,NOEUD
         I1 = NDL(NONEU(I))+1
         I2 = NDL(NONEU(I)+1)
         DO 9 J=I1,I2
            N = N+1
            DO 9 K=1,NC
            DO 9 KK=1,NP
            DO 9 NDC=1,NDSM
               IND = KNKK + K + NC*(N-1) + NC*NDLIT*(KK-1)
C ----  ON SE DEPLACE DANS LE TABLEAU DSIGME  ----
               DSIGMS(NDC,K,KK)=DSIGMS(NDC,K,KK) + DSIGME(IND)*BT(NDC,J)
    9 CONTINUE
      RETURN
C
   10 WRITE (IMPRIM,100) NTYBE,NTYSIG
      STOP
      END
