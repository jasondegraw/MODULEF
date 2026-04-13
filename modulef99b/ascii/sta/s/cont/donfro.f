      SUBROUTINE DONFRO (BDC3,NNCV,NBNZA,IDNC,NZNONF,IDNF,RMU,XMU,GINI,
     .                   G,ITRAV)
C
C=======================================================================
C     BUT : PROBLEME DE CONTACT/FROTTEMENT :
C           ACQUISITION DES DONNEES CONCERNANT LES NOEUDS DE FROTTEMENT.
C           CES DONNEES SONT DEFINIES PAR ZONES DE FROTTEMENT, CHACUNE
C           DE CES ZONES ETANT DE CONTACT.
C
C     ARGUMENTS DE SORTIE :
C     ---------------------
C     IDNF (2,NBNF) , TABLEAU ENTIER TEL QUE, POUR LE I-IEME NOEUD DE
C                     FROTTEMENT :
C                     IDNF(1,I) : NUMERO DU NOEUD,
C                     IDNF(2,I) : NUMERO D'ORDRE DE LA ZONE A LAQUELLE
C                                 IL APPARTIENT,
C     NBNZA(2,NBZC) , TABLEAU ENTIER CONTENANT, DANS SA DEUXIEME LIGNE,
C                     POUR CHAQUE ZONE DE FROTTEMENT, LE NOMBRE DE SES
C                     NOEUDS,
C     XMU    (NBZF) , TABLEAU DOUBLE PRECISION DES COEFFICIENTS DE
C                     FROTTEMENT PAR ZONES DE FROTTEMENT.
C     G      (NBNF) , TABLEAU DOUBLE PRECISION DU SEUIL DE GLISSEMENT
C                     INITIAL POUR CHACUN DES NOEUDS DE FROTTEMENT,
C-----------------------------------------------------------------------
C     AUTEUR  J.-C. LATIL  CNRS-LMA, EQUIPE MMN, FEVRIER 1992          :
C-----------------------------------------------------------------------
C
      LOGICAL          ACTGFR,MIXBLR
      INTEGER          CIFR,DEBC,DEBF,DIFF,FINC,FINF,ZONE
      INTEGER          BDC3(3,*),IDNC(2,NBNC),IDNF(2,*),ITRAV(*),
     .                 NBNZA(2,NBZC),NNCV(2,NBNC),NZNONF(*)
      REAL             GINI(*),RMU(NBZF)
      DOUBLE PRECISION G(*),XMU(NBZF)
      COMMON /CTFPAR/  CTFPA1(3),NB,CTFPA2,NBZC,NBZF,NBNC,NBNF,CTFPA3(6)
      COMMON /CTFLOG/  CTFLO1(5),ACTGFR,MIXBLR,CTFLO2(8)
      COMMON /CTFINT/  CTFIN1(6),CIFR,CTFIN2(4)
C
      NBCOEF = NBNF
C
C - - TABLEAUX IDNF ET NBNZA COMPLETE POUR LE FROTTEMENT
C
      FINC = 0
      IF (NBZF.EQ.NBZC)  THEN
         DO 2 ZONE=1,NBZC
         NBNDZ = NBNZA(1,ZONE)
         NBNZA(2,ZONE) = NBNDZ
         DEBC = FINC+1
         FINC = FINC+NBNDZ
         DO 1 I=DEBC,FINC
         IDNF(1,I) = IDNC(1,I)
    1    IDNF(2,I) = IDNC(2,I)
    2    CONTINUE
         NBNF = NBNC
      ELSE
         NBNF   = 0
         DIFF   = NBZC-NBZF
         FINF   = 0
         NOZONE = 0
         DO 6 ZONE=1,NBZC
         DEBC  = FINC
         FINC  = FINC + NBNZA(1,ZONE)
         NBNDZ = NBNZA(1,ZONE)
         NBNZA(2,ZONE) = 0
         NOREF = NNCV(2,DEBC+1)
         INDIC = 0
         DO 3 I=1,DIFF
         IF (NZNONF(I).EQ.NOREF)  THEN
            INDIC = 1
            GOTO 4
         END IF
    3    CONTINUE
    4    IF (INDIC.EQ.0)  THEN
            NOZONE = NOZONE + 1
            DEBF = FINF
            FINF = FINF + NBNDZ
            DO 5 I=1,NBNDZ
            KC            = DEBC + I
            KF            = DEBF + I
            IDNF(1,KF)    = IDNC(1,KC)
    5       IDNF(2,KF)    = NOZONE
            NBNZA(2,ZONE) = NBNZA(1,ZONE)
            NBNF          = NBNF + NBNDZ
         END IF
    6    CONTINUE
      END IF
C
C - - SI CERTAINS NOEUDS DE CONTACT NE SONT PAS DE FROTTEMENT...
C
      IF (MIXBLR)  THEN
         NBNFD  = NBNF
         NBNCSF = 0
         DO 9 I=1,NB
         ND   = BDC3(2,I)
         FINF = 0
         DO 8 ZONE=1,NBZC
         NBNDZ = NBNZA(2,ZONE)
         IF (NBNDZ.GT.0)  THEN
            DEBF = FINF + 1
            FINF = FINF + NBNDZ
            DO 7 J=DEBF,FINF
            IF (IDNF(1,J).EQ.ND)  THEN
               NBNCSF        = NBNCSF + 1
               IDNF(1,J)     = 0
               NBNF          = NBNF - 1
               ITRAV(NBNCSF) = ZONE
               GO TO 9
            END IF
    7       CONTINUE
         END IF
    8    CONTINUE
    9    CONTINUE
C
C - - REORGANISATION DE NBNZA ET IDNF
C
         IF (NBNCSF.GT.0)  THEN
            DO 10 I=1,NBNCSF
            ZONE          = ITRAV(I)
   10       NBNZA(2,ZONE) = NBNZA(2,ZONE) - 1
            FINF          = NBNFD
            DO 12 I=NBNFD,1,-1
            IF (IDNF(1,I).EQ.0)  THEN
               DO 11 K=I+1,FINF
               DO 11 J=1,2
   11          IDNF(J,K-1) = IDNF(J,K)
               FINF = FINF - 1
            END IF
   12       CONTINUE
         END IF
      END IF
C
C - - COEFFICIENTS DE FROTTEMENT PAR ZONES
C
      DO 13 I=1,NBZF
   13 XMU(I) = DBLE (RMU(I))
C
C - - SEUILS DE GLISSEMENT PAR NOEUDS DE FROTTEMENT
C
      CALL VTZERO (2*NBNF,G)
      IF (CIFR.LE.0)  THEN
         ACTGFR = .TRUE.
      ELSE
         IF (NBCOEF.NE.NBNF)  THEN
            WRITE (IINFO ('I'),'(//''  %% ERREUR DONFRO :''/5X,''LES NOM
     .BRES D''''EQUATIONS DE FROTTEMENT DONNE :'',I5/5X,''ET CALCULE PAR
     . DONFRO :'',I5/5X,''NE CORRESPONDENT PAS...'')')
            CALL ARRET (250)
         END IF
         DO 14 I=1,NBNF
   14    G(I) = DBLE (GINI(I))
      END IF
C
      END
