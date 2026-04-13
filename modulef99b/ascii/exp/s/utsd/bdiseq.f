      SUBROUTINE  BDISEQ(M,INOUT,NFBDI,NIBDI,NFBSEQ,NIBSEQ)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++*
C  BUT :  TRANSFORMER UN FICHIER S.D. B DIRECT EN SEQUENTIEL OU INVERSE
C  ---
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  LES PARAMETRES :
C  ---------------
C     M           : LE SUPER TABLEAU
C     INOUT       : SENS DE LA TRANSFORMATION  0 SEQUENTIEL --> DIRECT
C                                              1 DIRECT --> SEQUENTIEL
C     NF(NI)BDI   : NUMERO NIVEAU DU FICHIER DIRECT  S.D.(S OU E) B
C     NF(NI)BSEQ  : NUMERO NIVEAU DU FICHIER SEQUENTIEL  S.D.(E OU S) B
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : P.L. GEORGE         ** INRIA **  1982
C ......................................................................
      CHARACTER*4 CHAR4
      DIMENSION M(*),NZB(16)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVA1/NTITRE(20),NDANOL(9),IMPRE,IFIL(3)
      COMMON/ALB/NEB,NB0,IAB0,LB0,  NB1,IAB1,LB1,  NB2,IAB2,LB2,
     +               NB3,IAB3,LB3,  NB4,IAB4,LB4
      EQUIVALENCE (NEB,NZB(1))
  100 FORMAT(1X,78('&')/' MODULE BDISEQ : ',20A4/1X,78('&')/)
  200 FORMAT(5X,' FICHIER D ENTREE  : ',I6,'  DE NIVEAU : ',I6,/,
     +       5X,' FICHIER DE SORTIE : ',I6,'  DE NIVEAU : ',I6)
  300 FORMAT(1X,130('%')/1X,' ERREUR:SP BDISEQ :NBPAGE = ',I6,' DEVRAIT
     +ETRE EGAL A :',I6,'  REVOIR CETTE DONNEE ')
  400 FORMAT(1X,130('%')/1X,' ERREUR:SP BDISEQ :NBBLOC = ',I6,' DEVRAIT
     +ETRE EGAL A 1 CAR NFBSEQ = 0 .',/,'   FAIRE NFBSEQ > 0 ')
  500 FORMAT(1X,78('&')/' FIN DU MODULE BDISEQ '/1X,78('&')/)
C
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,100) NTITRE
      IF ( INOUT .EQ. 0 ) GO TO 6
C  ------------------------------------------------------------------
C  ----             DIRECT  ====> SEQUENTIEL                     ----
C  ------------------------------------------------------------------
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,200) NFBDI,NIBDI,NFBSEQ,NIBSEQ
      CALL SDREST(M,'B   ',NFBDI,NIBDI,NZB,16,NCBE,ICBE)
      IF( NIBSEQ .EQ. NIBDI) GO TO 1
      CALL COPISD(M,'B   ',4,NIBDI,NCBE,ICBE,NIBSEQ,NCBS,ICBS)
      CALL INICSD(M,'B   ',NIBSEQ,NZB,16,NCBS,ICBS)
      GO TO 2
    1 NCBS   = NCBE
      ICBS   = ICBE
    2 CONTINUE
C
      IAB2   = M(ICBE + 8)
      NTYB   = M(IAB2)
      NBREMO = NTYB/5 + 1
      NBLOC  = M(IAB2+5)
      NDSM   = M(IAB2+2)
      M2     = M(IAB2+3)
      NBBLOC = M(IAB2+7)
      NTDL   = M(IAB2+9)
C
      IAB2      = M(ICBS + 8)
      M(IAB2+3) = NTDL
      M(IAB2+5) = 1
C
      LB3    = NBLOC + 1
      IAB3   = M(ICBE + 11)
      NAUX   = ICHAR4('AUX ')
      IAUX   = 0
      CALL ADRESS(1,CHAR4(NAUX),IAUX,LB3,M)
      CALL TRTATA(M(IAB3),M(IAUX),LB3)
C
      IAB3      = M(ICBS + 11)
      LB3       = 2
      M(IAB3+1) = NTDL
      CALL READRE(1,CHAR4(NB3),IAB3,LB3,M,I)
C
      IAB4   = 0
      LB4    = NBLOC * NDSM * M2 * NBREMO
      CALL READRE(NTYB,CHAR4(NB4),IAB4,LB4,M,I)
      NEB0   = M(ICBE)
      DO 4 L=1,NBBLOC
         IA  = IAB4
         DO 3 I=1,NBLOC
            LDECAL = NBREMO * ( M(IAUX+I) - M(IAUX+I-1) ) * NDSM
            READ(-NFBDI,REC=NEB0+I) (M(IA+K-1),K=1,LDECAL)
            IA = IA + LDECAL
    3    CONTINUE
         LB4 = NTDL*NDSM*NBREMO
         CALL READRE(NTYB,CHAR4(NB4),IAB4,LB4,M,I)
         IF (L .EQ. 1) CALL SDSAUV(M,'B   ',NFBSEQ,NIBSEQ,NZB,16,NCBS,
     +                             ICBS,NMEB)
         IF ( NFBSEQ .EQ. 0  .AND.  NBBLOC .NE. 1 ) GO TO 5
         IF ( NFBSEQ .GT. 0 ) WRITE (NFBSEQ) LB4,(M(IAB4+I-1),I=1,LB4)
         NEB0  = NEB0 + NBLOC
    4 CONTINUE
      CALL FERDIR(-NFBDI,M)
      CALL TUER(CHAR4(NAUX),M)
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,500)
      RETURN
    5 WRITE (IMPRIM,400) NBBLOC
      STOP
C  -------------------------------------------------------------------
C  ----            SEQUENTIEL  ====> DIRECT                       ----
C  -------------------------------------------------------------------
    6 CONTINUE
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,200) NFBSEQ,NIBSEQ,NFBDI,NIBDI
      CALL SDREST(M,'B   ',NFBSEQ,NIBSEQ,NZB,16,NCBE,ICBE)
      IAB4E = IAB4
      IF( NIBDI .EQ. NIBSEQ) GO TO 7
      CALL COPISD(M,'B   ',4,NIBSEQ,NCBE,ICBE,NIBDI,NCBS,ICBS)
      CALL INICSD(M,'B   ',NIBDI,NZB,16,NCBS,ICBS)
      GO TO 8
    7 NCBS   = NCBE
      ICBS   = ICBE
    8 CONTINUE
C
      IAB2   = M(ICBE + 8)
      NBBLOC = M(IAB2+7)
      NTYB   = M(IAB2)
      NBREMO = NTYB/5 + 1
      NDSM   = M(IAB2+2)
      M2     = M(IAB2+3)
      NBLOCE = M(IAB2+5)
C
      LB4T   = M2*NDSM*NBLOCE*NBREMO
C
      IAB2       = M(ICBS + 8)
      CALL OUVDIR(-NFBDI,NBPAGE,LPAGE,IPLEC,0,M)
      NBLOC   = ( LB4T + LPAGE -1 )/ LPAGE
C
      NBPA    = 3 + NBBLOC*NBLOC
      IF ( NBPA .GT. NBPAGE ) GO TO 12
      M2NEW      = LPAGE / ( NDSM * NBREMO )
      M(IAB2+3)  = M2NEW
      M(IAB2+5)  = NBLOC
C
      IAB3  = M(ICBE + 11)
      IB3FIN= M(IAB3+ NBLOCE)
      IAB3  = M(ICBS + 11)
      LB3   = NBLOC + 1
      CALL READRE(1,CHAR4(NB3),IAB3,LB3,M,I)
      DO 9 J=1,LB3
         M(IAB3+J-1) = (J-1)*M2NEW
    9 CONTINUE
      M(IAB3+NBLOC) = IB3FIN
       LB4 = MAX(LB4,LPAGE)
C
      CALL SDSAUV(M,'B   ',NFBDI,NIBDI,NZB,16,NCBS,ICBS,NMEB)
      NEB0  = M(ICBE)
      DO 11 L=1,NBBLOC
         IF ( NFBSEQ .GT. 0 ) READ (NFBSEQ) LE,(M(IAB4E+I-1),I=1,LE)
C         DO 10 J=1,NBLOC
C            CALL ECRDIR(-NFBDI,NEB0+J,M(IAB4E+(J-1)*LPAGE))
C   10    CONTINUE
          CALL ESTASF(M,IAB4E,LB4T,-1,-NFBDI,LPAGE,NEB0)
      NEB0 = NEB0 + NBLOC
   11 CONTINUE
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,500)
      RETURN
   12 WRITE (IMPRIM,300) NBPAGE,NBPA
      STOP
      END
