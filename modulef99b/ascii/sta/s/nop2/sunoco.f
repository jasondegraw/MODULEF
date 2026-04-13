C/MEMBR ADD NAME=SUNOCO,SSI=0
      SUBROUTINE SUNOCO(M,XM,NFNOPE,NINOPE,NFNOPS,NINOPS)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : SUPPRESSION DES QUADRANGLES NON CONVEXES D'UN MAILLAGE. 
C  ---   
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IN :
C  --
C  M,XM       : LE SUPER TABLEAU
C  NF(NI)NOPE : FICHIER ET NIVEAU DE LA S.D.E. NOPO
C  NF(NI)NOPS : FICHIER ET NIVEAU DE LA S.D.S. NOPO
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : JF. BOUGEL  - 1993
C  ....................................................................
      CHARACTER*4 CHAR4
      DIMENSION M(*),XM(*),NZNOPO(19),NONO(20),NOPOI(4),NREF(8),COOR(8)
      DIMENSION AUX(12)
      INTEGER G(4)
      COMMON/TRAVA1/NTITRE(20),IFIL1(9),IMPRE,IFIL(3)
      COMMON/UNITES/LEC,IMP,UUUU(30)
      COMMON/ALNOPO/NENOPO,NNOP0,IANOP0,LNOP0,NNOP1,IANOP1,LNOP1,
     +                     NNOP2,IANOP2,LNOP2,NNOP3,IANOP3,LNOP3,
     +                     NNOP4,IANOP4,LNOP4,NNOP5,IANOP5,LNOP5
      EQUIVALENCE (NZNOPO(1),NENOPO)
 1000 FORMAT (1X,78('&'),/,' MODULE SUNOCO : ',20A4,/,1X,78('&'))
 1001 FORMAT (1X,78('&'),/,' FIN DU MODULE SUNOCO : ',20A4,/,
     +        1X,78('&'))
 1003 FORMAT(' %% ERREUR SUNOCO : POINTS ET NOEUDS NE COINCIDENT PAS.')
 1004 FORMAT(' %% ERREUR SUNOCO : M TROP PETIT ')
 1005 FORMAT(' ** WARNING SUNOCO : NDIM = 3 ')
 1006 FORMAT(' %% ERREUR SUNOCO : NBEGM ET LNOP3 NE COINCIDENT PAS.')
 1007 FORMAT(' %% ERREUR SUNOCO : NEGM > NBEGM : NEGM = ',I6,
     +       ' NBEGM = ',I6)
 1008 FORMAT(' %% ERREUR SUNOCO : L''ELEMENT ',I6,' N''EST NI UN ',
     +       'TRIANGLE, NI UN QUADRANGLE')
 1010 FORMAT(' S.P. SUNOCO : NDIM   : ',I6,' NCOPNP : ',I6,' NE     ',
     +       I6,/,15X,' NTRI   : ',I6,' NQUA   : ',I6,' NP     : ',I6,
     +       ' NBEGM  : ',I6)
      IF (IMPRE .NE. 0) WRITE(IMP,1000) NTITRE
C
C    RESTITUTION DE LA S.D. NOPO D'ENTREE
C    ------------------------------------
      IF ( NINOPE .NE. NINOPS ) CALL TUERSD(M,'NOPO',NINOPS,1)
      CALL SDREST(M,'NOPO',NFNOPE,NINOPE,NZNOPO,19,NCNOPO,ICNOPO)
      NDIM   = M(IANOP2  )
      NCOPNP = M(IANOP2+3)
      NE     = M(IANOP2+4)
      NTRI   = M(IANOP2+7)
      NQUA   = M(IANOP2+8)
      NP     = M(IANOP2+21)
      NBEGM  = M(IANOP2+24)
      IF (IMPRE .LT. 0) THEN
         WRITE(IMP,1010) NDIM,NCOPNP,NE,NTRI,NQUA,NP,NBEGM
      END IF
C
C    TESTS
C    -----
      IF (NDIM .NE. 2) THEN
         WRITE(IMP,1005)
      END IF
      IF (NCOPNP .NE. 1) THEN
         WRITE(IMP,1003)
         STOP
      END IF
      IF (NBEGM .NE. LNOP3) THEN
         WRITE(IMP,1006)
         STOP
      END IF
C
C    ADRESSAGE DES NOUVEAUX TABLEAUX
C    -------------------------------
C                                    TABLEAU NOP3 ---------
      IANO33 = 0
      IF (NBEGM .NE. 0) THEN
         NNO33  = ICHAR4('N3SS')
         CALL READRE(1,CHAR4(NNO33),IANO33,LNOP3,M,III)
      END IF
C                                    TABLEAU NOP4 ---------
      IANO44 = 0
      NNO44  = ICHAR4('N4SS')
      LNO44 = LNOP4

      CALL READRE(2,CHAR4(NNO44),IANO44,LNO44,M,III)
      CALL TRTATA(M(IANOP4),M(IANO44),LNOP4)
C                                    TABLEAU NOP5 ---------
      IANO55 = 0
      NNO55  = ICHAR4('N5SS')
      CALL MAXTAM(M,IA,LNO55)
      IF (LNO55 .LT. LNOP5) THEN
         WRITE (IMP,1004)
         STOP
      END IF
      CALL READRE(1,CHAR4(NNO55),IANO55,LNO55,M,III)
      INOP5Q = IANOP5
      INOP5T = IANO55
      NEGM   = 0
      IANUM  = IANO44 + LNOP4
      NEF    = 0

      NQ2T = 0

      DO 30 I=1,NE
         IF (INOP5T-IANO55+20 .GT. LNO55) THEN
            WRITE(IMP,1004)
            STOP
         END IF
C
C    MISE A JOUR DU TABLEAU NOP3
C    ---------------------------
         IF (NBEGM .NE. 0) THEN
            IF (M(IANOP3 + NEGM) .EQ. INOP5Q-IANOP5+1) THEN
               M(IANO33 + NEGM) = INOP5T - IANO55 + 1
               NEGM = NEGM + 1
               IF (NEGM .GT. NBEGM) THEN
                  WRITE(IMP,1007) NEGM,NBEGM
                  STOP
               END IF
            END IF
         END IF
         NCGE = M(INOP5Q)
         IF (NCGE .EQ. 4) GO TO 6
C
C    L'ELEMENT EST UN TRIANGLE
C    -------------------------
         IF (NCGE .NE .3) THEN
            WRITE(IMP,1008) I
            STOP
         END IF
         INOP5O = INOP5Q
         NMAE = M(INOP5O + 1)
         IF (NMAE .NE. 0) NEF = NEF + 1

         CALL CLNOPO(M,M,IANOP2,IANOP4,INOP5Q,NCGE,NDSDE,NNO,NONO,
     +               NPO,NOPOI,COOR,NREF)

CC         CALL CLNOPO(M,M,INOP5Q,NCGE,NDSDE,NNO,NONO,NPO,NOPOI,COOR,
CC    +                NREF)
         LONG = INOP5Q - INOP5O
         CALL TRTATA(M(INOP5O),M(INOP5T),LONG)
         INOP5T = INOP5T + LONG
         GO TO 30
    6    CONTINUE
C
C    L'ELEMENT EST UN QUADRANGLE
C    ---------------------------

         INOP5O = INOP5Q
         CALL CLNOPO(M,M,IANOP2,IANOP4,INOP5Q,NCGE,NDSDE,NNO,NONO,
     +               NPO,NOPOI,COOR,NREF)
         DO 5 II = 1,4
            G(II) = II
 5       CONTINUE
         CALL MESELQ(COOR,G,1,QUAL,SURFAC,IRET)
         IF (IRET .EQ. 0) THEN
            NMAE = M(INOP5O + 1)
            IF (NMAE .NE. 0) NEF = NEF + 1
            LONG = INOP5Q - INOP5O
            CALL TRTATA(M(INOP5O),M(INOP5T),LONG)
            INOP5T = INOP5T + LONG
            GOTO 30
         ENDIF

         INOP5Q = INOP5O

         CALL SUNOC1(M,AUX,NDIM,INOP5Q,INOP5T,NEF1,IANOP2,IANOP4)

         NQ2T = NQ2T + 1

         NEF = NEF + NEF1
   30 CONTINUE
      LNO55 = INOP5T - IANO55
      CALL READRE(1,CHAR4(NNO55),IANO55,LNO55,M,III)
C
C    LA SD DE SORTIE
C    ---------------
      CALL COPISD(M,'NOPO',3,NINOPE,NCNO1,ICNO1,NINOPS,NCNO2,ICNO2)
      CALL INICSD(M,'NOPO',NINOPS,NZNOPO,19,NCNO2,ICNO2)
C
C    MISE A JOUR DE NOP2, NOP3, NOP4 ET NOP5
C    ---------------------------------------
      IF (NBEGM .NE. 0)
     +   CALL RENOMM(CHAR4(NNO33),CHAR4(NNOP3),IANO33,LNOP3,M)
      CALL RENOMM(CHAR4(NNO44),CHAR4(NNOP4),IANO44,LNO44,M)
      CALL RENOMM(CHAR4(NNO55),CHAR4(NNOP5),IANO55,LNO55,M)
      IANOP3         = IANO33
      IANOP4         = IANO44
      LNOP4          = LNO44
      IANOP5         = IANO55
      LNOP5          = LNO55
      NE             = NTRI + NQUA + NQ2T
      M(IANOP2 + 4 ) = NE
      M(IANOP2 + 7 ) = NTRI + 2 * NQ2T
      M(IANOP2 + 8 ) = NQUA - NQ2T
      M(IANOP2 + 13) = NEF
      M(IANOP2 + 14) = NP
      M(IANOP2 + 21) = NP
      M(IANOP2 + 23) = LPGDN(M(IANOP5),NE,NCOPNP)
      M(IANOP2 + 25) = LNOP5
C
C    SAUVEGARDE DE LA S.D.S. NOPO
C    ----------------------------
      CALL SDSAUV(M,'NOPO',NFNOPS,NINOPS,NZNOPO,19,NCNO2,ICNO2,
     +                       NMENOP)
      IF (IMPRE .GT. 0) WRITE(IMP,1001) NTITRE
      END

