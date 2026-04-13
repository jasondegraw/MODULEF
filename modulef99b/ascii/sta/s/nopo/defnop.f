      SUBROUTINE DEFNOP(M,XM,DM,NFNOPE,NINOPE,NFB,NIB,RAPORT,NCAS,
     +                  NFNOPS,NINOPS,NFNDL1,NINDL1)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT   : DEFORMER LA S.D. NOPO EN Y AJOUTANT LES DEPLACEMENTS
C  ---     INTERPOLATION DE LAGRANGE ( ND = CONSTANT )
C          SEULS LES SOMMETS SONT TRAITES
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D ENTREE :
C  -------------------
C  M,XM,DM   : LE SUPER TABLEAU
C  NF(NI)NOPE: LA S.D. E. NOPO
C  NF(NI)B   : LES DEPLACEMENTS
C  NF(NI)NDL1: LA S.D. E. NDL1
C  RAPORT    : COEFFICIENT DE MULTIPLICATION DES DEPLACEMENTS
C  NCAS      : NUMERO DU CAS DE CHARGE ( ENTRE 1 ET NDSM )
C  NF(NI)NOPS: LA S.D. NOPO DEFORMEE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   MODULEF INRIA
C  ...................................................................
      DOUBLE PRECISION DM(*)
      REAL    XM(*)
      INTEGER M(*),NZNOPO(19),NZB(16)
      COMMON/TRAVA1/NTITRE(20),IFIL1(9),IMPRE,IFIL(3)
      COMMON/ALNOPO/NENOPO,NNOP0,IANOP0,LNOP0,NNOP1,IANOP1,LNOP1,
     +                     NNOP2,IANOP2,LNOP2,NNOP3,IANOP3,LNOP3,
     +                     NNOP4,IANOP4,LNOP4,NNOP5,IANOP5,LNOP5
      COMMON/ALB/NEB,NB0,IAB0,LB0,NB1,IAB1,LB1,NB2,IAB2,LB2,
     +               NB3,IAB3,LB3,NB4,IAB4,LB4
      COMMON/ALNDL1/NENDL1,NNDL1,IANDL1,LNDL1,NNPSEG
      EQUIVALENCE (NZB(1),NEB),(NZNOPO(1),NENOPO)
  100 FORMAT(1X,78('&')/' MODULE DEFNOP : ',20A4/1X,78('&'))
  110 FORMAT(1X,78('&')/' FIN DU MODULE DEFNOP '/1X,78('&'))
  120 FORMAT(' %% ERREUR DEFNOP : B ET NOPO SONT INCOMPATIBLES ')
  130 FORMAT(' %% ERREUR DEFNOP (ND=0) : NDIM > NB. D.L. DU NOEUD ',I5)
C
      IMPRIM = IINFO('IMPRIMANTE')
      IF ( IMPRE .GT. 0 ) WRITE (IMPRIM,100) NTITRE
      CALL SDREST(M,'NOPO',NFNOPE,NINOPE,NZNOPO,19,NCNOPE,ICNOPE)
      CALL SDREST(M,'B   ',NFB,NIB,NZB,16,NCB,ICB)
C
C   ------   PREPARATION EN VUE DE LA SAUVEGARDE   ------
      IF ( NINOPS .NE. NINOPE ) THEN
       CALL COPISD(M,'NOPO',6,NINOPE,NCNOPE,ICNOPE,NINOPS,NCNOPS,ICNOPS)
       CALL INICSD(M,'NOPO',NINOPS,NZNOPO,19,NCNOPS,ICNOPS)
      ELSE
       NCNOPS = NCNOPE
       ICNOPS = ICNOPE
      END IF
C
      NTYB   = M(IAB2)
      NDSM   = M(IAB2+2)
      NOEB   = M(IAB2+6)
      ND     = M(IAB2+8)
      NDIM   = M(IANOP2)
      NOE    = M(IANOP2+14)
C   ------   ADRESSAGE DE NDL1   ------
      NTDL = LRNDL1(NOE+1,M,ND,NOE+1,NFNDL1)
C
      IF ( NOEB .NE. NOE ) THEN
         WRITE (IMPRIM,120)
         STOP
      END IF
C
      IF(NFB .GT. 0) READ (NFB) LB4,(M(IAB4+J-1),J=1,LB4)
      IF(NTYB .EQ. 2) THEN
       IB4 = IAB4
      ELSE
       IB4 = (IAB4+1) / 2
      END IF
C
      NCOPNP = M(IANOP2+3)
      IF ( NCOPNP .NE. 0 ) THEN
C   ------------------------------------------------------------------
C   POINTS ET NOEUDS COINCIDENT .
C   MODIF. DE NOP4 ON TRAITE LES NDIM PREMIERS DL PARMI LES ND PRESENT
C   ------------------------------------------------------------------
         DO 2 J=1,NOE
           IN = IANOP4 + NDIM * ( J - 1)
           JTEST = NDL(J+1) - NDL(J)
           IF ( NDIM .GT. JTEST) THEN
             WRITE (IMPRIM,130) J
             STOP
           END IF
           IB = IB4 + NDL(J)*NDSM + NCAS - 1
           DO 1 K=1,NDIM
             IF(NTYB .EQ. 2) THEN
               XM(IN+K-1) = XM(IN+K-1)+RAPORT*XM(IB+NDSM*(K-1))
             ELSE
               XM(IN+K-1) = XM(IN+K-1)+RAPORT*REAL(DM(IB+NDSM*(K-1)))
             END IF
    1      CONTINUE
    2    CONTINUE
      ELSE
C  ----------------------------------
C  POINTS ET NOEUDS NE COINCIDENT PAS
C  ----------------------------------
         NE = M(IANOP2 + 4)
         NP = M(IANOP2 + 21)
C        ---   TABLEAUX PARAMETRES DE CLNOPO   ---
         LONG = NDIM * 20
         CALL READRE(2,'XCOO',IACOOR,LONG,M,NRET)
         CALL READRE(1,'POIN',IAPOIN,LONG,M,NRET)
         CALL READRE(1,'NOEU',IANOEU,LONG,M,NRET)
         CALL READRE(1,'FAIT',IAFAIT,NP,M,NRET)
         CALL READRE(1,'NREF',IAREF,26,M,NRET)
C
         DO 6 J=1,NP
            M(IAFAIT+J-1) = 0
    6    CONTINUE
         IA  = IANOP5
         DO 10 I=1,NE
            CALL CLNOPO(M,M,IANOP2,IANOP4,IA,NCGE,NDSDE,NNO,M(IANOEU),
     +                  NPO,M(IAPOIN),XM(IACOOR),M(IAREF))
            DO 9 J=1,NPO
               NUPOIN = M(IAPOIN+J-1)
               IF ( M(IAFAIT+NUPOIN-1) .EQ. 1) GO TO 9
               IN = IANOP4 + NDIM * ( NUPOIN - 1)
               NUNOEU  = M(IANOEU+J-1)
               JTEST = NDL(NUNOEU+1) - NDL(NUNOEU)
               IF ( NDIM .GT. JTEST) THEN
                 WRITE (IMPRIM,130) NUNOEU
                 STOP
               END IF
               IB = IB4 + NDL(NUNOEU)*NDSM + NCAS - 1
               DO 7 K=1,NDIM
                 IF(NTYB .EQ. 2) THEN
                   XM(IN+K-1)=XM(IN+K-1)+RAPORT*XM(IB+NDSM*(K-1))
                 ELSE
                   XM(IN+K-1)=XM(IN+K-1)+RAPORT*REAL(DM(IB+NDSM*(K-1)))
                 END IF
    7          CONTINUE
               M(IAFAIT+NUPOIN-1) = 1
    9       CONTINUE
   10    CONTINUE
         CALL TUER('COOR',M)
         CALL TUER('NOEU',M)
         CALL TUER('POIN',M)
         CALL TUER('FAIT',M)
         CALL TUER('NREF',M)
      END IF
C  ------   SAUVEGARDE SUR FICHIER   ------
      CALL SDSAUV(M,'NOPO',NFNOPS,NINOPS,NZNOPO,19,NCNOPS,ICNOPS,NMOB)
      IF ( IMPRE .GT. 0 ) WRITE (IMPRIM,110)
      END
