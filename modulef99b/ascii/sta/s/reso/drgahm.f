      SUBROUTINE DRGAHM(M,NIVEAU,NCLRL,NFNDL1,NINDL1,NFHYMA,NIHYMA,
     +                  NFB,NIB,NFBDCL,NIBDCL,NFBS,NIBS)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : DESCENTE ET REMONTEE DE  GAUSS   AVEC A DECOMPOSEE PAR
C  ---   GAUSHM ET RANGEE PAR BLOCS SUR LE FICHIER NFHYMA (CF GAUSHM)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRE  D  ENTREE :
C  --------------------
C   NIVEAU   : =0  REMONTEE SEULE
C   NIVEAU   : =1  DESCENTE SEULE
C   NIVEAU   : =2  DESCENTE + REMONTEE
C   NCLRL    : NOMBRE DE CONDITIONS AUX LIMITES EN RELATION LINEAIRE
C   NF(NI)SD : FICHIER ET NIVEAU DES SD NDL1 HYMA B BDCL BS
C   NFBDCL=0 SI PAS DE C.L. EN RELATION LINEAIRE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : P. VAN INGELANDT   LILLE I   91 92 22
C  ...................................................................
      CHARACTER*4 CHAR4
      DIMENSION M(*),NB(16),NH(13),NC(22)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON/TRAVA1/NX(28),LONREE,IMPRE,IMPLEC,INILEC,FILLER
      COMMON/ALHYMA/NEHYMA,NHYM0,IAHYM0,LHYM0,NHYM1,IAHYM1,LHYM1,
     +                     NHYM2,IAHYM2,LHYM2,NHYM3,IAHYM3,LHYM3
      COMMON/ALNDL1/NENDL1,NNDL1,IANDL1,LNDL1,NNPSEG
      COMMON/ALB/NEB,NB0,IAB0,LB0,NB1,IAB1,LB1,NB2,IAB2,LB2,
     +               NB3,IAB3,LB3,NB4,IAB4,LB4
      COMMON/ALBDCL/NEBDCL,NBDC0,IABDC0,LBDC0,NBDC1,IABDC1,LBDC1,
     +                     NBDC2,IABDC2,LBDC2,NBDC3,IABDC3,LBDC3,
     +                     NBDC4,IABDC4,LBDC4,NBDC5,IABDC5,LBDC5,
     +                     NBDC6,IABDC6,LBDC6
      EQUIVALENCE (NEB,NB(1)),(NEHYMA,NH(1)),(NEBDCL,NC(1))
  100 FORMAT(1X,78('&')/' MODULE DRGAHM : ',20A4/1X,78('&'))
  200 FORMAT(1X,78('&')/' FIN DU MODE DRGAHM  '/1X,78('&'))
  101 FORMAT(/' OPTION DE TRAITEMENT                  (NIVEAU) : ',I6/
     +        ' PRESENCE DE CONDITIONS LIMITES EN R.L. (NCLRL) : ',I6/
     +        ' SDE NDL1                    (NFNDL1 ET NINDL1) : ',2I6/
     +        ' SDE HYMA                    (NFHYMA ET NIHYMA) : ',2I6/
     +        ' SDE B                         (NFB   ET NIB  ) : ',2I6/
     +        ' SDE BDCL                    (NFBDCL ET NIBDCL) : ',2I6/
     +        ' SDS B                       (NFBS   ET NIBS  ) : ',2I6/)
  110 FORMAT(/' %% ERREUR DRGAHM : NFB= ',I5,' NFBS= ',I5,
     +'   SI NFB EST POSITIF OU NUL   NFBS NE PEUT ETRE  NEGATIF '/)
  120 FORMAT(/' %% ERREUR DRGAHM : NFB= ',I5,' NFBS= ',I5,
     +'  CES  VALEURS  DOIVENT ETRE NEGATIVES ENSEMBLE '/)
  130 FORMAT(/' %% ERREUR DRGAHM : LA  S.D. HYMA N EST PAS ISSUE DE ',
     +'GAUSHM'/)
  140 FORMAT(/' %% ERREUR DRGAHM : LA MATRICE DOIT ETRE NON SYMETRIQUE '
     +,' ET NCODST=-1; OR NCODST EGALE ICI:',I6/)
  150 FORMAT(/' %% ERREUR DRGAHM : NFB= ',I5,' NFBS=',I5,
     +' LES PAGES DE CES 2 FICHIERS DOIVENT AVOIR MEME TAILLE=',I8/)
  160 FORMAT(' %% ERREUR DRGAHM : SUPER-TABLEAU  M TROP PETIT '/)
C
C     IMPRESSION DU TITRE
C     -------------------
      IF ( IMPRE .NE. 0 ) WRITE (IMPRIM,100) (NX(I),I=1,20)
      IF ( IMPRE .GT. 2 ) WRITE (IMPRIM,101) NIVEAU,NCLRL,NFNDL1,NINDL1,
     +                    NFHYMA,NIHYMA,NFB,NIB,NFBDCL,NIBDCL,NFBS,NIBS
C
C     ADRESSAGE DE LA S.D. B
C     ----------------------
      CALL  SDREST(M,'B   ',NFB,NIB,NB,16,NCB,ICB)
      NBLOCB  = M(IAB2 + 5)
      IF ( NFB .LT. 0)            THEN
          IF (NFBS .LT. 0) THEN
               IPROTB=0
               CALL  OUVDIR(-NFB,NPAGB,LPAGEB,IPLECB,IPROTB,M)
                          ELSE
               WRITE (IMPRIM,120) NFB,NFBS
               STOP
                          ENDIF
                                  ELSE
          IF (NFBS .LT. 0) THEN
               WRITE (IMPRIM,110) NFB,NFBS
               STOP
                           ENDIF
                                  ENDIF
      NDSM    = M(IAB2 + 2)
C
C     RESTAURATION DE LA S.D. HYMA
C     ----------------------------
      CALL  SDREST(M,'HYMA',NFHYMA,NIHYMA,NH,13,              NCHYMA,
     +      ICHYMA)
      IF ( M(IAHYM0 + 30) .LT. 2 ) THEN
          WRITE (IMPRIM,130)
          STOP
                                   ENDIF
      NHYP    = M(IAHYM2)
      NSMA    = M(IAHYM2 +1)
      LPAGE   = M(IAHYM2 +4)
      NSTT    = M(IAHYM2 + 2)
C      LB      = M(IAHYM2 + 3)     OPTIM
      NOE     = M(IAB2+6)
      NCODST  = M(IAHYM2+7)
      IF ( NCODST .NE. -1 ) THEN
          WRITE (IMPRIM,140) NCODST
          STOP
                            ENDIF
      NP1     = NOE+1
      ND      = M(IAB2 + 8)
      N       = LRNDL1(1,M,ND,NP1,NFNDL1)
      IA1     = 0
      IA3     = 0
      IA4     = 0
      CALL TYPMOT(NSTT,NBREMO)
      LPAGBB  = NSMA * NDSM * NBREMO
      CALL  READRE(NSTT,':A1A',IA1,LPAGE,M,N)
      CALL  READRE(NSTT,':A3A',IA3,LPAGBB,M,N)
      CALL  READRE(NSTT,':A4A',IA4,LPAGBB,M,N)
      NTA     = 3 * LPAGBB
C
C      MISE EN M.C. DE  LA  S.D. BDCL
C      ------------------------------
C      MCBDCL  = 0     OPTIM
      IF ( NCLRL .GT. 0 ) CALL SDREST(M,'BDCL',NFBDCL,NIBDCL,
     +   NC,22,NCBDCL,ICBDCL)
      IF ( NIB .NE. NIBS ) THEN
          CALL  COPISD(M,'B   ',4,NIB,NCB,ICB,NIBS,NCBS,ICBS)
          CALL INICSD(M,'B   ',NIBS,NB,16,NCBS,ICBS)
          NTDL    = NDL(NP1)
          LB4     = NTDL * NDSM * NBREMO
          IF ( NFB .LT. 0 ) LB4   = LPAGEB
          CALL  READRE(M(IAB2),CHAR4(NB4),IAB4,LB4,M,LE)
                           ELSE
C
C       MISE A JOUR DU N D ETAT DE LA S.D. B
C       ------------------------------------
          M(IAB0 + 30)   = M(IAB0 + 30) + 1
          NCBS    = NCB
          ICBS    = ICB
                           ENDIF
      IF ( NFB .GT. 0)  READ(NFB) LE,( M(IAB4 - 1 + I),I = 1,LE )
      NFHYMB  = -NFHYMA
      IF ( NFBS .LT. 0 )     THEN
C
C       NFBS EN ACCES  DIRECT
C       ---------------------
         CALL OUVDIR(-NFBS,NPAGB,LPAGBS,IPLECB,IPROTB,M)
         IF ( LPAGBS .NE. LPAGEB )  THEN
            WRITE (IMPRIM,150) NFB,NFBS,LPAGEB
            STOP
                                    ENDIF
         CALL SDSAUV(M,'B   ',NFBS,NIBS,NB,16,NCBS,ICBS,NMEB)
         IF ( NFBS .NE. NFB ) THEN
C
C           COPIE  DES  NBLOCB  DE  NFB  DANS  NFBS
C           ---------------------------------------
            DO  77  I=1,NBLOCB
              CALL LECDIR(-NFB,NEB + I,M(IAB4))
              CALL  ECRDIR(-NFBS,NEB+I,M(IAB4))
   77       CONTINUE
                              ENDIF
C
C       INITIALISATION   DE  LA  MEMEOIRE  PAGINEE
C       ------------------------------------------
        NBMAPA  = NBLOCB
        NUMPAG  = 2
        NTYB    = M(IAB2)
        CALL INITMP(M,NUMPAG,NBMAPA,LPAGEB,NTYB,CHAR4(NB4),IAB4,IMPRE,
     +       N,IANPAG)
        IF ( N .GE. 2  .OR. ( N .EQ. 1  .AND. NBLOCB .EQ. 1) ) GOTO  71
           WRITE (IMPRIM,160)
           STOP
   71   IAN     = IANPAG + NBMAPA
        IAN1    = IAN  + NBMAPA
C        NTA     = (N-1) * LPAGEB + 3 * NBMAPA + NTA   OPTIM
        IF ( NSTT .NE. 5 ) THEN
C
C          TRAITEMENT SIMPLE PRECISION
C          ---------------------------
           CALL DRGMSR(M,M,N,M(IAN),M(IAN1),LPAGEB,NFBS,NEB,NBLOCB,
     +       M(IAB3),NDSM,M(IAHYM3),M(IA1),M(IA3),M(IA4),NSMA,NHYP,
     +       NFHYMB,LPAGE,NCLRL,NFBDCL,NIVEAU)
                           ELSE
C
C          TRAITEMENT DOUBLE PRECISION
C          ---------------------------
           CALL DRGMSD(M,M,N,M(IAN),M(IAN1),LPAGEB,NFBS,NEB,NBLOCB,
     +       M(IAB3),NDSM,M(IAHYM3),M(IA1),M(IA3),M(IA4),NSMA,NHYP,
     +       NFHYMB,LPAGE,NCLRL,NFBDCL,NIVEAU)
                           ENDIF
         NEB     = NEB + NBLOCB
C         NMEB     = NMEB + NBLOCB * LPAGEB    OPTIM
C
C        DESTRUCTION DE LA MEMOIRE PAGINEE
C        ---------------------------------
         N=N-1
         DO 80 I =1,N
           CALL TUER(CHAR4(M(IANPAG + I)),M)
   80    CONTINUE
         I       = INCANO(':MAZ',NUMPAG,3)
         CALL TUER(CHAR4(I),M)
                              ELSE
C
C       NFB EN ACCES SEQUENTIEL
C       -----------------------
C         TRAITEMENT SIMPLE PRECISION
C         ---------------------------
         IF ( NSTT .NE. 5 ) THEN
            CALL DRHMGR(M(IAHYM3),M(IA1),M(IA3),M(IA4),M(IAB4)
     +         ,NSMA,NHYP,NDSM,NFHYMB,NCLRL,NFBDCL,M,M,LPAGE,LB4,NIVEAU)
                            ELSE
C
C         TRAITEMENT DOUBLE PRECISION
C         ---------------------------
            CALL DRHMGD(M(IAHYM3),M(IA1),M(IA3),M(IA4),M(IAB4)
     +         ,NSMA,NHYP,NDSM,NFHYMB,NCLRL,NFBDCL,M,M,LPAGE,LB4,NIVEAU)
                           ENDIF
C
C       TRANSFERT  DE  LA  S.D.B
C       ------------------------
       CALL SDSAUV(M,'B   ',NFBS,NIBS,NB,16,NCBS,ICBS,NMEB)
       IF ( NFBS .GT. 0 ) THEN
           LE     = M(IAB2 + 2) * M(IAB2 + 3) * NBREMO
           WRITE(NFBS) LE,(M(IAB4 - 1 + I),I =1,LE)
C           NMEB   = NMEB + LE + 1    OPTIM
           NEB    = NEB + 1
                          ENDIF
                                 ENDIF
C
      IF ( IMPRE .NE. 0 ) WRITE(IMPRIM,200)
      END
