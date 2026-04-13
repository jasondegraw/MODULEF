      SUBROUTINE SDOVDW(M)
C     .................................................................
C     RESOLUTION D'UN PROBLEME ELLIPTIQUE PAR DECOMPOSITION DE DOMAINES
C         ----  ETAPE DE RESOLUTION -----
C     BUT : CALCUL DE LA SOLUTION
C     ---   VERSION DOUBLE PRECISION
C -----------------------------------------------------------------
C     ENTREES : LES S.D AMAT DE NOM NOM.AMAT.0001 NOM.AMAT.0002 .....
C     -------   LES S.D. MUA,B  OM CONSTRUIT COMME POUR AMAT
C               LE FICHIER AUXILIAIRE NOM.SAUV
C     SORTIES : LES S.D BS NOM CONSTRUIT COMME POUR AMAT
C     -------
C     DONNEES : NOM GENERIQUE DES FICHIERS     -- NOM
C     -------
C -----------------------------------------------------------------
C PROGRAMMEUR : MARINA VIDRASCU INRIA 1989
C .....................................................................
      PARAMETER (NBRESD = 222,EPS =1.E-06,NITMAX=500,NBORT=500)
      CHARACTER*80 NOMFIC,NONOPO,NOMUA,NOAMAT,NOB,NOBS,NOMSD*4,NOMTAB*4
      CHARACTER NOMG*72,NOMFSD*80,NUMALP*1
      DOUBLE PRECISION DSUM,DDOT,RON,D,DM1,DN,RESIDU,UN,ZERO,RO,D0,RN
     &                 ,diag,e,w1,w2,alpha,beta,EIGMIN,EIGMAX,CNDMIA
      DIMENSION NFMUA(NBRESD),NFB(NBRESD), NFAMAT(NBRESD),NFBS(NBRESD),
     &          ICMUA(NBRESD),ICB(NBRESD),ICAMAT(NBRESD),DN(NBRESD),
     &          RON(NBRESD),RN(500),
     &          diag(nitmax),e(nitmax),w1(nitmax),w2(nitmax)
      DIMENSION NZB(16),NZMUA(19),NZAMAT(22),ind(nitmax)
      DIMENSION ISAUV(3,4)
      DIMENSION M(*)
C
cg
      double precision t1,t2,t3,t4,t33,dinfo
cg
  140 FORMAT(' -- NOM DU FICHIER CONTENANT LES DONNEES  ? ')
  150 FORMAT(' -- ERREUR SDOMAIN : LE SYSTEME NE CONVERGE PAS APRES ',
     &        I4,' ITERATIONS')
C
C
cg
      print *, 'debut de sdovrw'
      t1 = dinfo('CPU')
cg
      IMPRIM = IINFO('I')
      IMPRE  = IINFO('BAVARD')
  20  WRITE (IMPRIM,140)
C
C     LECTURE SUR NFDATA DES DONNEES
C     --------------------------
      CALL LIBCAR(NOMFIC)
      CALL TRUNIT (NFDATA)
      CALL OUVRIR(NFDATA,NOMFIC,'OLD',0,IOSTAT)
      IF (IOSTAT.NE.0) GOTO 20
      REWIND NFDATA
      CALL LECTEU(NFDATA)
      CALL LIBCAR(NOMG)
      UN   = 1.
      ZERO = 0.
C
C *********   ASSIGNER LES FICHIERS,RESTAURER LES SD  ***********
C
      NOMSD  = 'SAUV'
      NOMFIC = NOMFSD(NOMG,NOMSD)
      CALL TRUNIT (NFSAUV)
      CALL OUVRIS(NFSAUV,NOMFIC,'OLD,UNFORMATTED',0)
C
C ***  RESTAURATION DE LA SD DESCRIPTIVE DU SOUS-DOMAINE
C
      IELECT = 1
      CALL LECFIC(M,NFSAUV, ISAUV,IELECT)
      IAGEN  = ISAUV(2,1)
      IANFRO = ISAUV(2,2)
      IAFRON = ISAUV(2,3)
      IACOEF = ISAUV(2,4)
      NTY    = M(IAGEN+3)
      NDSD   = M(IAGEN)
C      NDIM   = M(IAGEN+4)
C      ND     = M(IAGEN+5)
      CALL TYPMOT(NTY,NBREMO)
      CALL READRE(1,':ADR',IAADR,NDSD+1,M,N)
      M(IAADR) = 0
C
      NOMSD  = 'MUA '
      NOMUA = NOMFSD(NOMG,NOMSD)
      JJMUA = INDEX(NOMUA,' ')
C
      NOMSD  = 'AMAT'
      NOAMAT = NOMFSD(NOMG,NOMSD)
      JJAMAT = INDEX(NOAMAT,' ')
C
      NOMSD  = 'B   '
      NOB = NOMFSD(NOMG,NOMSD)
      JJB = INDEX(NOB,' ')
C
      NOMSD  = 'BS  '
      NOBS = NOMFSD(NOMG,NOMSD)
      JJBS = INDEX(NOBS,' ')
C
      DO 11 NDS = 1,NDSD
C
         WRITE(NOMUA(JJMUA:JJMUA+4),'(A,I4.4)') '.',NDS
         CALL TRUNIT (NFMUA(NDS) )
         CALL OUVRIS(NFMUA (NDS),NOMUA,'UNFORMATTED',0)
         CALL SDREST(M,'MUA ',NFMUA(NDS),NDS,NZMUA, 19,N1,ICMUA(NDS))
         IAMUA5 = M(ICMUA(NDS)+17)
         IF (NFMUA(NDS).GT.0) READ(NFMUA(NDS)) LE,(M(IAMUA5+I-1),I=1,LE)
         close(nfmua(nds))
         NTDLI        = M(M(ICMUA(NDS)+8)+10)
         M(IAADR+NDS) = M(IAADR+NDS-1)+NTDLI
C
         WRITE(NOAMAT(JJAMAT:JJAMAT+4),'(A,I4.4)') '.',NDS
         CALL TRUNIT (NFAMAT(NDS))
         CALL OUVRIS(NFAMAT(NDS),NOAMAT,'UNFORMATTED',0)
         CALL SDREST(M,'AMAT',NFAMAT(NDS),NDS,NZAMAT,22,N1,ICAMAT(NDS))
         IAAMA6 = M(ICAMAT(NDS)+20)
         IF (NFAMAT(NDS).GT.0) READ(NFAMAT(NDS)) LE,(M(IAAMA6+I-1),
     &                          I=1,LE)
C
         close(nfamat(nds))
         WRITE(NOB(JJB:JJB+4),'(A,I4.4)') '.',NDS
         CALL TRUNIT (NFB(NDS))
         CALL OUVRIS(NFB(NDS),NOB,'UNFORMATTED',0)
         CALL SDREST(M,'B   ',NFB(NDS),NDS,NZB,16,N1,ICB(NDS))
         IAB4 = M(ICB(NDS)+14)
         IF(NFB(NDS) .GT. 0) READ(NFB(NDS)) LE,(M(IAB4+I-1),I=1,LE)
         close(nfb(nds))
C
  11  CONTINUE
C ***** LES TABLEAUX DE TRAVAIL ******
C
C     TABLEAUX LOCAUX PAR SOUS-DOMAINE
C     --------------------------------
      NDGLO  = M(IAADR+NDSD)
      CALL READRE(NTY,':U',IAU,NDGLO*NBREMO,M,N)
      CALL READRE(NTY,':Z',IAZ,NDGLO*NBREMO,M,N)
      CALL READRE(NTY,':PSI',IAPSI,NDGLO*NBREMO,M,N)
      CALL READRE(NTY,':PHI',IAPHI,NDGLO*NBREMO,M,N)
      LFRON = M(IAGEN+2)
      CALL READRE(NTY,':TRA',IATRA,LFRON*NBREMO,M,N)
C
C     TABLEAUX GLOBAUX
C     ----------------
      IGLOB  = M(IAGEN+1)
      print *, 'iglob' ,iglob
      IGLOBD = IGLOB*NBREMO
      CALL READRE(NTY,':R',IAR,IGLOB*NBREMO,M,N)
      CALL READRE(NTY,':LVG',IALVG,IGLOB*NBREMO*NBORT,M,N)
      CALL READRE(NTY,':WG',IAWG,IGLOB*NBREMO*NBORT,M,N)
      CALL READRE(NTY,'PSIG',IAPSIG,IGLOB*NBREMO,M,N)
      CALL READRE(NTY,'PHIG',IAPHIG,IGLOB*NBREMO,M,N)
C
C     TABLEAUX LOCAUX DE DIM GLOBALE
C     ------------------------------
      CALL READRE(NTY,':LV',IALV,IGLOB*NDSD*NBREMO,M,N)
      CALL READRE(NTY,':W',IAW,IGLOB*NDSD*NBREMO,M,N)
cg
      t2 = dinfo('CPU')
      print *, 'le preambule a pris    ',  t2 - t1, 'secondes '
      print *, 'debut de l''initialisation '
cg
C
C *** INITIALISATION
C     --------------
C     *** INITIALIZE D(1), EIGMIN, EIGMAX, ITERS ***
      Diag(1)   = 0.
      EIGMIN = 1.E+20
      EIGMAX = 0.
      icycle = 30
      cndmia = 1.
C     LAMBDA = 0 SUR TOUS LES SD
      CALL DCOPY(IGLOB,ZERO,0,M(IAWG),1)
      DO 1 NDS = 1,NDSD
C          BS = SECOND MEMBRE FIXE
           IAMUA4 = M(ICMUA(NDS)+14)
           IAMUA5 = M(ICMUA(NDS)+17)
           IFR    = M(IANFRO+NDS-1) *NBREMO
           IFRO   = IAFRON+2*M(IANFRO+NDS-1)
           NOEFI  = M(IANFRO+NDS) - M(IANFRO+NDS-1)
C           IFROG  = IFRO+NOEFI
           IADE   = M(IAADR+NDS-1) *NBREMO
           IAAMA4 = M(ICAMAT(NDS)+14)
           IAAMA5 = M(ICAMAT(NDS)+17)
           LAMA5  = M(ICAMAT(NDS)+18)
           IAAMA6 = M(ICAMAT(NDS)+20)
           NTDL   = M(IAADR+NDS)-M(IAADR+NDS-1)
           IALOG  = M(M(ICB(NDS)+5)+1)
           iadidi = M(M(ICB(NDS)+5)+23)
           NCART  = M(M(ICB(NDS)+5)+2)
           CALL DCOPY(NTDL,M(M(ICB(NDS)+14)),1,M(IAU+IADE),1)
           CALL DCOPY(IGLOB,ZERO,0,M(IALV+(NDS-1)*IGLOBD),1)
           CALL DCOPY(IGLOB,ZERO,0,M(IAW+(NDS-1)*IGLOBD),1)
           ICOND  = 3
           CALL LIMBD(ICOND,NTDL,M(IAU+IADE),IGLOB,M(IAWG),
     &              NOEFI,M(IFRO),M(IACOEF+2*IFR),NCART,M(IALOG),
     &              M(IAdidi),M(M(ICB(NDS)+14)))
           CALL DRCH1D(M(IAMUA4),M(IAMUA5),M(IAU+IADE),NTDL,1,2,
     &                 M(IAU+IADE))
           CALL MULTID(M(IAAMA4),LAMA5,M(IAAMA5),M(IAAMA6),
     &                M(IATRA+IFR), M(IAU+IADE),NOEFI,NTDL)
           CALL INILD(NOEFI,M(IFRO),M(IATRA+IFR),IGLOB,
     &              M(IALV+(NDS-1)*IGLOBD),NTDL,M(M(ICB(NDS)+14)))
  1   CONTINUE
C
C *** CALCULER LVG = SOMME SUR LES SOUS-DOMAINES DE LV
C     ------------
      CALL DCOPY(IGLOB,ZERO,0,M(IALVG),1)
      DO 2 NDS = 1,NDSD
          CALL DAXPY(IGLOB,UN,M(IALV+(NDS-1)*IGLOBD),1,M(IALVG),1)
  2   CONTINUE
c      call vimtab(5,m(ialvg),m(ialvg),'lvg ')
      CALL DCOPY(IGLOB,M(IALVG),1,M(IAR),1)
      DO 3 NDS = 1,NDSD
           IAMUA4 = M(ICMUA(NDS)+14)
           IAMUA6 = M(M(ICMUA(NDS)+5)+1)
           IFR    = M(IANFRO+NDS-1) *NBREMO
           IFRO   = IAFRON+2*M(IANFRO+NDS-1)
           IADE   = M(IAADR+NDS-1)*NBREMO
           NOEFI  = M(IANFRO+NDS) - M(IANFRO+NDS-1)
           NTDL   = M(IAADR+NDS)-M(IAADR+NDS-1)
           IALOG  = M(M(ICB(NDS)+5)+1)
           iadidi = M(M(ICB(NDS)+5)+23)
           NCART  = M(M(ICB(NDS)+5)+2)
           ICOND  = 2
           CALL DCOPY(NTDL,ZERO,0,M(IAPHI+IADE),1)
           CALL LIMBD(ICOND,NTDL,M(IAPHI+IADE),IGLOB,M(IALVG),
     &              NOEFI,M(IFRO),M(IACOEF+2*IFR),NCART,M(IALOG),
     &              M(IAdidi),M(M(ICB(NDS)+14)))
           CALL DRCR1D(M(IAMUA4),M(IAMUA6),M(IAPHI+IADE),NTDL,1,3,
     &                 M(IAPHI+IADE))
           CALL DPROV(NOEFI,M(IFRO),M(IACOEF+2*IFR),IGLOB,
     &               M(IAW+(NDS-1)*IGLOBD),NTDL,M(IAPHI+IADE))
 3    CONTINUE
C
C **  CALCULER W0
C     -----------
      CALL DCOPY(IGLOB,ZERO,0,M(IAWG),1)
      DO 21 NDS = 1,NDSD
          CALL DAXPY(IGLOB,UN,M(IAW+(NDS-1)*IGLOBD),1,M(IAWG),1)
  21   CONTINUE
c      call vimtab(5,m(iawg),m(iawg),'wg ')
      CALL DCOPY(IGLOB,M(IAWG),1,M(IAPHIG),1)
C      DM1 = 1
C
C **  CALCULER DN0
C     ------------
      D = DDOT(IGLOB,M(IAPHIG),1,M(IALVG),1)
      D0 = D
      IAWG0  = IAWG
      IALVG0 = IALVG
      WRITE(IMPRIM,190) D0
190   FORMAT('   D0 : ',D13.4)
C ********************************************
C ***                                     ****
C ***                ITERATIONS           ****
C ***                                     ****
C ********************************************
cg
      t3 = dinfo('CPU')
      print *, 'l''initialisation a pris    ',  t3 - t2,'secondes '
      print *, 'debut des iterations '
cg
      ts = 0
      tp = 0
      DO 4 NITER = 1,NITMAX
C  ---------------   ACTUALISATION          ----------
         DO 6 NDS = 1,NDSD
           IAMUA4 = M(ICMUA(NDS)+14)
           IAMUA5 = M(ICMUA(NDS)+17)
           IFR    = M(IANFRO+NDS-1) * NBREMO
           IFRO   = IAFRON+2*M(IANFRO+NDS-1)
           NOEFI  = M(IANFRO+NDS) - M(IANFRO+NDS-1)
           IFROG  = IFRO+NOEFI
           IADE   = M(IAADR+NDS-1) *NBREMO
           IAAMA4 = M(ICAMAT(NDS)+14)
           IAAMA5 = M(ICAMAT(NDS)+17)
           LAMA5  = M(ICAMAT(NDS)+18)
           IAAMA6 = M(ICAMAT(NDS)+20)
           NTDL   = M(IAADR+NDS)-M(IAADR+NDS-1)
           IALOG  = M(M(ICB(NDS)+5)+1)
           iadidi = M(M(ICB(NDS)+5)+23)
           NCART  = M(M(ICB(NDS)+5)+2)
           ICOND  = 1
           CALL DCOPY(NTDL,ZERO,0,M(IAZ+IADE),1)
           CALL LIMBD(ICOND,NTDL,M(IAZ+IADE),IGLOB,M(IAWG),
     &              NOEFI,M(IFRO),M(IACOEF+2*IFR),NCART,M(IALOG),
     &             M(IAdidi),M(M(ICB(NDS)+14)) )
           CALL DRCH1D(M(IAMUA4),M(IAMUA5),M(IAZ+IADE),NTDL,1,2,
     &                 M(IAZ+IADE))
           CALL MULTID(M(IAAMA4),LAMA5,M(IAAMA5),M(IAAMA6),
     &                 M(IATRA+IFR),M(IAZ+IADE),NOEFI,NTDL)
           CALL SCATED(NOEFI,M(IALV+(NDS-1)*IGLOBD),M(IFROG),
     &                 M(IATRA+IFR))
  6      CONTINUE
cg
      t33 = dinfo('CPU')
      tp= tp + t33 - t3
cg
C
C ***    CALCULER LVG = SOMME SUR LES SOUS-DOMAINES DE LV
C        ------------
         CALL DCOPY(IGLOB,ZERO,0,M(IALVG),1)
         DO 7 NDS = 1,NDSD
             CALL DAXPY(IGLOB,UN,M(IALV+(NDS-1)*IGLOBD),1,M(IALVG),1)
  7      CONTINUE
cg
      t3 = dinfo('CPU')
      ts= ts + t3 - t33
cg
         DO 8 NDS = 1,NDSD
           IAMUA4 = M(ICMUA(NDS)+14)
           IAMUA6 = M(M(ICMUA(NDS)+5)+1)
           IFR    = M(IANFRO+NDS-1) *NBREMO
           IFRO   = IAFRON+2*M(IANFRO+NDS-1)
           NOEFI  = M(IANFRO+NDS) - M(IANFRO+NDS-1)
C           IFROG  = IFRO+NOEFI
           IADE   = M(IAADR+NDS-1) *NBREMO
           NTDL   = M(IAADR+NDS)-M(IAADR+NDS-1)
           IALOG  = M(M(ICB(NDS)+5)+1)
           iadidi = M(M(ICB(NDS)+5)+23)
           NCART  = M(M(ICB(NDS)+5)+2)
           ICOND  = 2
           CALL DCOPY(NTDL,ZERO,0,M(IAPSI+IADE),1)
           CALL LIMBD(ICOND,NTDL,M(IAPSI+IADE),IGLOBD,M(IALVG),
     &              NOEFI,M(IFRO),M(IACOEF+2*IFR),NCART,M(IALOG),
     &             M(IAdidi),M(M(ICB(NDS)+14)) )
           CALL DRCR1D(M(IAMUA4),M(IAMUA6),M(IAPSI+IADE),NTDL,1,3,
     &                 M(IAPSI+IADE))
           CALL DPROV(NOEFI,M(IFRO),M(IACOEF+2*IFR),IGLOB,
     &               M(IAW+(NDS-1)*IGLOBD),NTDL,M(IAPSI+IADE))
 8      CONTINUE
cg
      t33 = dinfo('CPU')
      tp= tp + t33 - t3
cg
C
C ***    CALCULER WN
C        -----------
         CALL DCOPY(IGLOB,ZERO,0,M(IAPSIG),1)
         DO 5 NDS = 1,NDSD
             CALL DAXPY(IGLOB,UN,M(IAW+(NDS-1)*IGLOBD),1,M(IAPSIG),1)
  5      CONTINUE
        RN(NITER) = DDOT(IGLOB,M(IAWG),1,M(IALVG),1)
        RO  = D/RN(NITER)
        alpha = ro
C        DM1 = D
C
C ***   CALCUL DE UN,PHI,RN
C       -------------------
         CALL DAXPY(NDGLO,-RO,M(IAZ),1,M(IAU),1)
         CALL DAXPY(IGLOB,-RO,M(IAPSIG),1,M(IAPHIG),1)
         CALL DAXPY(IGLOB,-RO,M(IALVG),1,M(IAR),1)
C         D = DDOT(IGLOB,M(IAPHIG),1,M(IAR),1)
C         CALL DSCAL(IGLOB,D/DM1,M(IAWG),1)
C         CALL DAXPY(IGLOB,UN,M(IAPHIG),1,M(IAWG),1)
             IAWG = IAWG +IGLOBD
             IALVG = IALVG +IGLOBD
             CALL DCOPY(IGLOB,M(IAPHIG),1,M(IAWG),1)
             DO 1000 I = NITER,1,-1
                D = DDOT(IGLOB,M(IALVG0+(I-1)*IGLOBD),1,M(IAWG),1)
                if (i .eq. niter) beta = -D/RN(I)
                CALL DAXPY(IGLOB,-D/RN(I),M(IAWG0+(I-1)*IGLOBD),1
     &                     ,M(IAWG),1)
 1000        CONTINUE
             D = DDOT(IGLOB,M(IAWG),1,M(IAR),1)
C ---------------   DIRECTION DE DESCENTE  ----------
C
C ***    TEST D'ARRET
C        ------------
CCCCC         EUCNOR = SNRM2(IGLOB,M(IAWG),1)
CCCCC         IF (EUCNOR .LT. EPS) GO TO 17
         IF (ABS(D) .LT.1.E-15) D=0.
         RESIDU = SQRT(D/D0)
         IF (IMPRE .GT. 0) WRITE(IMPRIM,160) NITER,D,RO,RESIDU
160      FORMAT(' -- ITERATION :',I3,' D, RO ',2(2X,G11.4),
     &          '  RESIDU : ',G11.4)
C
C     *** UPDATE CONDITION NUMBER ***
C        *** UPDATE PARAMETERS ***
         Diag(niter) = Diag(niter) + 1./ALPHA
         Diag(niter+1) = BETA/ALPHA
c         print *, 'beta ',beta
         E(niter+1) = -SQRT(BETA)/ALPHA
         IF (MOD(niter,ICYCLE) .EQ. 0) THEN
            CALL CONESD(Imprim,Diag,E,w1,w2,
     2                  Ind,niter,EIGMIN,EIGMAX,CNDMIA)
         ENDIF
cg
      t3 = dinfo('CPU')
      ts= ts + t3 - t33
cg
         IF ( RESIDU .LE. EPS) GO TO 17
   4  CONTINUE
C
C **** MESSAGE D'ERREUR
C
      WRITE(IMPRIM,150) NITMAX
      STOP
C
C **** SAUVEGARDE DES RESULTATS ****
C
 17    CONTINUE
            CALL CONESD(Imprim,Diag,E,w1,w2,
     2                  Ind,niter,EIGMIN,EIGMAX,CNDMIA)
       WRITE(IMPRIM,180) NITER,RESIDU
 180   FORMAT(2X,' LE SYSTEME CONVERGE APRES ',I4,' ITERATIONS.',
     &       ' RESIDU = ',G11.4)
cg
       t4 = dinfo('CPU') 
       print *, 'les iterations ont pris    ', t4 - t3+ts+tp,'secondes'
       print *, 'temps sequentiel ',ts,  ' secondes ', 
     &          'temps parallele ',tp,  ' secondes'     
       print *, 'fin du programme   '
cg
       DO 10 NDS = 1,NDSD
         WRITE(NOBS(JJBS:JJBS+4),'(A,I4.4)') '.',NDS
         CALL TRUNIT (NFBS(NDS))
         CALL OUVRIS(NFBS(NDS),NOBS,'UNFORMATTED',0)
         IAB0       = M(ICB(NDS)+2)
         M(ICB(NDS)+5) = 0
         M(ICB(NDS)+6) = 0
         M(IAB0+31) = 0
         IAB4       = IAU +M(IAADR+NDS-1)*NBREMO
         M(ICB(NDS)+14) = IAB4
         LB4   = M(ICB(NDS)+15)
         CALL SDSAUV(M,'B   ',NFBS(NDS),NDS,M(ICB(NDS)),16,NCB,
     &                ICB(NDS),IPT)
         IF (NFBS(NDS).GT.0)
     &       WRITE(NFBS(NDS)) LB4,(M(IAB4+I-1),I=1,LB4) 
         close(nfbs(nds))
 10    CONTINUE
C
C **** DETRUIRE LES TABLEAUX DE TRAVAIL
C
      END
