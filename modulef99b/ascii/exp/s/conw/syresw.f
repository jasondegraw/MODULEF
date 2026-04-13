      SUBROUTINE SYRESW(M,DM)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : RECOMPOSITION DE LA SOLUTION SUR LES DEGRES DE LIBERTE DES
C ---   ELEMENTS FINI DE LA SOLUTION D UN PROBLEME DE SYNTHESE MODALE.
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C ENTREE : LES VECTEURS PROPRES DE COUPLAGE STOCKES DANS LES S.D B
C ------   DE NOM  NOMG.BI.0001, ...
C          LES VECTEURS PROPRES DE CHAQUE SOUS DOMAINE STOCKES DANS LES
C          S.D B DE NOM  NOMG.BF.0001, ....
C          LA SD B SOLUTION DU PROBLEME DE SYNTHESE MODALE
C SORTIE : LES VECTEURS PROPRES SOLUTIONS STOCKES DANS LES S.D B
C ------   DE NOM  NOMG.BS.0001, ...
C DONNEES : NOM GENERIQUE                       -- NOMG
C -------   NOM DE LA SDE  B                    -- NOBSYN
C           NOMBRE DE SOUS DOMAINES             -- NDSD
C           POUR CHAQUE SOUS DOMAINE  LE NOMBRE DE VECTEUR PROPRES
C           A PRENDRE EN COMPTE                 -- NN(1,..,NDSD)
C           LE NOMBRE DE MODES DE COUPLAGE      -- NGAM
C
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : FREDERIC D HENNEZEL INRIA 1991
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      PARAMETER (NBRESD = 16,PI=3.14159)
      CHARACTER*80 NOMFIC,NOBF,NOBI,NOMSD*4,NOBS,NOBSYN
      CHARACTER NOMG*72,NOMFSD*80,NUMALP*1
      CHARACTER*4 CHAR4,NOMTAB
      DIMENSION NZB(16),NN(NBRESD),M(*)
      DIMENSION NFBF(NBRESD),NFBI(NBRESD),ICBI(NBRESD),ICBF(NBRESD)
      DIMENSION ICBS(NBRESD),NFBS(NBRESD)
      DOUBLE PRECISION DM(*)
  140 FORMAT(' -- NOM DU FICHIER CONTENANT LES DONNEES  ? ')            #F
C 140 FORMAT(' -- NAME OF THE DATA FILE ? ')                            #GB
      IMPRIM = IINFO('I')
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
      CALL LIBCAR(NOBSYN)
      CALL LIBENT(NDSD)
      DO 49 I = 1 , NDSD
        CALL LIBENT(NN(I))
 49   CONTINUE
        CALL LIBENT(NNGAM)
C      NTDL = 0    OPTIM
C
      NOMSD  = 'BF  '
      NOBF = NOMFSD(NOMG,NOMSD)
      JJBF = INDEX(NOBF,' ')
C
      NOMSD  = 'BI  '
      NOBI = NOMFSD(NOMG,NOMSD)
      JJBI = INDEX(NOBI,' ')
C
      NOMSD  = 'BS  '
      NOBS = NOMFSD(NOMG,NOMSD)
      JJBS = INDEX(NOBS,' ')
C
      CALL READRE(1,':NBL',IANBDL,NDSD+1,M,N)
      M(IANBDL) = 0
      CALL READRE(1,':NUI',IAVP,NDSD,M,I)
C
C   COMPOSANTES DE LA SOLUTION PAR SYNTHESE MODALE
C
      CALL TRUNIT (NFBSYN)
      CALL OUVRIS(NFBSYN,NOBSYN,'UNFORMATTED',0)
      CALL SDREST(M,'B   ',NFBSYN,NDS,NZB,16,N1,ICBSYN)
      NTY = M(M(ICBSYN+8))
      CALL TYPMOT(NTY,NBREMO)
      NBVECT = M(M(ICBSYN+8)+7)
C
C
      IAB4 = M(ICBSYN+14)
      LB4  = M(ICBSYN+15)
      NB4  = M(ICBSYN+13)
      LONG = LB4*NBVECT
      CALL READRE(NTY,CHAR4(NB4),IAB4,LONG,M,I)
      M(ICBSYN+14) = IAB4
      M(ICBSYN+15) = LB4
      DO 80 J = 1,NBVECT
        IA = IAB4 + LB4*(J-1)
        IF(NFBSYN .GT. 0) READ(NFBSYN) LE,(M(IA+I-1),I=1,LE)
 80   CONTINUE
C
C   MODES FIXES ET STATIQUES ...
C
      DO 11 NDS = 1,NDSD
C
         WRITE(NOBI(JJBI:JJBI+4),'(A,I4.4)') '.',NDS
         CALL TRUNIT (NFBI(NDS))
         CALL OUVRIS(NFBI(NDS),NOBI,'UNFORMATTED',0)
         CALL SDREST(M,'B   ',NFBI(NDS),NDS,NZB,16,N1,ICBI(NDS))
         NTY = M(M(ICBI(NDS)+8))
         CALL TYPMOT(NTY,NBREMO)
         NBDLI = M(M(ICBI(NDS)+8)+7)
         IF (NBDLI.LT.NNGAM) THEN
             PRINT*,'NNGAM EST TROP GRAND.'
             STOP
         ENDIF
         NBDLI = NNGAM
C
         LONG = NBDLI*NBREMO
         CALL READRE(NTY,':VPI',IAVPI,LONG,M,I)
         ITAB = M(M(ICBI(NDS)+5)+1)
         CALL TRTATA(M(ITAB),M(IAVPI),LONG)
C
         IAB4 = M(ICBI(NDS)+14)
         LB4  = M(ICBI(NDS)+15)
         NB4  = M(ICBI(NDS)+13)
C         NBVA = M(M(ICBI(NDS)+8)+9)    OPTIM
         LONG = LB4*NBDLI
         CALL READRE(NTY,CHAR4(NB4),IAB4,LONG,M,I)
         M(ICBI(NDS)+14) = IAB4
         M(ICBI(NDS)+15) = LB4
         DO 12 J = 1,NBDLI
          IA = IAB4 + LB4*(J-1)
          IF(NFBI(NDS) .GT. 0) READ(NFBI(NDS)) LE,(M(IA+I-1),I=1,LE)
  12     CONTINUE
C
C
         WRITE(NOBF(JJBF:JJBF+4),'(A,I4.4)') '.',NDS
         CALL TRUNIT (NFBF(NDS))
         CALL OUVRIS(NFBF(NDS),NOBF,'UNFORMATTED',0)
         CALL SDREST(M,'B   ',NFBF(NDS),NDSD+NDS,NZB,16,N1,ICBF(NDS))
         NBDL = M(M(ICBF(NDS)+8)+7)
         IF (NBDL.LT.NN(NDS)) THEN
             PRINT*,'NN(',NDS,' EST TROP GAND.'
             STOP
         ENDIF
         NBDL = NN(NDS)
C
         LONG = NBDL*NBREMO
         NOMTAB = 'VP'//NUMALP(NDS)//'%'
         CALL READRE(NTY,NOMTAB,M(IAVP+NDS-1),LONG,M,I)
         ITAB = M(M(ICBF(NDS)+5)+1)
         CALL TRTATA(M(ITAB),M(M(IAVP+NDS-1)),LONG)
C
         M(IANBDL+NDS) = M(IANBDL+NDS-1) + NBDL
         IAB4 = M(ICBF(NDS)+14)
         LB4  = M(ICBF(NDS)+15)
         NB4  = M(ICBF(NDS)+13)
C         NBVA = M(M(ICBF(NDS)+8)+9)    OPTIM
         LONG = LB4*NBDL
         CALL READRE(NTY,CHAR4(NB4),IAB4,LONG,M,I)
         M(ICBF(NDS)+14) = IAB4
         M(ICBF(NDS)+15) = LB4
         DO 13 J = 1,NBDL
          IA = IAB4 + LB4*(J-1)
          IF(NFBF(NDS) .GT. 0) READ(NFBF(NDS)) LE,(M(IA+I-1),I=1,LE)
  13     CONTINUE
C
C  EN SORTIE LA SOLUTION EN TERME DE DEGRE DE LIBERTE
C
         WRITE(NOBS(JJBS:JJBS+4),'(A,I4.4)') '.',NDS
         CALL TRUNIT (NFBS(NDS))
         CALL OUVRIS(NFBS(NDS),NOBS,'UNFORMATTED',0)
         CALL COPISD(M,'B   ',4,NDS+NDSD,N1,ICBF(NDS),
     +                2*NDSD+NDS,N2,ICBS(NDS))
         CALL INICSD(M,'B   ',2*NDSD+NDS,NZB,16,NCB,ICBS(NDS))
         NOMTAB = 'B4'//NUMALP(NDSD+2*NDS)//'%'
         LB4  = M(ICBF(NDS)+15)
         LONG = LB4*NBVECT
         CALL READRE(NTY,NOMTAB,IAB4,LONG,M,I)
         M(ICBS(NDS)+13)     = ICHAR4(NOMTAB)
         M(ICBS(NDS)+14)     = IAB4
         M(ICBS(NDS)+15)     = LB4
         M(M(ICBS(NDS)+8)+7) = NBVECT
C
  11  CONTINUE
C
C TABLEAU DE TRAVAIL
C
C
      NTDL = M(IANBDL+NDSD)
      NTY = M(M(ICBF(1)+8))
C      ND  = M(M(ICBF(1)+8)+8)  OPTIM
      CALL TYPMOT(NTY,NBREMO)
C
C CALCUL DES COMBINAISONS LINEAIRES
C
      IADSYN = M(ICBSYN + 14)
      LBSYN  = M(ICBSYN + 15)
      DO 3 IJ = 1,NBVECT
        DO 1 NDS = 1,NDSD
           IABF = M(ICBF(NDS)+14)
           LBF  = M(ICBF(NDS)+15)
           IADS = M(ICBS(NDS)+14)
           LBS  = M(ICBS(NDS)+15)
           IF (LBS.NE.LBF) THEN
             PRINT*,'LBS DIFF LBF'
             STOP
           ENDIF
           NO1I = M(IANBDL+NDS-1)
           NO2I = M(IANBDL+NDS)
           IA2 = IADS + (IJ-1)*LBF
           IF (NTY.EQ.2) THEN
             CALL SSCAL(LBS,0.,M(IA2),1)
           ELSE
             CALL DSCAL(LBS/NBREMO,0.D0,M(IA2),1)
           ENDIF
           DO 2 J = 1,NO2I-NO1I
              IA1 = IABF + (J-1)*LBF
              IACOEF = IADSYN + (NO1I + J - 1)*NBREMO
              IF (NTY.EQ.2) THEN
                 CALL SAXPY(LBS,M(IACOEF),M(IA1),1,M(IA2),1)
              ELSE
                 CALL DAXPY(LBS/NBREMO,M(IACOEF),M(IA1),1,M(IA2),1)
              ENDIF
 2         CONTINUE
           IABI = M(ICBI(NDS)+14)
           LBI  = M(ICBI(NDS)+15)
           IF (LBI.NE.LBF) STOP
           DO 4 J = 1,NBDLI
              IA1 = IABI + (J-1)*LBI
              IACOEF = IADSYN + (NTDL + J - 1)*NBREMO
              IF (NTY.EQ.2) THEN
                 CALL SAXPY(LBI,M(IACOEF),M(IA1),1,M(IA2),1)
              ELSE
                 CALL DAXPY(LBI/NBREMO,M(IACOEF),M(IA1),1,M(IA2),1)
              ENDIF
 4         CONTINUE
 1      CONTINUE
        IADSYN = IADSYN+LBSYN
 3    CONTINUE
C SAUVEGARDE DES SOLUTIONS
C
      DO 5 NDS = 1,NDSD
        CALL SDSAUV(M,'B   ',NFBS(NDS),NDS+2*NDSD,M(ICBS(NDS)),16,NCMUA,
     &                ICBS(NDS),IPT)
         IAB4 = M(ICBS(NDS)+14)
         LB4  = M(ICBS(NDS)+15)
         DO 6 J = 1,NBVECT
           IF (NFBS(NDS).GT.0)
     &       WRITE(NFBS(NDS)) LB4,(M(IAB4+I-1),I=1,LB4)
           IAB4 = IAB4 + LB4
 6       CONTINUE
 5    CONTINUE
C
      END
