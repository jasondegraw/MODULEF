      SUBROUTINE INFOSW(M)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : INFO SUR UNE S.D.
C ---
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  POSSIBILITES : NOPO GEOM
C  ------------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER*72 NOMSD1,NOMOUT
      CHARACTER*4 OUINON,NOM,NOM1,NOMSD(15)
      LOGICAL ITEST,ISORT
      DIMENSION M(*)
      DIMENSION NZB(16),NZCOOR(19),NZMAIL(67),NZNOPO(19),NZTAE(22)
      DATA NOMSD/'B   ','BDCL','FORC','MILI','MUA ','NOPO','TAE ',
     +           'COOR','MAIL','MPLR','AMAT','VVPR','ATRI','HYMA',
     +           'GEOM'/
C
      IMPRIM = IINFO('IMPRIMANTE')
      ILANG  = IINFO('LANGUE')
      NBSD   = 15
      WRITE (IMPRIM,1000)
C
C    AFFECTATION DU FICHIER
C    ----------------------
   52 CONTINUE
      WRITE (IMPRIM,1002)
      CALL LIBCAR(NOMSD1)
      CALL TRUNIT(NFSD)
   50 CONTINUE
      WRITE(IMPRIM,1004)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF (ISORT) GO TO 50
      IF (ITEST) THEN
         WRITE(IMPRIM,1015)
         GOTO 52
C         WRITE(IMPRIM,1014)
C         CALL LIBENT(LPAGE)
C         CALL INIDIR(1,M)
C         CALL OUVRIR(NFSD,NOMSD1,'OLD,DIRECT',
C     &               LPAGE*IINFO('RECL'),IOSTAT)
C         IF (IOSTAT.NE.0) GOTO 52
C         NFSD = -NFSD
                 ELSE
         CALL OUVRIR(NFSD,NOMSD1,'OLD,UNFORMATTED',0,IOSTAT)
         IF (IOSTAT.NE.0) GOTO 52
         READ(NFSD)
      END IF
      CALL SDLEC2(M,NFSD,':INI',IATAB2,LONG2,NOM,NBTA1,NIVEAU)
C
C    RECHERCHE DU TYPE DE LA S.D.o 4 1 
C    ----------------------------
      DO 100 I=1,NBSD
         IF ( NOM .EQ. NOMSD(I) ) THEN
            ITYP = I
            GO TO 110
         END IF
  100 CONTINUE
      WRITE(IMPRIM,1005) NOM
      STOP
  110 CONTINUE
  150    CONTINUE
         WRITE(IMPRIM,1006)
         CALL LIBMAJ(OUINON)
         CALL REPONS(OUINON,ITEST,ISORT)
         IF (ISORT) GO TO 150
         IECRAN = 1
         IF (.NOT. ITEST) THEN
            WRITE(IMPRIM,1007)
            IECRAN = 0
            CALL LIBCAR(NOMOUT)
            CALL OUVRIS(38,NOMOUT,' ',0)
         END IF
C
C    APPEL DE INFO..
C    ---------------
         IF ( ITYP .EQ. 1 ) THEN
              CALL SDREST(M,NOM,NFSD,NIVEAU,NZB,16,NCB,IAB)
              IAN2 = M( IAB + 8  )
              IAN3 = M( IAB + 11 )
              IAN4 = M( IAB + 14 )
              READ (ABS(NFSD)) LONG,(M(IAN4+I-1),I=1,LONG)
    1       CONTINUE
            CALL CNVOIB(NOMSD1,NOM,IOPT,NUMREC)
            IF ( IOPT .EQ. 0 ) RETURN
            IF ( IECRAN .EQ. 0 ) CALL LIBCOM('IMPRIMANTE 38')
            CALL INFOBB(M,IOPT,NOM,NIVEAU,M(IAN2),M(IAN3),M(IAN4),
     +                  M(IAN4),NUMREC)
            WRITE (OUINON,'(I4)') IMPRIM
            IF ( IECRAN .EQ. 0 ) CALL LIBCOM('IMPRIMANTE ' // OUINON)
            GO TO 1
         ELSE IF ( ITYP .EQ. 2 ) THEN
         ELSE IF ( ITYP .EQ. 3 ) THEN
         ELSE IF ( ITYP .EQ. 4 ) THEN
         ELSE IF ( ITYP .EQ. 5 ) THEN
         ELSE IF ( ITYP .EQ. 6 ) THEN
              CALL SDREST(M,NOM,NFSD,NIVEAU,NZNOPO,19,NCNOPO,IANOPO)
              IAN2 = M( IANOPO + 8  )
              IAN4 = M( IANOPO + 14 )
              IAN5 = M( IANOPO + 17 )
    6       CONTINUE
            CALL CNVOIN(NOMSD1,NOM,IOPT,NUMREC,XREC,YREC,ZREC)
            IF ( IOPT .EQ. 0 ) RETURN
            IF ( IECRAN .EQ. 0 ) CALL LIBCOM('IMPRIMANTE 38')
            CALL INFONO(M,IOPT,NOM,NIVEAU,M(IAN2),M(IAN4),M(IAN5),
     +                  NUMREC,XREC,YREC,ZREC)
            WRITE (OUINON,'(I4)') IMPRIM
            IF ( IECRAN .EQ. 0 ) CALL LIBCOM('IMPRIMANTE ' // OUINON)
            GO TO 6
         ELSE IF ( ITYP .EQ. 7 ) THEN
              CALL SDREST(M,NOM,NFSD,NIVEAU,NZTAE,22,NCTAE,IATAE)
              IAN2 = M( IATAE + 8  )
              IAN3 = M( IATAE + 11 )
              IAN4 = M( IATAE + 14 )
              IAN5 = M( IATAE + 17 )
    7       CONTINUE
            CALL CNVOIT(NOMSD1,NOM,IOPT,NUMREC)
            IF ( IOPT .EQ. 0 ) RETURN
            IF ( IECRAN .EQ. 0 ) CALL LIBCOM('IMPRIMANTE 38')
            IF ( IOPT .GT. 0 ) THEN
          CALL INFOTA(M,IOPT,NOM,NIVEAU,M(IAN2),M(IAN3),M(IAN4),M(IAN5),
     +                NUMREC)
            ELSE
              IF ( IOPT .EQ. - 1 ) CALL IMTAE(M,NFSD,NIVEAU,NUMREC)
            END IF
            WRITE (OUINON,'(I4)') IMPRIM
            IF ( IECRAN .EQ. 0 ) CALL LIBCOM('IMPRIMANTE ' // OUINON)
            GO TO 7
         ELSE IF ( ITYP .EQ. 8 ) THEN
              CALL SDREST(M,NOM,NFSD,NIVEAU,NZCOOR,16,NCCOOR,IACOOR)
              IAN2 = M( IACOOR + 8  )
              IAN3 = M( IACOOR + 11 )
              IAN4 = M( IACOOR + 14 )
              READ (ABS(NFSD)) LONG,(M(IAN4+I-1),I=1,LONG)
    8       CONTINUE
            CALL CNVOIC(NOMSD1,NOM,IOPT,NUMREC,XREC,YREC,ZREC)
            IF ( IOPT .EQ. 0 ) RETURN
            IF ( IECRAN .EQ. 0 ) CALL LIBCOM('IMPRIMANTE 38')
            CALL INFOCO(M,IOPT,NOM,NIVEAU,M(IAN2),M(IAN3),M(IAN4),
     +                 NUMREC,XREC,YREC,ZREC)
            WRITE (OUINON,'(I4)') IMPRIM
            IF ( IECRAN .EQ. 0 ) CALL LIBCOM('IMPRIMANTE ' // OUINON)
            GO TO 8
         ELSE IF ( ITYP .EQ. 9 ) THEN
              CALL SDREST(M,NOM,NFSD,NIVEAU,NZMAIL,67,NCMAIL,IAMAIL)
              IAN2 = M( IAMAIL + 8  )
              IAN3 = M( IAMAIL + 11 )
              IANC = M( IAMAIL + 38 )
              IANI = M( IAMAIL + 56 )
              IANJ = M( IAMAIL + 59 )
              IANL = M( IAMAIL + 65 )
    9       CONTINUE
            CALL CNVOIM(NOMSD1,NOM,IOPT,NUMREC)
            IF ( IOPT .EQ. 0 ) RETURN
            IF ( IECRAN .EQ. 0 ) CALL LIBCOM('IMPRIMANTE 38')
            CALL INFOMA(M,IOPT,NOM,NIVEAU,M(IAN2),M(IAN3),M(IANC),
     +                  M(IANI),M(IANJ),IANL,NUMREC)
            WRITE (OUINON,'(I4)') IMPRIM
            IF ( IECRAN .EQ. 0 ) CALL LIBCOM('IMPRIMANTE ' // OUINON)
            GO TO 9
       ELSE IF ( ITYP .EQ. 10 ) THEN
       ELSE IF ( ITYP .EQ. 11 ) THEN
       ELSE IF ( ITYP .EQ. 12 ) THEN
       ELSE IF ( ITYP .EQ. 13 ) THEN
       ELSE IF ( ITYP .EQ. 14 ) THEN
       ELSE IF ( ITYP .EQ. 15 ) THEN
            NFNOPO = 0
            CALL GEONOP(M,NFSD,NIVEAU,NFNOPO,NIVEAU)
C
            NOM1 = 'NOPO'
            CALL SDREST(M,NOM1,NFNOPO,NIVEAU,NZNOPO,19,NCNOPO,ICNOPO)
            IA2 = M( ICNOPO + 8 )
            IA4 = M( ICNOPO + 14 )
            IA5 = M( ICNOPO + 17 )
   15       CONTINUE
            CALL CNVOIN(NOMSD1,NOM1,IOPT,NUMREC,XREC,YREC,ZREC)
            IF ( IOPT .EQ. 0 ) THEN
               CALL TUERSD(M,'NOPO',NIVEAU,1)
               RETURN
            END IF
            IF ( IECRAN .EQ. 0 ) CALL LIBCOM('IMPRIMANTE 38')
            CALL INFONO(M,IOPT,NOM1,NIVEAU,M(IA2),M(IA4),M(IA5),NUMREC,
     +                  XREC,YREC,ZREC)
            WRITE (OUINON,'(I4)') IMPRIM
            IF ( IECRAN .EQ. 0 ) CALL LIBCOM('IMPRIMANTE ' // OUINON)
            GO TO 15
      END IF
      CLOSE (ABS(NFSD))
      IF (.NOT. ITEST) THEN
           CLOSE (38)
      ENDIF
 1000 FORMAT(1X,16('*')/' APPEL DE INFO''SD'' '/1X,16('*')/)            #F
 1002 FORMAT(' -- NOM DU FICHIER CONTENANT LA S.D. ? ')                 #F
 1004 FORMAT(' -- FICHIER ACCES DIRECT (OUI-NON) ? ')                   #F
 1014 FORMAT(' -- LONGUEUR D''UNE PAGE ? ')                             #F
 1015 FORMAT(' %% ERREUR INFOXX : FICHIER ACCES DIRECT NON PROGRAMME ') #F
 1005 FORMAT(' %% ERREUR INFOXX : LA S.D. ',A,' N''EST PAS PROGRAMMEE') #F
 1006 FORMAT(' -- SORTIE SUR ECRAN (OUI-NON) ? ')                       #F
 1007 FORMAT(' -- NOM DU FICHIER D''ECRITURE ? ')                       #F
C
C1000 FORMAT(1X,16('*')/' INFO''SD'' RUNING'/1X,16('*')/)               #GB
C1002 FORMAT(' -- NAME OF THE FILE STORING THE D.S. ? ')                #GB
C1004 FORMAT(' -- DIRECT ACCES FILE (YES-NO) ? ')                       #GB
C1014 FORMAT(' -- LENGHT OF THE PAGE ? ')                               #GB
C1015 FORMAT(' %% ERROR INFOXX : ACCES DIRECT DIRECT NOT ALLOW ')       #GB
C1005 FORMAT(' %% ERROR INFOXX : D.S ',A,' NOT AVAILABLE')              #GB
C1006 FORMAT(' -- PRINTOUTS ON YOUR SCREEN (YES-NO) ? ')                #GB
C1007 FORMAT(' -- NAME OF THE OUTPUT FILE ? ')                          #GB
      END
