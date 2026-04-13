      SUBROUTINE IMAGEW(M)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : IMAGE D'UNE S.D. PAR IM....
C ---
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  POSSIBILITES : B   ,BDCL,FORC,GEOM,MILI,MUA ,NOPO,TAE ,COOR,MAIL,MPLR
C  ------------   AMAT,VVPR,ATRI,HYMA,TYNO
C    POUR AJOUTER UNE S.D. IL FAUT MODIFIER :
C                LA DIMENSION DE NOMSD  (+1)
C                LE DATA NOMSD (MAJUSCULES)
C                NBSD  (+1)
C                ELSE IF ( ITYP .EQ. *** ) THEN   A AJOUTER
C                  CALL IM....
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : TECHSONIC           TEL : 93 74 66 58
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      PARAMETER (NBSD = 18)
      CHARACTER*72 NOMSD1,NOMOUT,NOMPRO*20
      CHARACTER*4 OUINON,NOM,NOMSD(NBSD)
      LOGICAL ITEST,ISORT
      DIMENSION M(*)
      DATA NOMSD/'B   ','BDCL','FORC','MILI','MUA ','NOPO','TAE ',
     +           'COOR','MAIL','MPLR','AMAT','VVPR','ATRI','HYMA',
     +           'GEOM','TABM','CTFR','TYNO'/
C
      IPASS  = 0
      IMPRIM = IINFO('IMPRIMANTE')
   10 CONTINUE
      IF (IPASS .NE. 0) THEN
         CALL INITIS(M,M(1),0,0)
   11    WRITE(IMPRIM,130)
        CALL LIBMAJ(NOMPRO)
C     ------  IMPRESSION D'UNE AUTRE STRUCTURE  ------
        IF ( NOMPRO(1:1) .EQ. 'I' .OR.  NOMPRO(1:1) .EQ. 'P' ) THEN
         GOTO 20
        ELSE IF ( NOMPRO(1:1) .EQ. 'F' .OR. NOMPRO(1:1) .EQ. 'E'
     +                 .OR.  NOMPRO(1:3) .EQ. 'END' ) THEN
        RETURN
        ELSE
          WRITE (IMPRIM,220)
          GO TO 11
        ENDIF
      ENDIF
   20 CONTINUE
      WRITE (IMPRIM,1000)
C
C    AFFECTATION DU FICHIER ET LECTURE DE IMPRE
C    ------------------------------------------
    2 WRITE (IMPRIM,1002)
      CALL LIBCAR(NOMSD1)
      CALL TRUNIT(NFSD)
   50 CONTINUE
      WRITE(IMPRIM,1004)
      CALL LIBMAJ(OUINON)
      CALL REPONS(OUINON,ITEST,ISORT)
      IF (ISORT) GO TO 50
      IF (ITEST) THEN
         WRITE(IMPRIM,1014)
         CALL LIBENT(LPAGE)
         CALL INIDIR(1,M)
         CALL OUVRIR(NFSD,NOMSD1,'OLD,DIRECT',
     &               LPAGE*IINFO('RECL'),IOSTAT)
         IF (IOSTAT.NE.0) GOTO 2
         NFSD = -NFSD
                 ELSE
         CALL OUVRIR(NFSD,NOMSD1,'OLD,UNFORMATTED',0,IOSTAT)
         IF (IOSTAT.NE.0) GOTO 2
      END IF
      CALL SDLEC2(M,NFSD,':INI',IATAB2,LONG2,NOM,NBTA1,NIVEAU)
      WRITE (IMPRIM,1003)
      CALL LECTU1(1,IMPRE)
      CALL BAVARD(IMPRE)
C
C    RECHERCHE DU TYPE DE LA S.D.
C    ----------------------------
      DO 100 I=1,NBSD
         IF ( NOM .EQ. NOMSD(I) ) THEN
            ITYP = I
            GO TO 110
         END IF
  100 CONTINUE
      WRITE(IMPRIM,1005) NOM
      CALL ARRET(1005) 
  110 CONTINUE
  150    CONTINUE
         WRITE(IMPRIM,1006)
         CALL LIBMAJ(OUINON)
         CALL REPONS(OUINON,ITEST,ISORT)
         IF (ISORT) GO TO 150
         IF (.NOT. ITEST) THEN
            WRITE(IMPRIM,1007)
            CALL LIBCAR(NOMOUT)
            CALL OUVRIS(38,NOMOUT,' ',0)
            CALL LIBCOM('IMPRIMANTE 38')
         END IF
C
C    APPEL DE IM....
C    ---------------
         IF ( ITYP .EQ. 1 ) THEN
            NDL = M(IATAB2 + 8)
            IF (NDL .GT. 0 ) THEN
C      CAS OU LES D.L SONT CONSTANTS
              CALL IMB(M,NFSD,NIVEAU,IMPRE)
            ELSE
C
C      CAS OU LES D.L SONT NON CONSTANTS
C
   4          WRITE(IMPRIM,1008)
              CALL LIBCAR(NOMSD1)
              CALL TRUNIT(NFMAIL)
              CALL OUVRIR(NFMAIL,NOMSD1,'OLD,UNFORMATTED',0,IOSTAT)
              IF (IOSTAT.NE.0) GOTO 4
              NIMAIL = 1
              CALL IMBND0(M,M,M,M,NFMAIL,NIMAIL,NFSD,NIVEAU,IMPRE)
              CLOSE(NFMAIL)
            ENDIF
         ELSE IF ( ITYP .EQ. 2 ) THEN
            CALL IMBDCL(M,NFSD,NIVEAU,IMPRE)
         ELSE IF ( ITYP .EQ. 3 ) THEN
            CALL IMFORC(M,NFSD,NIVEAU,IMPRE)
         ELSE IF ( ITYP .EQ. 4 ) THEN
            CALL IMMILI(M,NFSD,NIVEAU,IMPRE)
         ELSE IF ( ITYP .EQ. 5 ) THEN
            CALL IMMUA(M,NFSD,NIVEAU,IMPRE)
         ELSE IF ( ITYP .EQ. 6 ) THEN
            CALL IMNOPO(M,NFSD,NIVEAU,IMPRE)
         ELSE IF ( ITYP .EQ. 7 ) THEN
            CALL IMTAE(M,NFSD,NIVEAU,IMPRE)
         ELSE IF ( ITYP .EQ. 8 ) THEN
            CALL IMCOOR(M,NFSD,NIVEAU,IMPRE)
         ELSE IF ( ITYP .EQ. 9 ) THEN
            CALL IMMAIL(M,NFSD,NIVEAU,IMPRE)
         ELSE IF ( ITYP .EQ. 10 ) THEN
            CALL IMMPLR(M,NFSD,NIVEAU,IMPRE)
         ELSE IF ( ITYP .EQ. 11 ) THEN
            CALL IMAMAT(M,NFSD,NIVEAU,IMPRE)
         ELSE IF ( ITYP .EQ. 12 ) THEN
            CALL IMVVPR(M,NFSD,NIVEAU,IMPRE)
         ELSE IF ( ITYP .EQ. 13 ) THEN
            CALL IMATRI(M,NFSD,NIVEAU,IMPRE)
         ELSE IF ( ITYP .EQ. 14 ) THEN
            CALL IMHYMA(M,NFSD,NIVEAU,IMPRE)
         ELSE IF ( ITYP .EQ. 15 ) THEN
            CALL IMGEOM(M,NFSD,NIVEAU,IMPRE)
         ELSE IF ( ITYP .EQ. 16 ) THEN
            CALL IMTABM(M,M,NFSD,NIVEAU,IMPRE)
         ELSE IF ( ITYP .EQ. 17)  THEN
            CALL IMCTFR(M,NFSD,NIVEAU,IMPRE)
         ELSE IF ( ITYP .EQ. 18) THEN
            CALL IMTYNO(M,NFSD,NIVEAU,IMPRE)
         END IF
         CLOSE (ABS(NFSD))
         IF (.NOT. ITEST) THEN
           CLOSE (38)
           CALL LIBCOM('IMPRIMANTE -1')
         ENDIF
         IPASS = 1
         GOTO 10
C
C
C 220 FORMAT(' %% ERROR IMAGEW : RESPONSE INCORRECT '/)                 #GB
C 130 FORMAT(/' -- PRINT    =-=  END   ?'/4X,'-',13X,'---')             #GB
C1000 FORMAT(1X,16('*')/' EXECUTING IM''D.S.'''/1X,16('*')/)            #GB
C1002 FORMAT(' -- NAME OF THE FILE STORING THE D.S. ? ')                #GB
C1003 FORMAT(' -- PRINT PARAMETER ? ')                                  #GB
C1004 FORMAT(' -- DIRECT ACCESS FILE (YES-NO) ? ')                      #GB
C1014 FORMAT(' -- LENGHT OF THE PAGE ? ')                               #GB
C1005 FORMAT(' %% ERROR IMAGXX : D.S. ',A,' NOT AVAILABLE')             #GB
C1006 FORMAT(' -- SCREEN OUTPUT (YES-NO) ? ')                           #GB
C1007 FORMAT(' -- NAME OF THE OUTPUT FILE ? ')                          #GB
C1008 FORMAT(' **THE NUMBER OF D.O.F. PER NODE IS VARIABLE '/           #GB
C    +       ' -- NAME OF THE D.S. MAIL ? ')                            #GB
C
  220 FORMAT(' %% ERREUR IMAGEW : REPONSE INCORRECTE '/)                #F
  130 FORMAT(/' -- IMPRESSION  =-=  FIN   ?'/4X,'-',16X,'-')            #F
 1000 FORMAT(1X,14('*')/' APPEL DE IM''SD'' '/1X,14('*')/)              #F
 1002 FORMAT(' -- NOM DU FICHIER CONTENANT LA S.D. ? ')                 #F
 1003 FORMAT(' -- PARAMETRE D''IMPRESSION ? ')                          #F
 1004 FORMAT(' -- FICHIER ACCES DIRECT (OUI-NON) ? ')                   #F
 1014 FORMAT(' -- LONGUEUR D''UNE PAGE ? ')                             #F
 1005 FORMAT(' %% ERREUR IMAGXX : LA S.D. ',A,' N''EST PAS PROGRAMMEE') #F
 1006 FORMAT(' -- SORTIE SUR ECRAN (OUI-NON) ? ')                       #F
 1007 FORMAT(' -- NOM DU FICHIER D''ECRITURE ? ')                       #F
 1008 FORMAT(' ** LE NOMBRE DE D.L. PAR NOEUDS EST VARIABLE ** '/       #F
     +       ' -- NOM DE LA S.D. MAIL ? ')                              #F
C
      END

