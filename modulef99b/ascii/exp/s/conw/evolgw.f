      SUBROUTINE EVOLGW(M,DM,TEMPS)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  APPEL DE EVOLGE
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      COMMON/UNITES/LECTEW,IMPRIM,FILUNI(30)
      COMMON/EVOLIN/IFON
      CHARACTER*72 NOMFIC,OUINON*4,NOMPRO*20
      LOGICAL ITEST,ISORT
      DIMENSION M(*)
      DOUBLE PRECISION VAL,DM(*)
      LOGICAL FONINT
      EXTERNAL TEMPS
C
  100 FORMAT(1X,60('*')/' APPEL DE LA RESOLUTION',
     + ' TRANSITOIRE D''UN PROBLEME PARABOLIQUE '/1X,60('*')/)
  110 FORMAT(' %% REPONSE INCORRECTE')
  130 FORMAT(/' -- CREATION DU DATA  =-=  EXECUTION MODULE (DATA ',
     +       'EXISTANT)  =-=  FIN  =-=  ?'/4X,'-',22X,'-',38X,'-',/)
  140 FORMAT(' -- NOM DU FICHIER CONTENANT LES DONNEES ? ')
  300 FORMAT(' -- PARAMETRE D''IMPRESSION POUR L''EXECUTION ? ')
C
      WRITE (IMPRIM,100)
      FONINT = .FALSE.
C
    1 CONTINUE
      WRITE (IMPRIM,130)
      CALL LIBMAJ(NOMPRO)
C     ------  CREER LE FICHIER DES DONNEES  ------
      IF ( NOMPRO(1:1) .EQ. 'C' ) THEN
         CALL CNVEVG(M,NOMFIC)
C     ------  CE FICHIER EXISTE DEJA  ------
      ELSE IF ( NOMPRO(1:1) .EQ. 'E' ) THEN
    2    WRITE (IMPRIM,140)
         CALL LIBCAR(NOMFIC)
         NFDATA = 37
         CALL TRUNIT (NFDATA)
         CALL OUVRIR(NFDATA,NOMFIC,'OLD',0,IOSTAT)
         IF (IOSTAT.NE.0) GOTO 2
         WRITE (IMPRIM,300)
         CALL LIBENT(IMPRE)
         CALL BAVARD(IMPRE)
         CALL LECTEU(NFDATA)
C
C        LECTURE SUR 37 DES DONNEES
C        --------------------------
         CALL LIBCAR(NOMFIC)
         NFMUAM = 17
         CALL LIBENT(NIMUAM)
         CALL TRUNIT (NFMUAM)
         CALL OUVRIS(NFMUAM,NOMFIC,'OLD,UNFORMATTED',0)
         CALL LIBCAR(NOMFIC)
         NFMUAK = 18
         CALL LIBENT(NIMUAK)
         CALL TRUNIT (NFMUAK)
         CALL OUVRIS(NFMUAK,NOMFIC,'OLD,UNFORMATTED',0)
         CALL LIBCAR(NOMFIC)
         NFB0 = 26
         CALL LIBENT(NIB0)
         CALL TRUNIT (NFB0)
         CALL OUVRIS(NFB0,NOMFIC,'OLD,UNFORMATTED',0)
         CALL LIBCAR(NOMFIC)
         NFBF = 27
         CALL LIBENT(NIBF)
         CALL TRUNIT (NFBF)
         CALL OUVRIS(NFBF,NOMFIC,'OLD,UNFORMATTED',0)
         CALL LIBENT(IETEMP)
C     ---  LA FUNCTION TEMPS :
         IF ( IETEMP .EQ. 1 ) THEN
            CALL FONINI(M,100,ICODE)
            CALL FONDES(M,IFON,ICODE)
            FONINT = .TRUE.
         END IF
C
         CALL LIBENT(ND)
         NFNDL1 = 0
         NINDL1 = 0
         IF ( ND .EQ. 0 ) THEN
            CALL LIBCAR(NOMFIC)
            NFNDL1 = 33
            CALL LIBENT(NINDL1)
            CALL TRUNIT (NFNDL1)
            CALL OUVRIS(NFNDL1,NOMFIC,'OLD,UNFORMATTED',0)
         END IF
         NFBDCL = 0
         NIBDCL = 0
         CALL LIBENT(IEBDCL)
         IF ( IEBDCL .EQ. 1 ) THEN
            CALL LIBCAR(NOMFIC)
            NFBDCL  = 16
            CALL LIBENT(NIBDCL)
            CALL TRUNIT (NFBDCL)
            CALL OUVRIS(NFBDCL,NOMFIC,'OLD,UNFORMATTED',0)
         END IF
C
         CALL LIBCAR(NOMFIC)
         NFBS  = 28
         CALL LIBENT(NIBS)
         CALL TRUNIT (NFBS)
         CALL OUVRIS(NFBS,NOMFIC,'UNFORMATTED',0)
C
         CALL LIBENT(NFBA)
         IF ( NFBA .NE. 0 ) THEN
            CALL LIBCAR(NOMFIC)
            CALL LIBENT(NFBA)
            CALL TRUNIT (NFBA)
            CALL OUVRIS(NFBA,NOMFIC,'UNFORMATTED',0)
         END IF
C
         CALL LECTU2(2,T0,TMAX)
C
C       APPEL DU MODULE EVOLGE
C       ----------------------
          DELTAT =  ( TMAX - T0 ) / 100.
          HMIN   =  DELTAT / 20.
          NMAX   =  ( TMAX - T0 ) / 5.
          IF ( NMAX .EQ. 0 ) THEN
             HMAX = ( TMAX - T0 ) / 5.
          ELSE
             HMAX   =  NMAX
          END IF
          ERRLOC =  0.05
C
         CALL EVOLGE(M,M,DELTAT,T0,IEBDCL,HMIN,HMAX,ERRLOC,
     +               NFNDL1,NINDL1,NFMUAM,NIMUAM,NFMUAK,NIMUAK,
     +               NFBF,NIBF,NFB0,NIB0,NFBDCL,NIBDCL,NFBA,
     +               NFBS,NIBS,TMAX,FONINT,TEMPS)
         CLOSE(NFDATA)
         IF ( ND .EQ. 0 ) CLOSE(NFNDL1)
         IF ( IEBDCL .EQ. 1 ) CLOSE(NFBDCL)
         CLOSE(NFBS)
         CLOSE(NFMUAM)
         CLOSE(NFMUAK)
         CLOSE(NFB0)
         CLOSE(NFBF)
         IF ( NFBA .NE. 0 ) CLOSE(NFBA)
         CALL LIBCOM('RETOUR')
      ELSE IF ( NOMPRO(1:1) .EQ. 'F' ) THEN
         RETURN
      ELSE
         WRITE (IMPRIM,110)
      END IF
      GO TO 1
      END
