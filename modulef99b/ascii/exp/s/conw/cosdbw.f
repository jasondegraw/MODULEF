      SUBROUTINE COSDBW(M,DM,VALCLR,VALCLD)
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   APPEL DE COSDB , COSNOB OU COSMCB
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      COMMON/UNITES/LECTEW,IMPRIM,FILUNI(30)
      COMMON/COMCOU/NCOU,IACOU,LCOU,NPAR(3)
      CHARACTER*72 NOMFIC,NOMPRO*20
      DIMENSION M(*),U0(10000),U1(10000)
      DOUBLE PRECISION DM,VALCLD,DU0(10000),DU1(10000)
      LOGICAL FONINT
      EXTERNAL VALCLR,VALCLD
C
  100 FORMAT(1X,15('*')/' APPEL COSDB , COSNOB OU COSMCB :',
     +                  ' ( CREATION S.D. B )'/1X,15('*')/)
  110 FORMAT(' %% REPONSE INCORRECTE')
  130 FORMAT(/' -- CREATION DU DATA  =-=  EXECUTION MODULE (DATA ',
     +       'EXISTANT)  =-=  FIN  =-=  ?'/4X,'-',22X,'-',38X,'-',/)
  140 FORMAT(' -- NOM DU FICHIER CONTENANT LES DONNEES ? ')
  210 FORMAT(' %% ERREUR COSDBW : NVEC = ',I6,' AU LIEU DE 1 OU 2 ')
  300 FORMAT(' -- PARAMETRE D''IMPRESSION DE LA SD ? ')
C
      WRITE (IMPRIM,100)
      FONINT = .FALSE.
C
    1 CONTINUE
      WRITE (IMPRIM,130)
      CALL LIBMAJ(NOMPRO)
C ------  CREER LE FICHIER DES DONNEES  ------
      IF ( NOMPRO(1:1) .EQ. 'C' ) THEN
         CALL CNVSDB(M,NOMFIC)
C ------  CE FICHIER EXISTE DEJA  ------
      ELSE IF ( NOMPRO(1:1) .EQ. 'E' ) THEN
    2     WRITE (IMPRIM,140)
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
         CALL LIBENT(NIBS)
         NFBS = 27
         CALL TRUNIT (NFBS)
         CALL OUVRIS(NFBS,NOMFIC,'UNFORMATTED',0)
         CALL LIBENT(ICONST)
         IF ( ICONST .EQ. 1 ) THEN
C           ------   APPEL DE COSDB  ------
            CALL LIBENT(NOE)
            CALL LIBENT(ND)
            CALL LIBENT(NVEC)
            CALL LIBRSP(VAL)
            NTDL = NOE * ND
            DO 10 J=1,NTDL
               U0(J) = VAL
   10       CONTINUE
            IF ( NVEC .EQ. 2 ) THEN
               CALL LIBRSP(VAL)
               DO 11 J=1,NTDL
                  U1(J) = VAL
   11          CONTINUE
            ELSE IF ( NVEC .NE. 1 ) THEN
              WRITE (IMPRIM,210) NVEC
              STOP
            END IF
            CALL LIBENT(NPROV)
            NTAB = 0
            IF ( NPROV .EQ. 1 ) THEN
               CALL COSDB(M,NVEC,U0,U1,NTDL,ND,NFBS,NIBS,NTAB)
            ELSE IF ( NPROV .EQ. 2 ) THEN
               DO 12 J=1,NTDL
                  DU0(J) = DBLE( U0(J) )
   12          CONTINUE
               IF ( NVEC .EQ. 2 ) THEN
                  DO 13 J=1,NTDL
                     DU1(J) = DBLE( U1(J) )
   13             CONTINUE
               END IF
               NVEC = - NVEC
               CALL COSDB(M,NVEC,DU0,DU1,2*NTDL,ND,NFBS,NIBS,NTAB)
            END IF
            IF ( IMPRE .NE. 0 ) CALL IMB(M,NFBS,NIBS,IMPRE)
         ELSEIF (ICONST .EQ. 2) THEN
C           ------   APPEL DE COSNOB  ------
            CALL LIBENT(ND)
            CALL LIBENT(NVEC)
            CALL LIBCAR(NOMFIC)
            NFNOPO = 10
            CALL LIBENT(NINOPO)
            CALL TRUNIT (NFNOPO)
            CALL OUVRIS(NFNOPO,NOMFIC,'OLD,UNFORMATTED',0)
            CALL LIBENT(NPROV)
            NTAB = 0
            CALL LIBENT(IFONC)
            IF ( IFONC .NE. 0 ) THEN
               FONINT = .TRUE.
               CALL LIBENT(LCOU)
               CALL FONINI(M,500+100*LCOU,ICODE)
               IACOU = 0
               NCOU  = ICHAR4(':COU')
               CALL READRE(1,':COU',IACOU,LCOU,M,IRET)
               CALL FONDEN(M,M(IACOU),LCOU,ICODE)
               IF ( ICODE .NE. 0 ) STOP
            END IF
            CALL COSNOB(M,M,NFNOPO,NINOPO,NVEC,U0,U1,DU0,DU1,ND,
     +                  NFBS,NIBS,NTAB,FONINT,VALCLR,VALCLD)
            CLOSE(NFNOPO)
            IF ( IMPRE .NE. 0 ) CALL IMB(M,NFBS,NIBS,IMPRE)
         ELSE
C    ------APPEL DE COSMCB------
           CALL LIBENT (NVEC)
           CALL LIBCAR (NOMFIC)
           NFMAIL = 11
           CALL LIBENT (NIMAIL)
           CALL TRUNIT (NFMAIL)
           CALL OUVRIS (NFMAIL,NOMFIC,'OLD,UNFORMATTED',0)
           CALL LIBCAR (NOMFIC)
           NFCOOR = 12
           CALL LIBENT (NICOOR)
           CALL TRUNIT (NFCOOR)
           CALL OUVRIS (NFCOOR,NOMFIC,'OLD,UNFORMATTED',0)
           NTAB = 0
           CALL LIBENT (IFONC)
           IF ( IFONC .NE. 0 ) THEN
              FONINT = .TRUE.
              CALL LIBENT (LCOU)
              CALL FONINI (M,500+100*LCOU,ICODE)
              IACOU = 0
              NCOU = ICHAR4(':COU')
              CALL READRE (1,':COU',IACOU,LCOU,M,IRET)
              CALL FONDEN (M,M(IACOU),LCOU,ICODE)
              IF ( ICODE .NE. 0) STOP
           END IF
           CALL COSMCB (M,M,M,NFMAIL,NIMAIL,NFCOOR,NICOOR,NVEC,
     +          NFBS,NIBS,NTAB,FONINT,VALCLR,VALCLD,U0,U1,DU0,DU1)
           CLOSE (NFMAIL)
           CLOSE (NFCOOR)
         ENDIF
         CLOSE(NFDATA)
         CLOSE(NFBS)
         CALL LIBCOM('RETOUR')
      ELSE IF ( NOMPRO(1:1) .EQ. 'F' ) THEN
         RETURN
      ELSE
         WRITE (IMPRIM,110)
         GO TO 1
      END IF
      GO TO 1
      END
