      SUBROUTINE OUVRIR(UNIT,FILE,SPEC,RECLEN,IOSTAT)
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT :
C     OUVRIR UN FICHIER   (OPEN)
C     APRES UN APPEL A OUVRIR, TESTER IOSTAT (SINON APPELER OUVRIS)
C
C     LES CONVENTIONS SONT CELLES DE LA NORME FORTRAN 77, A PART
C     L'EXTENSION SUIVANTE : SI SPEC CONTIENT 'OLD' ET 'DIRECT',
C     ET SI RECL=0, ALORS LE FICHIER EST OUVERT AVEC LA LONGUEUR
C     D'ENREGISTREMENT DONNEE LORS DE SA CREATION
C
C PARAMETRES D'ENTREE :
C     UNIT   : NUMERO D'UNITE DU FICHIER
C     FILE   : NOM DU FICHIER
C              SI FILE=' ', OPEN SANS SPECIFIEUR FILE=...
C     SPEC   : LISTE DE SPECIFIEURS   (EX: 'OLD,DIRECT,UNFORMATTED')
C     RECLEN : LONGUEUR D'UN ENREGISTREMENT
C              SI RECL=0, OPEN SANS SPECIFIEUR RECL=..., VARIABLE FORM.
C              SI RECL.NE.0 OPEN IN FIXED FORMAT
C     MAXRCS : NUMERO MAXIMUM D'ENREGISTREMENT POUR LE FICHIER
C              CREE EN ACCES DIRECT.
C
C PARAMETRES DE SORTIE :
C     IOSTAT : CODE D'ETAT DU SYSTEME D'ENTREES/SORTIES
C              IOSTAT = 0 SI AUCUNE ERREUR N'EST SURVENUE
C
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : P. LAUG - INRIA - MARS 86
C----------------------------------------------------------------------+
COGS UPDATE BY: G. SERIANI - OGS - TRIESTE (ITALY)  SEPTEMBER 1988
COGS UPDATED VERSION FOR:    IBM - VM/CMS
C+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      IMPLICIT INTEGER (A-Z)
      INTEGER  T2(10)
      CHARACTER*(*) FILE,SPEC
      CHARACTER*11  SP,TSP(4),T1(10),  NOMFIC*80
      CHARACTER*21  FILEID, CMSFID
      CHARACTER     CAR*1, DDU*2, RECFM*4, FNAME*8, FTYPE*8, FMODE*2
      COMMON / COMDIR / MLON(0:99), MPGE(0:99), MPGD(0:99)
      LOGICAL OP
      COMMON /IO$KTR/ KLOSE
      SAVE /IO$KTR/
*
      DATA T1  /'OLD', 'NEW', 'SCRATCH', 'UNKNOWN', 'SEQUENTIAL',
     &   'DIRECT', 'FORMATTED', 'UNFORMATTED', 'NULL', 'ZERO'/
      DATA T2 /1, 1, 1, 1, 2, 2, 3, 3, 4, 4/
 1000 FORMAT (/' OUVRIR : OUVERTURE DU FICHIER :'/1X,A/
     &   4(1X,A)/' UNIT =',I12,'   RECL =',I12/)
 2000 FORMAT (/' OUVRIR : ERREUR A L''OUVERTURE DU FICHIER :'/1X,A/
     &   4(1X,A)/' UNIT =',I6,'   RECL =',I6,'   IOSTAT =',I6,
     &           '  CMSRC =',I6/)
 3000 FORMAT (/' OUVRIR : ERREUR DANS LA LISTE DE SPECIFIEURS : ',A/)
*
      CONS = IINFO('CONSOLE')
      STDERR = IINFO('CONSOLE')
      IF(KLOSE.EQ.0) THEN
*        CLOSE ALL FILE AT THE BEGINNING
         DO  5 ,I=10,99
5           CLOSE(UNIT=I)
*
         KLOSE = 1
         ENDIF
C
C 1ERE PHASE : ON MET LES SPECIFIEURS DE SPEC DANS LA TABLE TSP
C -------------------------------------------------------------
      DO 10 I = 1,4
   10 TSP(I) = ' '
C
C BOUCLE SUR LA LISTE DE SPECIFIEURS
      IF (SPEC .EQ. ' ') GOTO 700
      ISP = 0
      SP  = ' '
      DO 500 ISPEC = 1,LEN(SPEC)
         CAR = SPEC(ISPEC:ISPEC)
C
C SI ON A UN BLANC, ON L'IGNORE
         IF (CAR .EQ. ' ') GOTO 500
C
C SI ON A UN CARACTERE QUI N'EST NI BLANC NI VIRGULE,
C ON L'EMPILE DANS SP
         IF (CAR .NE. ',') THEN
            ISP = ISP + 1
            IF (ISP.GT.11) GOTO 900
            SP(ISP:ISP) = CAR
            GOTO 500
         END IF
C
C SI ON A UNE VIRGULE, ON CHERCHE SP DANS T1
         DO 100 I = 1,10
            IF (SP .EQ. T1(I)) THEN
               IT = I
               GOTO 110
            END IF
  100    CONTINUE
         GOTO 900
  110    I = T2(IT)
         IF (TSP(I) .NE. ' ') GOTO 900
         TSP(I) = SP
         ISP = 0
         SP  = ' '
  500 CONTINUE
C
C APRES LA BOUCLE, IL FAUT ENCORE CHERCHER SP DANS T1
      DO 200 I = 1,10
         IF (SP .EQ. T1(I)) THEN
            IT = I
            GOTO 210
         END IF
  200 CONTINUE
      GOTO 900
  210 I = T2(IT)
      IF (TSP(I) .NE. ' ') GOTO 900
      TSP(I) = SP
C
C VALEURS PAR DEFAULT
  700 IF (TSP(1) .EQ. ' ') TSP(1) = 'UNKNOWN'
      IF (TSP(2) .EQ. ' ') TSP(2) = 'SEQUENTIAL'
      IF (TSP(3) .EQ. ' ') THEN
         IF (TSP(2) .EQ. 'SEQUENTIAL') THEN
            TSP(3) = 'FORMATTED'
         ELSE
            TSP(3) = 'UNFORMATTED'
         END IF
      END IF
      IF (TSP(4) .EQ. ' ') TSP(4) = 'NULL'
C
C 2EME PHASE : ON OUVRE LE FICHIER EN FONCTION DE LA TABLE TSP
C ------------------------------------------------------------
C
C VERSION IBM-VM/CMS SEULEMENT :
C
      NOMFIC = FILE
C
C IMPRESSION
      IF (IINFO('BAVARD').GT.6)
     &   WRITE (IINFO('I'),1000) NOMFIC,TSP,UNIT,RECL
C...................
      RECFM = 'U'
      RECL  = RECLEN
      LRECL = RECLEN
      MAXRCS = MPGD(UNIT)
      XTENT = 0
      IF (NOMFIC .EQ. ' ') THEN
          WRITE(DDU,'(I2.2)')  UNIT
          FILEID = CMSFID('MEF'//DDU//' FILE A2')
          IF (TSP(1) .EQ. 'SCRATCH') THEN
             FILEID = ' '
             GO TO 300
             ENDIF
      ELSE
          FILEID = CMSFID(NOMFIC)
          ENDIF
*
      INQUIRE(FILE=FILEID,OPENED=OP)
      IF (OP) THEN
         IOSTAT = -1000
           WRITE(CONS,*)
     .     'Error:  file   '//FILEID(2:)//'  already connected'
         CALL TILT
         STOP 'SUBROUTINE OUVRIR'
         ENDIF
*
300   FILE = FILEID
*
      FNAME = FILEID( 2: 9)
      FTYPE = FILEID(11:18)
      FMODE = FILEID(20:21)
*
      IF(TSP(1).EQ.'UNKNOWN') THEN
*        CHECK FOR EXISTING FILE
         CALL QUIET('ESTATE '//FILEID(2:),CMSRC)
         IF(CMSRC.EQ.0) THEN
           TSP(1) = 'OLD'
         ELSE
           TSP(1) = 'NEW'
           ENDIF
         ENDIF
      IF(TSP(1).EQ.'NEW'.OR.TSP(1).EQ.'SCRATCH') THEN
         IF(TSP(2).EQ.'DIRECT') THEN
            RECFM = 'F'
            XTENT = MAXRCS
            IF(RECL.EQ.0) RECL = 80
            LRECL = RECL
            IF(XTENT.EQ.0) THEN
               WRITE(CONS,*)
     .              'Creation of the DIRECT access file:  '//FILEID(2:)
               WRITE(CONS,*) 'give me the total number of records:'
               READ(CONS,*)  XTENT
               ENDIF
         ELSEIF(TSP(2).EQ.'SEQUENTIAL') THEN
            IF(RECL.EQ.0) THEN
               RECFM = 'U'
               LRECL = 32756
            ELSE
               RECFM = 'V'
               LRECL = RECL
               ENDIF
            RECL  = 0
            IF(TSP(3).EQ.'UNFORMATTED') RECFM = 'VS'
            ENDIF
         IF(TSP(1).EQ.'SCRATCH') GO TO 800
*
*        CHECK FOR EXISTING FILE
         CALL QUIET('ESTATE '//FILEID(2:),CMSRC)
         IF(CMSRC.EQ.0) THEN
*          RENAME THE EXISTING FILE
           CALL QUIET('ERASE  '//FNAME//' MEF$OLD  '//FMODE,CMSRC)
           CALL QUIET('RENAME '//FILEID(2:)//' '//
     .                           FNAME//' MEF$OLD  '//FMODE,CMSRC)
           IF(CMSRC.NE.0) THEN
              WRITE(CONS,*)
     .        ' Error renaming file  '//FILEID(2:)//'  - RC=',CMSRC
              CALL TILT
           ELSE
              WRITE(CONS,'(A)')
     .        ' Old file   '//FILEID(2:)//' - renamed   '//
     .        FNAME//' MEF$OLD  '//FMODE
              ENDIF
           ENDIF
      ELSEIF(TSP(1).EQ.'OLD') THEN
         CALL QUIET('ESTATE '//FILEID(2:),CMSRC)
         IF(CMSRC.EQ.0) THEN
*          GET FILE ALLOCATION
           CALL QALLOC(FILEID(2:),RECFM,RECL,NRECS,NBLOKS,CMSRC)
*
           IF(TSP(2).EQ.'DIRECT') THEN
             LRECL = RECL
             XTENT = NRECS
*
*            NO ERR.MESSAGE WHEN PASSING EOF FOR DIRECT FILES
             CALL ERRSET(232,0,-1)
           ELSEIF(TSP(2).EQ.'SEQUENTIAL') THEN
             RECFM = 'U'
             LRECL = 32756
             RECL  = 0
             IF(TSP(3).EQ.'UNFORMATTED') RECFM = 'VS'
             ENDIF
           GOTO 800
         ELSEIF(CMSRC.EQ.28) THEN
           WRITE(CONS,*)
     .     ' File  '//FILEID(2:)//'  not found - RC=',CMSRC
         ELSEIF(CMSRC.EQ.24) THEN
           WRITE(CONS,*)
     .     'Invalid mode '//FMODE//'  or  Invalid parameter'
         ELSEIF(CMSRC.EQ.20) THEN
           WRITE(CONS,*)
     .     'Invalid characters in fileid '//FILEID(2:)//' - RC=',CMSRC
         ELSEIF(CMSRC.EQ.36) THEN
           WRITE(CONS,*)
     .     'Disk  '//FILEID(20:20)//'  not accessed - RC=',CMSRC
         ELSE
           WRITE(CONS,*)
     .     'Error in checking file '//FILEID(2:)//'  - RC=',CMSRC
           ENDIF
         CALL TILT
         STOP 'SUBROUTINE OUVRIR'
         ENDIF
 800  CONTINUE
C
****  WRITE(*,*) 'OUVRIR> FILEID   ',FILEID
****  WRITE(*,*) '        RECFM ',RECFM
****  WRITE(*,*) '        LRECL ',LRECL,
**** .           '        MAXREC ',XTENT
      CALL CMSFOP(UNIT,FILEID,RECFM,LRECL,XTENT,CMSRC)
C
C ERREUR CMS
      IF (CMSRC.NE.0) THEN
         WRITE (STDERR,2000) FILEID(2:),TSP,UNIT,RECL,CMSRC
CCC      SI POSSIBLE, IMPRIMER ICI EN CLAIR LE MESSAGE D'ERREUR
CCC      CORRESPONDANT A IOSTAT :
CCC      CALL COM_ERR_(IOSTAT,CMSRC, 'OUVRIR')
         IOSTAT = CMSRC*1000
         CALL TILT
         STOP 'SUBROUTINE OUVRIR'
      END IF
C
C OUVERTURE AVEC NOMFIC = ' ' ET RECL = 0
      IF (NOMFIC .EQ. ' ') THEN
       IF (RECL .EQ. 0) THEN
        IF (TSP(1) .EQ. 'SCRATCH') THEN
          IF (TSP(3) .EQ. 'FORMATTED') THEN
             OPEN (UNIT=UNIT, IOSTAT=IOSTAT, STATUS=TSP(1),
     &       ACCESS=TSP(2), FORM='FORMATTED', BLANK=TSP(4))
          ELSE
             OPEN (UNIT=UNIT, IOSTAT=IOSTAT, STATUS=TSP(1),
     &       ACCESS=TSP(2), FORM='UNFORMATTED')
          END IF
        ELSE
          IF (TSP(3) .EQ. 'FORMATTED') THEN
           OPEN (UNIT=UNIT, IOSTAT=IOSTAT, FILE=FILEID, STATUS=TSP(1),
     &     ACCESS=TSP(2), FORM='FORMATTED', BLANK=TSP(4))
          ELSE
           OPEN (UNIT=UNIT, IOSTAT=IOSTAT, FILE=FILEID, STATUS=TSP(1),
     &     ACCESS=TSP(2), FORM='UNFORMATTED')
          END IF
        END IF
C
C OUVERTURE AVEC NOMFIC = ' ' ET RECL /= 0
       ELSE
        IF (TSP(1) .EQ. 'SCRATCH') THEN
           IF (TSP(3) .EQ. 'FORMATTED') THEN
            OPEN (UNIT=UNIT, IOSTAT=IOSTAT, STATUS=TSP(1),
     &      ACCESS='DIRECT', FORM='FORMATTED', RECL=RECL, BLANK=TSP(4))
           ELSE
            OPEN (UNIT=UNIT, IOSTAT=IOSTAT, STATUS=TSP(1),
     &      ACCESS='DIRECT', FORM='UNFORMATTED', RECL=RECL)
           END IF
        ELSE
           IF (TSP(3) .EQ. 'FORMATTED') THEN
            OPEN (UNIT=UNIT, IOSTAT=IOSTAT, FILE=FILEID, STATUS=TSP(1),
     &      ACCESS='DIRECT', FORM='FORMATTED', RECL=RECL, BLANK=TSP(4))
           ELSE
            OPEN (UNIT=UNIT, IOSTAT=IOSTAT, FILE=FILEID, STATUS=TSP(1),
     &      ACCESS='DIRECT', FORM='UNFORMATTED', RECL=RECL)
           END IF
        END IF
       END IF
C
C OUVERTURE AVEC NOMFIC /= ' ' ET RECL = 0
      ELSE
       IF (RECL .EQ. 0) THEN
        IF (TSP(3) .EQ. 'FORMATTED') THEN
         OPEN (UNIT=UNIT, IOSTAT=IOSTAT, FILE=FILEID, STATUS=TSP(1),
     &   ACCESS=TSP(2), FORM='FORMATTED', BLANK=TSP(4))
        ELSE
         OPEN (UNIT=UNIT, IOSTAT=IOSTAT, FILE=FILEID, STATUS=TSP(1),
     &   ACCESS=TSP(2), FORM='UNFORMATTED')
        END IF
C
C OUVERTURE AVEC NOMFIC /= ' ' ET RECL /= 0
       ELSE
        IF (TSP(3) .EQ. 'FORMATTED') THEN
         OPEN (UNIT=UNIT, IOSTAT=IOSTAT, FILE=FILEID, STATUS=TSP(1),
     &   ACCESS='DIRECT', FORM='FORMATTED', RECL=RECL, BLANK=TSP(4))
        ELSE
         OPEN (UNIT=UNIT, IOSTAT=IOSTAT, FILE=FILEID, STATUS=TSP(1),
     &   ACCESS='DIRECT', FORM='UNFORMATTED', RECL=RECL)
        END IF
       END IF
      END IF
C
C ERREUR A L'OUVERTURE
      IF (IOSTAT.NE.0) THEN
         WRITE (STDERR,2000) FILEID(2:),TSP,UNIT,RECL,IOSTAT
CCC      SI POSSIBLE, IMPRIMER ICI EN CLAIR LE MESSAGE D'ERREUR
CCC      CORRESPONDANT A IOSTAT :
CCC      CALL COM_ERR_(IOSTAT,CMSRC, 'OUVRIR')
      END IF
      RETURN
C
C ERREUR DANS LES SPECIFIATIONS
C EVITER CALL ARRET(XX), QUI CREERAIT UN CIRCUIT AVEC LA BIBLI. UTIL
  900 WRITE (STDERR,3000) SPEC
      IOSTAT = -1
      END
