      SUBROUTINE REFE07(M,NR,*)
C ======================================================================
C BUT : INTERACTIF MENU 'AFFECTER REFERENCE'
C ======================================================================
C PROGRAMMEUR : ARDESHIR GOLGOLAB INRIA MAI 1988
C ======================================================================
C
C ============================================
      LOGICAL ROTATE,REMPLI,ZOOM,ROTVS,ROTVP,GROUPE,LSTERE,TRCCUT,MIXT
     +, SUSGRA
      INTEGER SGNOBS
      COMMON/COMREF/IOPTRA(6),IALSPO,INAFFE,INFFF,INAF1,INAFF,IADIST,
     + IADRES,OBSS(3),PVUU(3),IVERTC,SHRINK,ANGLEH,ANGLEV,ROTATE,
     + REMPLI,ZOOM,XZOOM(4),ALPHAC,BETAC,ISELFA(11),ROTVS(5),ROTVP(5),
     + IAPNFA,KREF,GROUPE,NBCOGR,NCOLOR,LSTERE,EQCUT(0:4),TRCCUT,
     + IALACU,IACUTA,MIXT,SGNOBS,NAC,NBRVOL,NBFFRO,ISELFR(11),IPELEM,
     + SPEED,IALSSD,ISELSD(6),SUSGRA,VB(3),IPNB,IFACB,CRINF,VBIDON(100)
C ==========================================
C
      INTEGER M(*)
      CHARACTER*20 ITEM,CHOIX,CODE,CCODE,CAR*1,BUFFER*100
      LOGICAL ETAT,INQITE,SEEITE,FLAG3
C
      PARAMETER ( MAXGRP = 200 )
      COMMON/COMGRP/COORGX(MAXGRP),COORGY(MAXGRP),IREFGR(MAXGRP),
     +              ITYPGR(MAXGRP)
C
C
  100 FORMAT(' > ',I3,' COMMANDES GROUPEES EN MEMOIRE')
  104 FORMAT(' > NUMERO DE REFERENCE EN COURS :',I4)
  106 FORMAT(' > ',I3,' COMMANDES ENREGISTREES.')
  108 FORMAT(' > TOTAL DE ',I3,' ERREURS')
  110 FORMAT(' > PILE SATUREE')
C
C      CALL ADDARB(1,'AFFECTER REFERENCE')
C
 500  CONTINUE
      CALL AFFMEN('AFFECTER REFERENCE...')
      CALL AFFMEN('MENU REFERENCE')
C
      IF ( GROUPE ) THEN
         CALL ALLCOD(2,'GRP')
         BUFFER = ' '
         WRITE(BUFFER,100) NBCOGR
         CALL REFECO(BUFFER)
      ENDIF
C
    1 CALL RACTIV('M',1)
      CALL RACTIV('M',2)
      CALL DACTIV('G',1)
C
      CALL GETABS(X,Y,NUFEG,NUFEN,CHOIX,CODE,NUCHOI,ITEARB,CAR)
      CALL HELP(CAR,'REFEXX',CHOIX,*1)
      ITEM = CHOIX
      CCODE = CODE 
C     CE FLAG A ETE RAJOUTER PAR SALTEL POUR FAIRE UN GOTO 3 
C     DE L'EXTERIEUR DU IF
C     C'EST LA  CORRECTION D'UN BUG QUI FAIT PLANTER LA KSR
      FLAG3=.FALSE.
C ==========
3333  CONTINUE
      IF ( NUFEN .EQ. 1 .OR. FLAG3 ) THEN
C         
    2    CONTINUE
        IF(.NOT.FLAG3)THEN
         IF ( CODE .EQ. 'RAF' ) THEN
            CALL ALLOFF(1)
            CALL ALLCOD(1,'RAF')
            CALL MESAG0('DESSIN DE REFEXX','RAFRAICHIS TOI',M)
            CALL ETECOD(1,'RAF')
            GOTO 1
         ELSE IF ( CODE .EQ. 'INFO' ) THEN
            CALL ALLOFF(1)
            CALL ALLCOD(1,'INFO')
C            CALL REFECO(' >> APPLICATION NON INSTALLEE')
            CALL REFE19(NR)
            GOTO 1000
         ENDIF
        ENDIF
         IF ( ITEARB .EQ. 1 .AND..NOT.FLAG3  ) THEN
            GOTO 1
C
         ELSE IF ( ITEARB .GT. 1 .AND..NOT.FLAG3  ) THEN
            NR = ITEARB - 1
            RETURN 1
C
         ELSE IF ( .NOT. SEEITE('AFFECTER REFERENCE',ITEM)
     +             .AND..NOT.FLAG3  ) THEN
            CALL REFECO('>> REFE07: NON APPELABLE A PARTIR D''ICI')
            GOTO 1
         ELSE
            IF(FLAG3)GOTO 3
C           === CHOIX EFFECTUE ===
            ETAT =  INQITE(1,NUCHOI)
            IF ( ETAT ) THEN
               CALL ALLOFF(1)
C               CALL IMPOFF(1,NUCHOI)
               GOTO 1
            ELSE
               CALL ALLOFF(1)
               CALL ALLCOD(1,CODE)
            ENDIF
C
            CALL RACTIV('G',1)
C
    3       CALL GETABS(X,Y,NUFEG,NUFEN,ITEM,CODE,NUITEM,ITEARB,CAR)
            FLAG3=.FALSE.
            CALL HELP(CAR,'REFEXX',ITEM,*3)
C
            IF ( NUFEN .EQ. 1 ) THEN
               IF ( ITEARB .EQ. 0 ) THEN
                  CONTINUE
C
               ELSE IF ( ITEARB .EQ. 1 ) THEN
                  GOTO 3
               ELSE IF ( ITEARB .GT. 1 ) THEN
                  NR = ITEARB - 1
                  CALL ITEINI(1)
                  CALL ITEINI(2)
                  RETURN 1
               ENDIF
C
               CHOIX = ITEM
               CCODE = CODE
               NUCHOI = NUITEM
               GOTO 2
C           =======================================================
            ELSE IF ( NUFEG .EQ. 1 ) THEN
C
C              === POINTE GRAPHIQUE ====
               IF ( CCODE .EQ. 'RFPO' ) THEN
                  ITYPE = 1
               ELSE IF ( CCODE .EQ. 'RFAR' ) THEN
                  ITYPE = 2
               ELSE IF ( CCODE .EQ. 'RFFA' ) THEN
                  ITYPE = 3
               ELSE IF ( CCODE .EQ. 'RFEG' ) THEN
                  ITYPE = 4
               ELSE IF ( CCODE .EQ. 'RFSD' ) THEN
                  ITYPE = 5
               ELSE IF ( CCODE .EQ. 'RFT' ) THEN
                  ITYPE = 6
               ELSE
                  CALL BIP(2)
                  L = LENSTR(CHOIX)
                  PRINT*,'>>>ERREUR INTERNE: CHOIX = ''',CHOIX(1:L),''''
                  GOTO 3
               ENDIF
C
               IF ( GROUPE ) THEN
                  IF ( NBCOGR .EQ. MAXGRP ) THEN
                     CALL BIP(2)
                     CALL REFECO('>> PLUS DE PLACE POUR DE NOUVELLES'//
     +               ' COMMANDES')
                     GOTO 3
                  ENDIF
                  NBCOGR = NBCOGR + 1
                  COORGX(NBCOGR) = X
                  COORGY(NBCOGR) = Y
                  IREFGR(NBCOGR) = KREF
                  ITYPGR(NBCOGR) = ITYPE
C
               ELSE
                  CALL CHAREF(X,Y,ITYPE,KREF,IRET,M(IALSSD),M)
C
               ENDIF
C
               GOTO 3
C           ========================================================
            ELSE
C              === ON EST DANS LA FENETRE 2 ===
               IF ( CODE .EQ. 'GRP' ) THEN
                  CALL INVCOD(2,'GRP',GROUPE)
                  IF (GROUPE) THEN
                     BUFFER = ' '
                     WRITE(BUFFER,100) NBCOGR
                     CALL REFECO(BUFFER)
                  ENDIF
                  GOTO 3
C
               ELSE IF ( CODE .EQ. 'N' ) THEN
                  CALL ALLCOD(2,'N')
                  CALL EFFFEG(2)
                  CALL INPINT(2,'>> QUELLE REFERENCE ? ',KREF)
                  CALL EFFFEG(2)
                  CALL ETECOD(2,'N')
                  GOTO 3
C
               ELSE IF ( CODE .EQ. 'RAPL' ) THEN
                  BUFFER = ' '
                  WRITE(BUFFER,104) KREF
                  CALL REFECO(BUFFER)
                  GOTO 3
C
               ELSE IF ( CODE .EQ. 'Q' ) THEN
                  NR = 1
                  RETURN 1
C
               ELSE IF ( CODE .EQ. 'X' ) THEN
                  CALL ALLCOD(2,CODE)
                  IERR = 0
                  DO 50 I = 1 , NBCOGR
                     CALL CHAREF(COORGX(I),COORGY(I),ITYPGR(I),IREFGR(I)
     +                          ,IRET,M(IALSSD),M)
                     IF ( IRET .NE. 0 ) IERR = IERR + 1
   50             CONTINUE
                  IF ( IERR .NE. 0 )THEN
                     BUFFER =  ' '
                     WRITE(BUFFER,108) IERR
                     CALL REFECO(BUFFER)
                  ENDIF
                  NBCOGR = 0
                  CALL ETECOD(2,CODE)
                  GOTO 3
C
               ELSE IF ( CODE .EQ. 'ANN') THEN
                  NBCOGR = NBCOGR - 1
                  IF ( NBCOGR .LT. 0 ) NBCOGR = 0
                  GOTO 3
C
               ELSE IF ( CODE .EQ. 'DETC' ) THEN
                  IF ( NBCOGR .GT. 10 ) THEN
                     CALL BIP(1)
                     BUFFER = ' '
                     WRITE(BUFFER,106) NBCOGR
                     CALL REFECO(BUFFER)
                     CALL EFFFEG(2)
                     CALL INPTXT(2,'>> VOULEZ VOUS VRAIMENT TOUT '//
     +               'DETRUIRE ? ',CAR)
                     IF (CAR.EQ.'O'.OR.CAR.EQ.'O'.OR.CAR.EQ.'1') THEN
                        NBCOGR = 0
                     ENDIF
                     CALL EFFFEG(2)
                     GOTO 3
C
                  ELSE
                     NBCOGR = 0
                     GOTO 3
                  ENDIF
C
               ELSE
                  CALL REFECO('>> REFE07:1: NON APPELABLE')
                  GOTO 3
C
               ENDIF
C
C           ======
C
            ENDIF
C
C        ==============================================================
C
         ENDIF
C
C
      ELSE
C        === POINTE PREMIERE DANS LA FENETRE 2 ===
         IF ( CODE .EQ. 'GRP' ) THEN
            CALL INVCOD(2,'GRP',GROUPE)
            IF (GROUPE) THEN
               BUFFER = ' '
               WRITE(BUFFER,100) NBCOGR
               CALL REFECO(BUFFER)
            ENDIF
            GOTO 1
C
         ELSE IF ( CODE .EQ. 'N' ) THEN
            CALL ALLCOD(2,CODE)
            CALL EFFFEG(2)
            CALL INPINT(2,'>> QUELLE REFERENCE ? ',KREF)
            CALL EFFFEG(2)
            CALL ETECOD(2,CODE)
            GOTO 1
C
         ELSE IF ( CODE .EQ. 'RAP' ) THEN
            BUFFER = ' '
            WRITE(BUFFER,104) KREF
            CALL REFECO(BUFFER)
C           ON VA EN   3 
            FLAG3=.TRUE.
            GOTO 3333 
C
         ELSE IF ( CODE .EQ. 'Q' ) THEN
            NR = 1
            RETURN 1
C
         ELSE IF ( CODE .EQ. 'X' ) THEN
            CALL ALLCOD(2,CODE)
            IERR = 0
            DO 51 I = 1 , NBCOGR
               CALL CHAREF(COORGX(I),COORGY(I),ITYPGR(I),IREFGR(I)
     +                    ,IRET,M(IALSSD),M)
                  IF ( IRET .NE. 0 ) IERR = IERR + 1
   51       CONTINUE
            NBCOGR = 0
            IF ( IERR .NE. 0 ) THEN
               BUFFER =  ' '
               WRITE(BUFFER,108) IERR
               CALL REFECO(BUFFER)
            ENDIF
            CALL ETECOD(2,CODE)
            GOTO 1
C
         ELSE IF ( CODE .EQ. 'ANN') THEN
            NBCOGR = NBCOGR - 1
            IF ( NBCOGR .LT. 0 ) NBCOGR = 0
            GOTO 1
C
         ELSE IF ( CODE .EQ. 'DET' ) THEN
            IF ( NBCOGR .GT. 10 ) THEN
               CALL BIP(1)
               CALL EFFFEG(2)
               CALL INPTXT(2,'>> VOULEZ VOUS VRAIMENT TOUT DETRUIRE ? ',
     +                       CAR)
               IF (CAR.EQ.'O'.OR.CAR.EQ.'O'.OR.CAR.EQ.'1') THEN
                  NBCOGR = 0
               ENDIF
               CALL EFFFEG(2)
               GOTO 1
C
            ELSE
               NBCOGR = 0
               GOTO 1
            ENDIF
C
         ELSE
            CALL REFECO('>> REFE07 :2: NON APPELABLE')
            CALL INIARB(NUFEN)
            GOTO 1
C
         ENDIF
C
      ENDIF
C
1000  CALL RETOUR(NR,*500)
      END
