      SUBROUTINE REFE11(NR,*)
C ======================================================================
C BUT : INTERACTIF MENU 'REFERENCE PAR LOT'
C ======================================================================
C PROGRAMMEUR : ARDESHIR GOLGOLAB INRIA MAI 1988
C ======================================================================
C
C
      COMMON M(1)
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
      CHARACTER*20 CODE,TEXT,CHOIX,CAR*1,BUFFER*2
C
C
    3 CALL AFFMEN('REFERENCE PAR LOT')
      CALL AFFMEN('MENU QUITTER')
      CALL DACTIV('G',1)
      CALL RACTIV('M',1)
      CALL RACTIV('M',2)
C
    1 CALL GETABS(X,Y,NUFEG,NUFEN,CHOIX,CODE,NUCHOI,ITEARB,CAR)
      CALL HELP(CAR,'REFEXX',CHOIX,*1)
C      L = LENSTR(CHOIX)
C
      IF ( ITEARB .EQ. 1 ) THEN
         GOTO 1
C
      ELSE IF ( ITEARB .GT. 1 ) THEN
         CALL ITEINI(1)
         NR = ITEARB - 1
         RETURN 1
C
      ELSE IF ( CODE .EQ. 'Q' ) THEN
         NR =  1
         RETURN 1
C
      ELSE IF ( CODE .EQ. 'TOB') THEN
         CALL ADDARB(1,'TOUT L''OBJET...')
         CALL REFE12(M,1,NR,*100)
         RETURN
C
      ELSE IF ( CODE .EQ. 'EVI') THEN
         CALL ADDARB(1,'ENSEMBLE VISUALISE...')
         CALL REFE12(M,2,NR,*100)
         RETURN
C
      ELSE IF ( CODE .EQ. 'DPL') THEN
         CALL ADDARB(1,'DEVANT LE PLAN...')
         CALL REFE12(M,7,NR,*100)
         RETURN
C
      ELSE IF ( CODE .EQ. 'ERF') THEN
         CALL ADDARB(1,'ENSEMBLE REFERENCE...')
         CALL REFE12(M,3,NR,*100)
         RETURN
C
      ELSE IF ( CODE .EQ. 'ENRF') THEN
         CALL ADDARB(1,'ENSEMBLE SANS REF...')
         CALL REFE12(M,4,NR,*100)
         RETURN
C
      ELSE IF ( CODE .EQ. 'SDRF') THEN
         CALL ADDARB(1,'SOUS DOMAINE')
         CALL REFE12(M,6,NR,*100)
         RETURN
C
      ELSE IF ( CODE .EQ. 'EDRF') THEN
         CALL ALLCOD(1,'EDRF' )
         CALL EFFFEG(2)
         CALL INPINT(2,'>> COMBIEN DE REFERENCES ? ',ISELFR(1))
         CALL EFFFEG(2)
         ISELFR(1) = ABS(ISELFR(1))
         ISELFR(1) = MIN(ISELFR(1),10)
         DO 2 I = 2 , ISELFR(1)+1
            WRITE(BUFFER,'(I2)') I
            TEXT = ' '
            TEXT = '>> REFERENCE '//BUFFER//' : '
            CALL EFFFEG(2)
            CALL INPINT(2,TEXT,ISELFR(I) )
            CALL EFFFEG(2)
    2    CONTINUE
         CALL ADDARB(1,'ENS DE REF DONNEE...')
         CALL REFE12(M,5,NR,*100)
         RETURN
C
      ELSE
         CALL REFECO('> APPLICATION NON INSTALLEE')
         GOTO 1
      ENDIF
C
C
  100 CALL RETOUR(NR,*3)
      END
