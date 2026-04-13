      SUBROUTINE REFE05(NR,*)
C ======================================================================
C BUT : INTERACTIF DE REFEXX  : 'REFERENCES TRACEES'
C ======================================================================
C PROGRAMMEUR : A.GOLGOLAB INRIA MAI 1988
C ======================================================================
C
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
      COMMON M(1)
      CHARACTER*20 ITEM,CODE,TEXT,CAR*1,BUFFER*2,NUMALP*1
C
C      IMP = IINFO('I')
C
      CALL RACTIV('M',1)
      CALL RACTIV('M',2)
      CALL DACTIV('G',1)
      CALL AFFMEN('REFERENCES TRACEES')
      CALL AFFMEN('MENU VALIDER')
C
      ISELF = ISELFA(1)
      ISELS = ISELSD(1)
C
      IF ( ISELF .EQ. 0 ) THEN
         CALL ALLCOD(1,'TRF')
C
      ELSE IF ( ISELF .EQ. -1 ) THEN
         CALL ALLCOD(1,'FRF')
C
      ELSE IF ( ISELF .EQ. -2 ) THEN
         CALL ALLCOD(1,'FNRF')
C
      ELSE
         CALL ALLCOD(1,'DRF')
C
      ENDIF
C ====
      IF ( ISELS .EQ. 0 ) THEN
         CALL ALLCOD(1,'TSD')
C
      ELSE
         CALL ALLCOD(1,'DSD')
C
      ENDIF
C
C
    1 CALL GETABS(X,Y,NUFEG,NUFEN,ITEM,CODE,NUITEM,ITEARB,CAR)
      CALL HELP(CAR,'REFEXX',ITEM,*1)
C
C
      IF ( ITEARB .EQ. 1 ) THEN
         GOTO 1
C
      ELSE IF ( ITEARB .GT. 1 ) THEN
         NR = ITEARB - 2
         CALL SUBARB(1)
         CALL ITEINI(1)
         RETURN 1
C
C
      ELSE IF ( CODE .EQ. 'TRF' ) THEN
         CALL ETECOD(1,'FRF')
         CALL ETECOD(1,'FNRF')
         CALL ETECOD(1,'DRF')
         CALL ALLCOD(1,'TRF')
         ISELFA(1) = 0
         GOTO 1
C
C
      ELSE IF ( CODE .EQ. 'FRF' ) THEN
         CALL ETECOD(1,'FNRF')
         CALL ETECOD(1,'TRF')
         CALL ETECOD(1,'DRF')
         CALL ALLCOD(1,'FRF')
         ISELFA(1) = -1
         GOTO 1
C
C
      ELSE IF ( CODE .EQ. 'FNRF' ) THEN
         CALL ETECOD(1,'FRF')
         CALL ETECOD(1,'TRF')
         CALL ETECOD(1,'DRF')
         CALL ALLCOD(1,'FNRF')
         ISELFA(1) = -2
         GOTO 1
C
C
      ELSE IF ( CODE .EQ. 'DRF' ) THEN
         CALL ETECOD(1,'FRF')
         CALL ETECOD(1,'FNRF')
         CALL ETECOD(1,'TRF')
         CALL ALLCOD(1,'DRF')
         CALL EFFFEG(2)
         CALL INPINT(2,'>> COMBIEN DE REFERENCES (MAXIMUM 10) ? ',
     +               ISELFA(1))
         ISELFA(1) = ABS(ISELFA(1))
         ISELFA(1) = MIN(ISELFA(1),10)
         DO 2 I = 2 , ISELFA(1)+1
C            WRITE(BUFFER,'(A2)') I
C            TEXT = ' '
            TEXT = '>> REFERENCE '//NUMALP(I-1)//' : '
            CALL EFFFEG(2)
            CALL INPINT(2,TEXT,ISELFA(I) )
            CALL EFFFEG(2)
    2    CONTINUE
         GOTO 1
C
      ELSE IF ( CODE .EQ. 'TSD' ) THEN
         CALL ETECOD(1,'DSD')
         CALL ALLCOD(1,'TSD')
         ISELSD(1) = 0
         GOTO 1
C
      ELSE IF ( CODE .EQ. 'DSD' ) THEN
         CALL ETECOD(1,'TSD')
         CALL ALLCOD(1,'DSD')
         CALL EFFFEG(2)
         CALL INPINT(2,'>> COMBIEN DE SD (MAXIMUM 5) ? ',
     +               ISELSD(1))
         ISELSD(1) = ABS(ISELSD(1))
         ISELSD(1) = MIN(ISELSD(1),5)
         DO 3 I = 2 , ISELSD(1)+1
C            WRITE(BUFFER,'(A2)') I
C            TEXT = ' '
            TEXT = '>> SOUS-DOMAINE '//NUMALP(I-1)//' : '
            CALL EFFFEG(2)
            CALL INPINT(2,TEXT,ISELSD(I) )
            CALL EFFFEG(2)
    3    CONTINUE
         GOTO 1
C
C
      ELSE  IF ( CODE .EQ. 'X' ) THEN
         CALL ALLCOD(2,CODE)
         CALL MESAG0('DESSIN DE REFEXX', 'AFFICHE TOI',M )
         CALL ETECOD(2,CODE)
         GOTO 1
C
C
      ELSE IF ( CODE .EQ. 'Q' ) THEN
         NR = 0
         CALL ITEINI(1)
         CALL SUBARB(1)
         RETURN 1
C
C
      ELSE
         CALL TILT
C
      ENDIF
C
C
      END
