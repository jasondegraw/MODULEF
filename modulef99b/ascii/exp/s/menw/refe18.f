      SUBROUTINE REFE18(NR,*)
C ======================================================================
C  INTERACTIF DE REFEXX : 'NUMERO'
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
      COMMON M(1)
      CHARACTER*20 ITEM,CODE,CAR*1,BUFFER*5
C
C
      CALL RACTIV('M',1)
      CALL RACTIV('M',2)
      CALL DACTIV('G',1)
C
      CALL ADDARB(1,'NUMERO...')
      CALL AFFMEN('NUMERO...')
      CALL AFFMEN('MENU REF GROS')
C
      IF ( IOPTRA(3) .NE. 0 ) CALL ALLICD(1,IOPTRA(3))
      IF ( IOPTRA(4) .NE. 0 ) THEN
         CALL ALLCOD(1,'NRDO')
      ELSE
         CALL ALLCOD(1,'NRAL')
      ENDIF
C
C
  1   CALL GETABS(X,Y,NUFEG,NUFEN,ITEM,CODE,ICODE,ITEARB,CAR)
      CALL HELP(CAR,'REFEXX',ITEM,*1)
  3   CONTINUE
C ==============
      IF ( ITEARB .EQ. 1 ) THEN
         GOTO 1
C
      ELSE IF ( ITEARB .GT. 1 ) THEN
         NR = ITEARB - 2
         CALL SUBARB(1)
         RETURN 1
      ENDIF
C ===============
      IF ( NUFEN .EQ. 1 ) THEN
C
C        ======
         IF ( ICODE .NE. 0 ) THEN
            IF ( ICODE.EQ.IOPTRA(3) ) THEN
               CALL ETEICD(1,ICODE)
               IOPTRA(3) = 0
               GOTO 1
            ELSE
               IF ( IOPTRA(3) .NE. 0 ) CALL ETEICD(1,IOPTRA(3))
               CALL ALLICD(1,ICODE)
               IOPTRA(3) = ICODE
               GOTO 1
            ENDIF
C
         ELSE
            IF ( CODE .EQ. 'NRAL' ) THEN
               CALL ETECOD(1,'NRDO')
               CALL ALLCOD(1,'NRAL')
               IOPTRA(4) = 0
               GOTO 1
            ELSE
               CALL ETECOD(1,'NRAL')
               CALL ALLCOD(1,'NRDO')
               CALL EFFFEG(2)
               CALL INPINT(2,'> QUEL NUMERO: ',IOPTRA(4))
               GOTO 1
            ENDIF
C
         ENDIF
C
C ===============
      ELSE
C        === 2EME FENETRE ===
         IF ( CODE .EQ. 'RN' ) THEN
            CALL ALLCOD(2,'RN')
            BUFFER = ' '
            WRITE(BUFFER,'(I5)') IOPTRA(4)
            CALL REFECO('> NUMERO EN COURS:'//BUFFER)
            CALL ETECOD(2,'RN')
            GOTO 1
         ELSE IF ( CODE .EQ. 'N' ) THEN
            CALL ALLCOD(2,'N')
            CALL EFFFEG(2)
            CALL INPINT(2,'> QUEL NUMERO: ',IOPTRA(4))
            CALL ETECOD(2,'N')
            GOTO 1
         ELSE IF ( CODE .EQ. 'X' ) THEN
            CALL ALLCOD(2,CODE)
            CALL MESAG0('DESSIN DE REFEXX','AFFICHE TOI',M)
            CALL ETECOD(2,CODE)
            CALL EFFFEG(2)
            GOTO 1
         ELSE IF ( CODE .EQ. 'Q' )THEN
            CALL SUBARB(1)
            RETURN 1
         ELSE
            CALL REFECO('>> REFE18: NON APPELABLE')
            GOTO 1
         ENDIF
      ENDIF
      END
