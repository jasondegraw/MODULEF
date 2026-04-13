      SUBROUTINE REFE14(M,NR,*)
C ======================================================================
C INTERACTIF DU MENU 'CHANGER REFERENCE'
C ======================================================================
C     ARDESHIR GOLGOLAB    INRIA JUIN 1988
C ======================================================================
C
      CHARACTER*20 ITEM,CODE,CAR*1,BUFFER*100
      INTEGER FINREF
      LOGICAL INQITE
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
      INTEGER M(*)
      COMMON/ALGEOM/NGEOM,NGEO0,IAGEO0,LGEO0,
     +                    NGEO1,IAGEO1,LGEO1,
     +                    NGEO2,IAGEO2,LGEO2,
     +                    NGEO3,IAGEO3,LGEO3,
     +                    NGEO4,IAGEO4,LGEO4,
     +                    NGEO5,IAGEO5,LGEO5,
     +                    NGEO6,IAGEO6,LGEO6,
     +                    NGEO7,IAGEO7,LGEO7
C
   30 FORMAT(' >> REFERENCE ',I3,' A ',I3)
   50 FORMAT(' >> JOB TERMINE : ',I5,' REFERENCES CONCERNEES')
C
      CALL DACTIV('G',1)
      CALL RACTIV('M',1)
      CALL RACTIV('M',2)
C
      INIREF = 0
      FINREF = 0
C
      CALL AFFMEN('CHANGER REFERENCE')
      CALL AFFMEN('MENU CHANGER')
C
   1  CALL GETABS(X,Y,NUFEG,NUFEN,ITEM,CODE,NUITEM,ITEARB,CAR)
      CALL HELP(CAR,'REFEXX',ITEM,*1)
C
      IF ( ITEARB .EQ. 1 ) THEN
         GOTO 1
C
      ELSE IF ( ITEARB .GT. 1 ) THEN
         NR = ITEARB - 1
         CALL ITEINI(1)
         RETURN 1
C
      ELSE IF ( CODE .EQ. 'Q' ) THEN
         NR = 1
         RETURN 1
C
      ELSE IF ( NUFEN .EQ. 1 ) THEN
         CALL ALLOFF(1)
         CALL ALLCOD(1,CODE)
C
      ELSE IF ( CODE .EQ. 'RFRF' ) THEN
         CALL ALLCOD(2,CODE )
         CALL EFFFEG(2)
         CALL INPINT(2,'>> LA REFERENCE A CHANGER ? ',INIREF)
         CALL EFFFEG(2)
         CALL INPINT(2,'>> LA NOUVELLE REFERENCE ?',FINREF)
         CALL EFFFEG(2)
         CALL ALLOFF(2)
C
      ELSE IF ( CODE .EQ. 'RAP' ) THEN
         BUFFER = ' '
         WRITE(BUFFER,30) INIREF,FINREF
         CALL REFECO(BUFFER)
C
      ELSE IF ( CODE .EQ. 'X' ) THEN
         IOPT = 0
         DO 2 I = 3 , 7
            IF ( INQITE(1,I) ) THEN
               IOPT = I-2
               GOTO 3
            ENDIF
    2    CONTINUE
    3    CONTINUE
         IF ( IOPT .EQ. 0 ) THEN
            CALL BIP(1)
            CALL REFECO('> PAS D''OBJET SELECTIONNE')
            GOTO 1
         ENDIF
         CALL ALLCOD(2,CODE)
C
         IF ( IOPT .EQ. 1 ) THEN
C           === SOUS DOMAINE
            IPE = IAGEO3
            NB = 0
            DO 4 I = 1 , NBRVOL
               NBFE = M(IPE)
               IPE = IPE + NBFE + 1
               IF ( M(IPE) .EQ. INIREF ) THEN
                  M(IPE) = FINREF
                  NB = NB + 1
               ENDIF
               IPE = IPE + 1
   4        CONTINUE
            BUFFER = ' '
            WRITE(BUFFER,50) NB
            CALL REFECO(BUFFER)
C
         ELSE IF ( IOPT .EQ. 2 ) THEN
C           ===  FACES
            NBFACE = M(IAGEO2+3)
            NB = 0
            IPE = IAGEO4
            DO 5 I = 1 , NBFACE
               NBRAR = ABS(M(IPE+1))
               IPE = IPE + 2 + NBRAR
               IF ( M(IPE) .EQ. INIREF ) THEN
                  M(IPE) = FINREF
                  NB = NB + 1
               ENDIF
               IPE = IPE + 1
    5       CONTINUE
            BUFFER =  ' '
            WRITE(BUFFER,50) NB
            CALL REFECO(BUFFER)
C
         ELSE IF ( IOPT .EQ. 3 ) THEN
C           === LES ARETES
            IPE = IAGEO5-1
            NB = 0
            NBARET = M(IAGEO2+2)
            DO 6 I = 1 ,NBARET
               IPE = IPE + 3
               IF ( M(IPE) .EQ. INIREF ) THEN
                  M(IPE) = FINREF
                  NB = NB + 1
               ENDIF
    6       CONTINUE
            BUFFER = ' '
            WRITE(BUFFER,50) NB
            CALL REFECO(BUFFER)
C
         ELSE IF ( IOPT .EQ. 4 ) THEN
C           === LES POINTS
            IPE = IAGEO7 - 1
            NB = 0
            NBPOIN = M(IAGEO2+1)
            DO 7 I = 1 , NBPOIN
               IPE = IPE + 1
               IF ( M(IPE) .EQ. INIREF ) THEN
                  M(IPE) = FINREF
                  NB = NB + 1
               ENDIF
    7       CONTINUE
            BUFFER = ' '
            WRITE(BUFFER,50) NB
            CALL REFECO(BUFFER)
         ELSE
C           === TOUT ===
C           ===  FACES
            NBFACE = M(IAGEO2+3)
            NB = 0
            IPE = IAGEO4
            DO 8 I = 1 , NBFACE
               NBRAR = ABS(M(IPE+1))
               IPE = IPE + 2 + NBRAR
               IF ( M(IPE) .EQ. INIREF ) THEN
                  M(IPE) = FINREF
                  NB = NB + 1
               ENDIF
               IPE = IPE + 1
    8       CONTINUE
C
C           === LES ARETES
            IPE = IAGEO5-1
            NBARET = M(IAGEO2+2)
            DO 9 I = 1 ,NBARET
               IPE = IPE + 3
               IF ( M(IPE) .EQ. INIREF ) THEN
                  M(IPE) = FINREF
                  NB = NB + 1
               ENDIF
    9       CONTINUE
C
C           === LES POINTS
            IPE = IAGEO7 - 1
            NBPOIN = M(IAGEO2+1)
            DO 11 I = 1 , NBPOIN
               IPE = IPE + 1
               IF ( M(IPE) .EQ. INIREF ) THEN
                  M(IPE) = FINREF
                  NB = NB + 1
               ENDIF
   11       CONTINUE
            BUFFER = ' '
            WRITE(BUFFER,50) NB
            CALL REFECO(BUFFER)
C
         ENDIF
         CALL ETECOD(2,CODE)
C
      ELSE
         CALL REFECO('>> REFE14: NON APPELABLE')
      ENDIF
      GOTO 1
      END
