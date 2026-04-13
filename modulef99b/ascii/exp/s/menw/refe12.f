      SUBROUTINE REFE12(M,IENS,NR,*)
C ======================================================================
C INTERACTIF REFERENCE EN GROS APPELE DEPUIS REFE11
C ======================================================================
C ENTREE :
C     IENS = 1 -->  TOUT L'OBJET
C          = 2 -->  ENSEMBLE VISUALISE
C          = 3 -->  ENSEMBLE REFERENCE
C          = 4 -->  ENSEMBLE SANS REFERENCE
C          = 5 --> ENS DE REFERENCE DONNEES
C          = 6 --> REFERENCE DE SOUS DOMAINE
C          = 7 --> ENSEMBLE NON VISUALISE PAR RAPPORT AU PLAN DE COUPE
C ======================================================================
C PROGRAMMEUR : ARDESHIR GOLGOLAB  INRIA MAI 1988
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
      CHARACTER*20 ITEM,CODE,CAR*1,BUFFER*100
      LOGICAL ETAT,INQITE,FACFRO,FACVIS,FACSUS,LSHRNK 
      INTEGER NONO(2)
      REAL XFAC(20),YFAC(20),ZFAC(20)
      REAL XA1(20),YA1(20),ZA1(20)
      REAL XA2(20),YA2(20),ZA2(20)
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
  104 FORMAT(' >> NUMERO DE REFERENCE EN COURS :',I4)
C
C      IMP =IINFO('I')
C
 500  CONTINUE
      IF ( IENS .NE. 6 ) THEN
         CALL AFFMEN('AFFECTER REFERENCE')
         IOBJ = 0
      ELSE
         CALL AFFMEN('MENU VIDE')
         IOBJ = 6
      ENDIF
      CALL AFFMEN('MENU REF GROS')
C
    1 CALL GETABS(X,Y,NUFEG,NUFEN,ITEM,CODE,NUITEM,ITEARB,CAR)
      CALL HELP(CAR,'REFEXX',ITEM,*1)
C      L = LENSTR(ITEM)
C
      IF ( ITEARB .EQ. 1 ) THEN
         GOTO 1
C
      ELSE IF ( ITEARB .GT. 1 ) THEN
         CALL ITEINI(1)
         CALL SUBARB(1)
         NR = ITEARB - 2
         RETURN 1
C
      ELSE IF ( CODE .EQ. 'RFPO' ) THEN
         CALL ALLOFF(1)
         CALL INVCOD(1,CODE,ETAT)
         IF ( ETAT ) THEN
            IOBJ = 1
         ELSE
            IOBJ = 0
         ENDIF
         GOTO 1
C
      ELSE IF ( CODE .EQ. 'RFAR' ) THEN
         CALL ALLOFF(1)
         CALL INVCOD(1,CODE,ETAT)
         IF ( ETAT ) THEN
            IOBJ = 2
         ELSE
            IOBJ = 0
         ENDIF
         GOTO 1
C
      ELSE IF ( CODE .EQ. 'RFFA' ) THEN
         CALL ALLOFF(1)
         CALL INVCOD(1,CODE,ETAT)
         IF ( ETAT ) THEN
            IOBJ = 3
         ELSE
            IOBJ = 0
         ENDIF
         GOTO 1
C
      ELSE IF ( CODE .EQ. 'RFT' ) THEN
         CALL ALLOFF(1)
         CALL INVCOD(1,CODE,ETAT)
         IF ( ETAT ) THEN
            IOBJ = 5
         ELSE
            IOBJ = 0
         ENDIF
         GOTO 1
C
      ELSE IF ( CODE .EQ. 'RAP' ) THEN
         BUFFER =  ' '
         WRITE(BUFFER,104) KREF
         CALL REFECO(BUFFER)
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
      ELSE IF ( CODE .EQ. 'Q' ) THEN
         CALL SUBARB(1)
         NR = 0
         RETURN 1
C
      ELSE IF ( CODE .EQ. 'X' ) THEN
         IF ( IOBJ .EQ. 0 ) THEN
            CALL REFECO('> PAS D''OBJET DESIGNE')
            GOTO 1
         ENDIF
         CALL ALLCOD(2,CODE)
         IF ( IOBJ .EQ. 6 ) GOTO 70
         GOTO ( 10,20,30,40,50,999,80 ) IENS
C        =================
   10   ISELFR(1) = 0
         DO 11 I = 1 , NBFFRO
            IPF = M(IALSPO+I-1)
            CALL CHGREF(IOBJ,IPF-1,KREF,ISELFR,M)
   11    CONTINUE
         GOTO 60
C        ================  ENSEMBLE VISUALISE
   20    ICOUPE = EQCUT(0)
         IOPT = ABS(IOPTRA(1))
         IF ( IOPT .EQ. 5 .OR. IOPT .EQ. 6 ) THEN
            LSHRNK = .TRUE.
         ELSE
            LSHRNK = .FALSE.
         ENDIF
         DO 21 I = 1 , NBFFRO
            IPF = M(IALSPO+I-1)
            CALL SELFAC(ISELFA,M(IAGEO4),IPF,*21)
            CALL SELSD(ISELSD,M(IALSSD),M(IAGEO4+IPF-2),*21)
            NBAR = -1
            IF ( ICOUPE .EQ. 1 .OR. ICOUPE .EQ. 2 ) THEN
               CALL FACCUT(IPF-1,M(IAGEO4),M(IAGEO5),M(IAGEO6),M(IALACU)
     +         ,M(IACUTA),M(INAF1),N1,NONO,XFAC,YFAC,ZFAC,XA1,YA1,ZA1,
     +         XA2,YA2,ZA2,NBAR,LSHRNK,*21)
            ENDIF
            ISELFR(1) = 0
            CALL CHGREF(IOBJ,IPF-1,KREF,ISELFR,M)
  21     CONTINUE
         GOTO 60
C        ================  ENSEMBLE NON VISUALISE
   80    ICOUPE = EQCUT(0)
         IOPT = ABS(IOPTRA(1))
         IF ( IOPT .EQ. 5 .OR. IOPT .EQ. 6 ) THEN
            LSHRNK = .TRUE.
         ELSE
            LSHRNK = .FALSE.
         ENDIF
         DO 81 I = 1 , NBFFRO
            IPF = M(IALSPO+I-1)
            CALL SELFAC(ISELFA,M(IAGEO4),IPF,*81)
            CALL SELSD(ISELSD,M(IALSSD),M(IAGEO4+IPF-2),*81)
            NBAR = -1
            IF ( ICOUPE .EQ. 1 .OR. ICOUPE .EQ. 2 ) THEN
               CALL FACCUT(IPF-1,M(IAGEO4),M(IAGEO5),M(IAGEO6),M(IALACU)
     +         ,M(IACUTA),M(INAF1),N1,NONO,XFAC,YFAC,ZFAC,XA1,YA1,ZA1,
     +         XA2,YA2,ZA2,NBAR,LSHRNK,*82)
            ENDIF
            GOTO 81
  82        CONTINUE
            ISELFR(1) = 0
            CALL CHGREF(IOBJ,IPF-1,KREF,ISELFR,M)
  81     CONTINUE
         GOTO 60
C        =================
   30     DO 31 I = 1 , NBFFRO
            IPF = M(IALSPO+I-1)
            ISELFR(1) = -1
            CALL CHGREF(IOBJ,IPF-1,KREF,ISELFR,M)
   31    CONTINUE
         GOTO 60
C        =================
   40     DO 41 I = 1 , NBFFRO
            IPF = M(IALSPO+I-1)
            ISELFR(1) = -2
            CALL CHGREF(IOBJ,IPF-1,KREF,ISELFR,M)
   41    CONTINUE
         GOTO 60
C        =================
   50     DO 51 I = 1 , NBFFRO
            IPF = M(IALSPO+I-1)
            CALL CHGREF(IOBJ,IPF-1,KREF,ISELFR,M)
   51    CONTINUE
         GOTO 60
C        =================== SOUS/DOMAINE
   70    IPE = IAGEO3
         DO 71 I = 1 , NBRVOL
            NBFE = M(IPE)
            IPE = IPE + NBFE + 1
            M(IPE) = KREF
            IPE = IPE + 1
   71    CONTINUE
C        ==============================
   60    CALL ETECOD(2,'X')
         GOTO 1
C
C
      ELSE IF ( CODE .EQ. 'RAF' ) THEN
         CALL ALLCOD(1,'RAF')
         CALL REFECO('> RAFRAICHISSEMENT DU DESSIN')
         CALL MESAG0('DESSIN DE REFEXX','AFFICHE TOI',M)
         CALL REFECO(' ')
         CALL ETECOD(1,'RAF')
         GOTO 1
      ELSE IF ( CODE .EQ. 'INFO' ) THEN
         CALL REFE19(NR)
         GOTO 501
      ELSE
         GOTO 1
      ENDIF
  999 CALL BIP(2)
      PRINT*,' ***>>> REFE12 : ERREUR INTERNE'
      GOTO 1
C
 501  CALL RETOUR(NR,*500)
      RETURN 1
      END
