      SUBROUTINE REFE17(M,GEO2,GEO3,GEO4,GEO5,GEO6,GEO7)
C ======================================================================
C INTERACTIF CONSTRUCTION DE BD  ( VOIR LE HELP )
C ======================================================================
C     A.GOLGOLAB INRIA NOV 1988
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
      INTEGER M(*),GEO2(*),GEO3(*),GEO4(*),GEO5(3,*),GEO7(*)
      REAL GEO6(3,*)
      CHARACTER*20 ITEM,CODE,TEXT*80,CAR*1,NUMALP*1
      CHARACTER*80 NOMBD,NOMBDP,NOMBDF
      INTEGER ISELFB(11),ISELSB(6),IPFA(10),NUAR(20),NONO(20),NREFAC(10)
      INTEGER INCGE(-4:8),NBREAD(2,7),EFRONT
      LOGICAL INV
      EXTERNAL LONGG
      INTEGER LONGG
      DATA INCGE/4,0,0,0,0,1,2,3,5,0,6,0,7/
      DATA NBREAD/ 0,0, 0,0, 0,3, 0,4, 4,6, 5,9, 6,12 /
C
   30 FORMAT(' >> ERREUR : UN FICHIER DE MEME NOM EXISTE DEJA ')
C
      IMP = IINFO('I')
      CALL DACTIV('G',1)
      CALL RACTIV('M',1)
      CALL RACTIV('M',2)
      CALL ITEINI(1)
      CALL ITEINI(2)
      CALL ADDARB(1,'CONSTRUCTION DE BD..')
      CALL AFFMEN('CONSTRUCTION DE BD')
      CALL AFFMEN('MENU QUITTER')
      ISELFB(1) = 0
      ISELSB(1) = 0
      INV = .FALSE.
      CALL ALLCOD(1,'PEAU')
      CALL ALLCOD(1,'BSD')
C
    1 CALL GETABS(X,Y,NUFEG,NUFEN,ITEM,CODE,NUITEM,ITEARB,CAR)
    2 CALL HELP(CAR,'REFEXX',ITEM,*1)
C
C      L = LENSTR(ITEM)
      IF ( CODE .EQ. 'PEAU' ) THEN
         ISELFB(1) = 0
         CALL ETECOD(1,'BRFP')
         CALL ALLCOD(1,'PEAU')
C
      ELSE IF ( CODE .EQ. 'BRFP' ) THEN
         CALL ETECOD(1,'PEAU')
         CALL ALLCOD(1,'BRFP' )
         CALL EFFFEG(2)
         CALL INPINT(2,'>> COMBIEN DE REFERENCES (MAXIMUM 10) ? ',
     +               ISELFB(1))
         ISELFB(1) = ABS(ISELFB(1))
         ISELFB(1) = MIN(ISELFB(1),10)
         DO 3 I = 2 , ISELFB(1)+1
            TEXT = ' '
            TEXT = '>> REFERENCE '//NUMALP(I-1)//' : '
            L = LENSTR(TEXT)
            CALL EFFFEG(2)
            CALL INPINT(2,TEXT(1:L),ISELFB(I) )
            CALL EFFFEG(2)
    3    CONTINUE
C
      ELSE IF ( CODE .EQ. 'BSD' ) THEN
         ISELSB(1) = 0
         CALL ETECOD(1,'BSD')
         CALL ALLCOD(1,'BSD')
C
      ELSE IF ( CODE .EQ. 'BRSD' ) THEN
         CALL ETECOD(1,'BSD')
         CALL ALLCOD(1,'BRSD' )
         CALL EFFFEG(2)
         CALL INPINT(2,'>> COMBIEN DE SD (MAXIMUM 5) ? ',
     +               ISELSB(1))
         ISELSB(1) = ABS(ISELSB(1))
         ISELSB(1) = MIN(ISELSB(1),5)
         DO 4 I = 2 , ISELSB(1)+1
            TEXT = ' '
            TEXT = '>> SOUS DOMAINE '//NUMALP(I-1)//' : '
            CALL EFFFEG(2)
            L = LENSTR(TEXT)
            CALL INPINT(2,TEXT(1:L),ISELSB(I) )
            CALL EFFFEG(2)
    4    CONTINUE
C
      ELSE IF ( CODE .EQ. 'INV' ) THEN
         CALL INVCOD(1,'INV',INV)
C
C ====
C
      ELSE IF ( CODE.EQ.'BDPO' .OR. CODE.EQ.'BDPT' ) THEN
         CALL ALLCOD(1,CODE)
  12     CALL EFFFEG(2)
         CALL INPTXT(2,'> PREFIXE DE LA BD ? : ',NOMBD)
         IF ( LONGG(NOMBD) .EQ. 0 ) THEN
            CALL EFFFEG(2)
            CALL ETECOD(1,CODE)
            GOTO 1
         ENDIF
         NOMBDP = ' '
         NOMBDF = ' '
         NOMBDP = NOMBD(1:LENSTR(NOMBD)) // '.POINTS'
         NOMBDF = NOMBD(1:LENSTR(NOMBD)) // '.FACES'
         CALL TRUNIT(NUFICP)
         CALL OUVRIR(NUFICP,NOMBDP,'NEW,FORMATTED',0,IOSTAT)
         IF ( IOSTAT .NE. 0 ) THEN
            CALL BIP(1)
            WRITE(IMP,30)
            GOTO 12
         ENDIF
         CALL TRUNIT(NUFICF)
         CALL OUVRIR(NUFICF,NOMBDF,'NEW,FORMATTED',0,IOSTAT)
         IF ( IOSTAT .NE. 0 ) THEN
            CALL BIP(1)
            WRITE(IMP,30)
            CLOSE(NUFICP)
            GOTO 12
         ENDIF
C
         WRITE(IMP,'(A)') '>> FICHIERS GENERES:'
         WRITE(IMP,'(A,A)') '  COORDONNEES: ',NOMBDP(1:LENSTR(NOMBDP))
         WRITE(IMP,'(A,A)') '  CONNECTIQUE: ',NOMBDF(1:LENSTR(NOMBDF))
         IF ( CODE .EQ. 'BDPO' ) THEN
            ITYPBD = 1
         ELSE IF ( CODE .EQ. 'BDPT' ) THEN
            ITYPBD = 2
         ELSE
            CALL TILT
         ENDIF
         NPO = GEO2(2)
         CALL READRE(1,'POIN',IAPOIN,NPO,M,ISORT)
         CALL REFECO('> CONSTRUCTION DE LA BD EN COURS')
         CALL EXTPEA(ITYPBD,GEO2,GEO4,GEO5,GEO6,GEO7,NUFICP,NUFICF,
     +               M(IAPOIN),ISELFB,ISELSB,INV,M(IALSSD))
         CALL TUER('POIN',M)
         CLOSE(NUFICP)
         CLOSE(NUFICF)
         CALL EFFFEG(2)
         CALL ETECOD(1,CODE)
C
C ===
C
      ELSE IF ( CODE .EQ. 'BDOB' ) THEN
         CALL ALLCOD(1,CODE)
  13     CALL EFFFEG(2)
         NOMBD = ' '
         CALL INPTXT(2,'> PREFIXE DE LA BD ? : ',NOMBD)
         IF ( LONGG(NOMBD) .EQ. 0 ) THEN
            CALL EFFFEG(2)
            CALL ETECOD(1,CODE)
            GOTO 1
         ENDIF
         NOMBDP = ' '
         NOMBDF = ' '
         NOMBDP = NOMBD(1:LENSTR(NOMBD)) // '.COOR'
         NOMBDF = NOMBD(1:LENSTR(NOMBD)) // '.VOL'
         CALL TRUNIT(NUFICP)
         CALL OUVRIR(NUFICP,NOMBDP,'NEW,FORMATTED',0,IOSTAT)
         IF ( IOSTAT .NE. 0 ) THEN
            CALL BIP(1)
            WRITE(IMP,30)
            GOTO 13
         ENDIF
         CALL TRUNIT(NUFICF)
         CALL OUVRIR(NUFICF,NOMBDF,'NEW,FORMATTED',0,IOSTAT)
         IF ( IOSTAT .NE. 0 ) THEN
            CALL BIP(1)
            WRITE(IMP,30)
            CLOSE(NUFICP)
            GOTO 13
         ENDIF
C
         WRITE(IMP,'(A)') '>> FICHIERS GENERES:'
         WRITE(IMP,'(A,A)') '  COORDONNEES: ',NOMBDP(1:LENSTR(NOMBDP))
         WRITE(IMP,'(A,A)') '  CONNECTIQUE: ',NOMBDF(1:LENSTR(NOMBDF))
         CALL TRUNIT(NFSCR)
         OPEN(NFSCR,STATUS='SCRATCH')
         NBELE = 0
C
         CALL REFECO('> CONSTRUCTION DE LA BD EN COURS')
         NPO = GEO2(2)
C        === FICHIER DES POINTS ===
         WRITE(NUFICP,*) NPO
         DO 14 I = 1 , NPO
            WRITE(NUFICP,*) GEO6(1,I),GEO6(2,I),GEO6(3,I),GEO7(I)
   14    CONTINUE
C        === FICHIER DES VOLUMES ===
         NBVOL = GEO2(5)
         IPE = 1
         DO 15 I = 1 , NBVOL
            CALL COOREL(IPE,GEO3,GEO4,GEO5,NCGE,IPFA,NBFE,NUAR,NBAR,
     +      NONO,NNO,EFRONT)
            NDSD = GEO3(IPE+NBFE+1)
            IF ( ISELSB(1) .NE. 0 ) THEN
               DO 18 J = 1 , ISELSB(1)
                  IF ( NDSD .EQ. ISELSB(J+1) ) GOTO 19
   18          CONTINUE
               GOTO 17
            ENDIF
C
   19       CONTINUE
            DO 16 J = 1 , NBFE
               NBRAR = ABS(GEO4(ABS(IPFA(J))+1))
               NREFAC(J) = GEO4(ABS(IPFA(J))+NBRAR+2)
   16       CONTINUE
C
            IF ( NCGE .GE. 5 ) THEN
               WRITE(NFSCR,*) NNO,(NONO(K),K=1,NNO),NDSD,
     +         (NREFAC(K),K=1,NBFE),(GEO5(3,NUAR(K)),K=1,NBAR)
               NBELE = NBELE + 1
            ELSE
               IF ( NNO .EQ. 4 ) THEN
C                 === QUADRANGLE : NNO CODE NEGATIF ===
                  NCODE = -4
               ELSE
                  NCODE = 3
               ENDIF
               WRITE(NFSCR,*) NCODE,(NONO(K),K=1,NNO),NDSD,
     +         (GEO5(3,NUAR(K)),K=1,NBAR)
               NBELE = NBELE + 1
            ENDIF
   17       CONTINUE
            IPE = IPE + NBFE + 2
   15    CONTINUE
C        === TRANSFERT :
         REWIND(NFSCR)
         WRITE(NUFICF,*) NBELE
         DO 20 I = 1 , NBELE
            READ (NFSCR,*) NBPOI,(NONO(J),J=1,ABS(NBPOI)),NDSD,
     +      (NREFAC(K),K=1,NBREAD(1,INCGE(NBPOI))),
     +      (NUAR(K),K=1,NBREAD(2,INCGE(NBPOI)))
C
            WRITE (NUFICF,*) NBPOI,(NONO(J),J=1,ABS(NBPOI)),NDSD,
     +      (NREFAC(K),K=1,NBREAD(1,INCGE(NBPOI))),
     +      (NUAR(K),K=1,NBREAD(2,INCGE(NBPOI)))
C
   20    CONTINUE
         CLOSE(NFSCR)
         CLOSE(NUFICP)
         CLOSE(NUFICF)
         CALL EFFFEG(2)
         CALL ETECOD(1,CODE)
C
C ===
C
      ELSE IF ( ITEARB .GT. 1 .OR. CODE .EQ. 'Q' ) THEN
         CALL SUBARB(1)
         RETURN
C
      ENDIF
      GOTO 1
      END
