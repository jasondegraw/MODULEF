      SUBROUTINE CTF1NC (M,NUREF,SREF,NBNZC,NOP,COOR,NELR,NPARAM,
     .                     NISO,NBLOCS)
C
C***********************************************************************
C     BUT : DESCRIPCION DEL CONTACTE.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, JANVIER 1992                 :
C-----------------------------------------------------------------------
C
      CHARACTER*5      TEXTE(4),TXT
      LOGICAL          ALQUAI,MANQUE,OC
      INTEGER          M(*),NBLOCS(2,NB),NBNZC(NBZC),NELR(7,*),NISO(*),
     .                 NOP(3,NE),NPARAM(3,NE),NUREF(NBZC),SREF(NOE)
      DOUBLE PRECISION COOR(2,NOE)
      COMMON /CTFPAR/  CTFPA1,NOE,NE,NB,CTFPA2,NBZC,CTFPA3(9)
      COMMON /CTFINT/  CTFIN1(4),MANQUE,CTFIN2(4),NBNDNR,CTFIN3
      COMMON /CTFAIO/  OC,CTFAI1(3),NUMERO

 1000 FORMAT (/'  REFERENCIA DE LA ZONA DE CONTACTE :'/'  ----------')
 1001 FORMAT (/'  REFERENCE DE LA ZONE DE CONTACT :'/'  ---------')
 1002 FORMAT (/'  REFERENCIAS DE LAS ZONAS DE CONTACTE :'/'  -----------
     .')
 1003 FORMAT (/'  REFERENCES DES ZONES DE CONTACT :'/'  ----------')
 1004 FORMAT (I5,A,' REFERENCIA DE CONTACTE')
 1005 FORMAT (I5,A,' REFERENCE DE CONTACT')
 1006 FORMAT (/'  LO NOS',I6/'  EXTREMITAT DE LA ZONA DE CONTACTE DE REF
     .ERENCIA',I3/'  A PER REFERENCIA',I3)
 1007 FORMAT (/'  LE NOEUD',I6/'  EXTREMITE DE LA ZONE DE CONTACT DE REF
     .ERENCE',I3/'  A POUR REFERENCE',I3)
C
      IW       = IINFO ('I')
      TEXTE(1) = '-IER '
      TEXTE(2) = '-IERE'
      TEXTE(3) = '-IEME'
      TEXTE(4) = '-IEME'
      IF (OC)  THEN
         TEXTE(2) = '-IERA'
         TEXTE(3) = '-EN  '
         TEXTE(4) = '-ENA '
      END IF
C
C - - DESCRIPCION DE LAS PORCIONS DE RASA DE CONTACTE
C - - DEFINICION DE LAS ZONAS DE CONTACTE
C
      NUMERO = 3
      IF (NBZC.EQ.1)  THEN
         ASSIGN 1001 TO IFORM
         IF (OC)  ASSIGN 1000 TO IFORM
         WRITE (IW,IFORM)
         CALL LEGENT (NUREF(1))
      ELSE
         ASSIGN 1003 TO IFORM
         IF (OC)  ASSIGN 1002 TO IFORM
         WRITE (IW,IFORM)
         TXT = TEXTE(2)
         ASSIGN 1005 TO IFORM
         IF (OC)  ASSIGN 1004 TO IFORM
         DO 1 I=1,NBZC
         WRITE (IW,IFORM)  I,TXT
         CALL LEGENT (NUREF(I))
    1    TXT = TEXTE(4)
      END IF
C
C - - CONTACTE DE DOS SOLIDES ?
C
      CALL CON2SO (SREF,COOR,NUREF)
C
C - - NOSES DE CONTACTE 'ISOLATS' (EXTREMITATS DE ZONAS DE CONTACTE)
C
      CALL READRE (1,'**W0',IATRA1,2*NBZC,M,NSS)
      CALL READRE (1,'**W1',IATRA2,2*NBZC,M,NSS)
      CALL READRE (1,'**W2',IATRA3,2*NBZC,M,NSS)
C
      CALL MANCNC (NUREF,NOP,NELR,NPARAM,
     .             M(IATRA1),M(IATRA2),M(IATRA3),NBNOD)
C
      MANQUE = .FALSE.
      IF (NBNOD.GT.0)  THEN
         ASSIGN 1007 TO IFORM
         IF (OC)  ASSIGN 1006 TO IFORM
         NBNDNR = 0
         DO 4 I=1,NBNOD
         INDEX  = 0
         NUMND  = M(IATRA1-1+I)
         DO 2 J=1,NB
         IF (NBLOCS(1,J).EQ.NUMND)  THEN
            IF (NBLOCS(2,J).GT.1)  INDEX = 1
            GOTO 3
         END IF
    2    CONTINUE
    3    IF (INDEX.EQ.1)  GOTO 4
         WRITE (IW,IFORM)  M(IATRA1-1+I),M(IATRA3-1+I),M(IATRA2-1+I)
         NUMERO = 4
         CALL RESPON (ALQUAI)
         IF (ALQUAI)  THEN
            MANQUE             = .TRUE.
            NBNDNR             = NBNDNR + 1
            NISO(NBNDNR)       = M(IATRA1-1+NBNOD)
            M(IATRA1-1+NBNDNR) = M(IATRA3-1+NBNOD)
         END IF
    4    CONTINUE
      END IF
      CALL TUER ('**W1',M)
      CALL TUER ('**W2',M)
C
C - - DETERMINATION DE NBNC ET IMPRESSIONS
C
      CALL READRE (1,'**W1',IATRAV,NOE,M,NSS)
      CALL IMPR02 (SREF,NUREF,NISO,NBNZC,M(IATRAV),M(IATRA1))
      CALL TUER   ('**W0',M)
      CALL TUER   ('**W1',M)
C
      END
