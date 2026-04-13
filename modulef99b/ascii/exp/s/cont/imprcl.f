      SUBROUTINE IMPRCL (BDC3,BDC4,DBDC4,NOFR,RVAL,DVAL,
     .                   NUND,RVALND,DVALND,ITRAV,TRAV)
C
C***********************************************************************
C     BUT : IMPRESSION DES BLOCAGES EN CONDITIONS AUX LIMITES.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, OCTOBRE 1991                 :
C-----------------------------------------------------------------------
C
      CHARACTER*2      TXT
      INTEGER          BDC3(3,NB),ITRAV(*),NOFR(2,NBFR),NUND(2,*)
      REAL             BDC4(NB),RVAL(NBFR),RVALND(*),TRAV(*)
      DOUBLE PRECISION DBDC4(NB),DVAL(NBFR),DVALND(*)
      COMMON /CTFPAR/  CTFPA1,NOE,CTFPA2,NB,CTFPA3(7),VTG,CTFPA4(3)
      COMMON /CTFINT/  IBID1,CTFIN1(8),NBCLRF,NBNDBL
      COMMON /CTFMMG/  IBID2,CTFMM1(6),NBRFX,NBRFY,NTYPE,NBFR
C
      IW    = IINFO ('I')
      IMPRE = IINFO ('BAVARD')
C
      WRITE (IW,'(/8X,72(1H+)/8X,''* DESCRIPTION DES CONDITIONS AUX LIMI
     .TES''//)')
C
C - - EVENTUELLE ABSENCE DE CONDITIONS AUX LIMITES
C
      IF (NB.LE.0)  THEN
         WRITE (IW,'(10X,''***** LE PROBLEME TRAITE NE COMPORTE PAS DE C
     .ONDITIONS AUX LIMITES :''/16X,''ATTENTION AUX DEPLACEMENTS DE SOLI
     .DES...'')')
         RETURN
      END IF
C
      WRITE (IW,'(10X,''COEFFICIENT DE BLOCAGE DES EQUATIONS (VTG)'',12X
     .,E12.5)')       VTG
C
C - - CONDITIONS AUX LIMITES
C
      NBNOD  = 0
      NUMNOD = 0
      DO 1 I=1,NB
      IF (BDC3(2,I) .NE. NUMNOD)  THEN
         NBNOD        = NBNOD+1
         ITRAV(NBNOD) = BDC3(2,I)
      END IF
      NUMNOD = BDC3(2,I)
    1 CONTINUE
C
      WRITE (IW,'(10X,''NOMBRE DE NOEUDS SUPPORTANT DES CONDITIONS AUX L
     .IMITES'',I12)')  NBNOD
      IF (IMPRE .GE. 10)  THEN
         WRITE (IW,'(/10X,''LISTE DE CES NOEUDS :''/(10X,14I5))')
     .         (ITRAV(I),I=1,NBNOD)
      END IF
      WRITE (IW,'(/)')
C
      DO 2 I=1,NBRFX
      ITRAV(I) = NOFR(1,I)
      TRAV (I) = 0.
      IF (NBCLRF.GT.0)  THEN
         IF (NTYPE.EQ.5)  THEN
            TRAV(NBRFX) = SNGL (DVAL(I))
         ELSE
            TRAV(NBRFX) = RVAL(I)
         END IF
      END IF
    2 CONTINUE
      DO 3 I=1,NBRFY
      ITRAV(NOE+I) = NOFR(1,NBRFX+I)
      TRAV (NOE+I) = 0.
      IF (NBCLRF.GT.0)  THEN
         IF (NTYPE.EQ.5)  THEN
            TRAV(NOE+I) = SNGL (DVAL(NBRFX+I))
         ELSE
            TRAV(NOE+I) = RVAL(NBRFX+I)
         END IF
      END IF
    3 CONTINUE
C
      IF (NBRFX .GT. 0)  THEN
         WRITE (IW,'(10X,''-- BLOCAGES EN X :'')')
         DO 4 I=1,NBRFX
         WRITE (IW,'(15X,''REFERENCE'',I3,''  DEPLACEMENT IMPOSE'',E15.5
     .)')  ITRAV(I),TRAV(I)
    4    CONTINUE
         WRITE (IW,'(/)')
      END IF
      IF (NBRFY .GT. 0)  THEN
         WRITE (IW,'(10X,''-- BLOCAGES EN Y :'')')
         DO 5 I=1,NBRFY
         WRITE (IW,'(15X,''REFERENCE'',I3,''  DEPLACEMENT IMPOSE'',E15.5
     .)')  ITRAV(NOE+I),TRAV(NOE+I)
    5    CONTINUE
         WRITE (IW,'(/)')
      END IF
C
      IF (NBNDBL .GT. 0)  THEN
         WRITE (IW,'(10X,''-- NOEUDS SUPPORTANT DES CONDITIONS AUX LIMIT
     .ES HORS REFERENCES :'')')
         DO 6 I=1,NBNDBL
         TXT = 'X '
         IF (NUND(2,I).EQ.2)  TXT = 'Y '
         IF (NTYPE.EQ.5)  THEN
            VALEUR = SNGL (DVALND(I))
         ELSE
            VALEUR = RVALND(I)
         END IF
         WRITE (IW,'(15X,''NOEUD'',I7,''  DEPLACEMENT IMPOSE EN '',A,E14
     ..5)')     NUND(1,I),TXT,VALEUR
    6    CONTINUE
         WRITE (IW,'(/)')
      END IF
C
      IF (IMPRE .GE. 10)  THEN
         WRITE (IW,'(10X,''-- DESCRIPTION DE L''''ENSEMBLE DES CONDITION
     .S AUX LIMITES :'')')
         DO 7 I=1,NB
         TXT = 'X '
         IF (BDC3(3,I) .EQ. 2)  TXT = 'Y '
         IF (NTYPE.EQ.5)  THEN
            VALEUR = SNGL (DBDC4(I))
         ELSE
            VALEUR = BDC4(I)
         END IF
         WRITE (IW,'(15X,''NOEUD'',I7,''  DEPLACEMENT IMPOSE EN '',A,E15
     ..5)')  BDC3(2,I),TXT,VALEUR
    7    CONTINUE
      END IF
C
      END
