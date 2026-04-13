      SUBROUTINE IMPRCH (LISREF,LOXN,DF,SM,NUMDL,NBDELI)
C
C***********************************************************************
C     BUT : IMPRESSION DES DONNEES DU CHARGEMENT LINEIQUE FOURNIES
C           PAR REFERENCES ET DES CHARGEMENTS NODAUX IMPOSES.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, AVRIL 1990                   :
C-----------------------------------------------------------------------
C
      CHARACTER*16     TXT
      LOGICAL          LOXN(*)
      INTEGER          LISREF(*),NUMDL(*),ZONE
      REAL             DF(2,*)
      DOUBLE PRECISION SM(NTDL)
      COMMON /CTFPAR/  NTDL,NOE,CTFPA1(13)
      COMMON /CTFINT/  IBID1,CTFIN1(7),NBFRON,CTFIN2(2)
C
      IMPRE = IINFO ('BAVARD')
      IF (IMPRE.LE.0)  RETURN
      IW    = IINFO ('I')
C
C - - IMPRESSIONS DES DENSITES DE FORCES IMPOSEES
C
      IF (NBFRON.GT.0)  THEN
         WRITE (IW,'(//8X,72(1H+)/8X,''* CHARGEMENTS SURFACIQUES : DENSI
     .TES DE FORCES NODALES IMPOSEES :'')')
         DO 1 ZONE=1,NBFRON
         IF (LOXN(ZONE))  THEN
            TXT = 'X,Y'
            L0  = 3
         ELSE
            TXT = 'NORMALE,TANGENTE'
            L0  = 16
         END IF
         WRITE (IW,'(/14X,''FRONTIERE GAMMA -'',I2,'' DE REFERENCE :'',I
     .3/14X,''DENSITE ('',A,'') : '',2E15.6)')
     .          ZONE,LISREF(ZONE),TXT(1:L0),(DF(I,ZONE),I=1,2)
    1    CONTINUE
      END IF
      IF (NBDELI.GT.0)  THEN
         WRITE (IW,'(//10X,''CHARGEMENTS SURFACIQUES : FORCES NODALES IM
     .POSEES EN DONNEES :''/14X,''NOEUD NO         F(X)         F(Y)'')'
     .)
         PRINT*, 'IMPRCH : NBDELI', NBDELI
      DO 2 I=1,NBDELI
         IEQ = NUMDL(I)
         ND  = IEQ/2
         PRINT*, 'IMPRCH : NTDL ND*2 IEQ'
         PRINT*, 'IMPRCH : ',NTDL,ND*2,IEQ
         IF (ND*2 .EQ. IEQ)  THEN
            WRITE (IW,'(I22,12X,G13.4)')  ND,SNGL (SM(IEQ))
         ELSE
            ND = (IEQ+1)/2
            WRITE (IW,'(I22,    G13.4)')  ND,SNGL (SM(IEQ))
         END IF
    2    CONTINUE
      END IF
      IF (IMPRE.LT.10)  RETURN
C
      INDIC = 0
      DO 3 ND=1,NOE
      IEQY = 2*ND
      IEQX = IEQY-1
      IF (DABS (SM(IEQX)).GT.1.D-30
     .     .OR. DABS (SM(IEQY)).GT.1.D-30)  THEN
         INDIC = 1
         GOTO 4
      END IF
    3 CONTINUE
    4 IF (INDIC.EQ.1)  THEN
         WRITE (IW,'(//10X,''CHARGEMENTS SURFACIQUES : FORCES NODALES IM
     .POSEES :''/14X,''NOEUD NO         F(X)         F(Y)'')')
         DO 5 ND=1,NOE
         IEQY = 2*ND
         IEQX = IEQY-1
         IF (DABS (SM(IEQX)).GT.1.D-30 .AND.
     .                                  DABS (SM(IEQY)).GT.1.D-30)  THEN
           WRITE (IW,'(I22,2G13.4)')  ND,SNGL (SM(IEQX)),SNGL (SM(IEQY))
         ELSE IF (DABS (SM(IEQX)).GT.1.D-30)  THEN
           WRITE (IW,'(I22,    G13.4)')  ND,SNGL (SM(IEQX))
         ELSE IF (DABS (SM(IEQY)).GT.1.D-30)  THEN
           WRITE (IW,'(I22,12X,G13.4)')  ND,SNGL (SM(IEQY))
         END IF
    5    CONTINUE
      END IF
C
      END
