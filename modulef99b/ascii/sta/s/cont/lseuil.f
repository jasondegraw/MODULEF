      SUBROUTINE LSEUIL (G,NUNDFR)
C
C***********************************************************************
C     BUT : DETERMINACION DE LOS LIMITS DE LISAMENT PER TOTAS LAS
C           EQUACIONS DE FRETAMENT DINS L'ORDRE CREISSENT DE LOR
C           NUMEROTACION, PER LA LEI DE TRESCA.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, JANVIER 1992                 :
C-----------------------------------------------------------------------
C
      CHARACTER*80    NOMFIC
      LOGICAL         ALQUAI,FICHIE,OC
      INTEGER         NUNDFR(NBNF)
      REAL            G(*)
      COMMON /CTFPAR/ CTFPA1(6),NBZF,NBNC,NBNF,CTFPA2(6)
      COMMON /CTFAIO/ OC,CTFAI1(3),NUMERO
C
C - - FORMATS
C
 1000 FORMAT (/'  LIMITS INICIALS DE LISAMENT, NOS PER NOS :'/)
 1001 FORMAT (/'  SEUILS DE GLISSEMENTS INITIAUX, NOEUD PAR NOEUD :'/)
 1002 FORMAT (/'  NOS NUMERO',I6,'    EQUACION NUMERO',I6)
 1003 FORMAT (/'  NOEUD NUMERO',I6,'    EQUATION NUMERO',I6)
 1004 FORMAT (//10X,62(1H-)/10X,'NOMBRE DE LOS NOSES DE FRETAMENT :',I6/
     .10X,'LIMITS INICIALS DE LISAMENT :'//(4(I6,E14.5)))
 1005 FORMAT (//10X,62(1H-)/10X,'NOMBRE DES NOEUDS DE FROTTEMENT :',I6/1
     .0X,'SEUILS DE GLISSEMENTS INITIAUX :'//(4(I6,E14.5)))
C
      IW = IINFO ('I')
C
      ASSIGN 1001 TO IFORM
      IF (OC)  ASSIGN 1000 TO IFORM
      WRITE (IW,IFORM)
      NUMERO = 6
      CALL RESPON (ALQUAI)
      IF (ALQUAI)  THEN
         NUMERO = 7
         CALL LEGREA (XLIMIT)
         DO 1 I=1,NBNF
    1    G(I) = XLIMIT
      ELSE
         CALL QUEXG6
C
         NUMERO = 1
         CALL RESPON (FICHIE)
         IF (FICHIE)  THEN
            NUMERO = 2
            CALL LEGCAR (NOMFIC)
            CALL TRUNIT (NFFIC)
            IMPRE = IINFO ('BAVARD')
            CALL BAVARD (0)
            CALL OUVRIS (NFFIC,NOMFIC,'OLD',0)
            CALL BAVARD (IMPRE)
            READ (NFFIC,*)  (G(I),I=1,NBNF)
            CLOSE (NFFIC)
         ELSE
            ASSIGN 1003 TO IFORM
            IF (OC)  ASSIGN 1002 TO IFORM
            DO 2 I=1,NBNF
            IEQ = 2*NUNDFR(I)
            WRITE (IW,IFORM)  NUNDFR(I),IEQ
            NUMERO = 3
            CALL LEGREA (G(I))
    2       CONTINUE
         END IF
      END IF
C
      ASSIGN 1005 TO IFORM
      IF (OC)  ASSIGN 1004 TO IFORM
      WRITE (IW,IFORM)  NBNF,(NUNDFR(I),G(I),I=1,NBNF)
      WRITE (IW,'(10X,62(1H-))')
      CALL ESPERE (4.)
C
      END
