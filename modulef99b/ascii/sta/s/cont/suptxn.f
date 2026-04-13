      SUBROUTINE SUPTXN (M)
C
C***********************************************************************
C     BUT : SUPPRESSION DES TABLEAUX PRECEDEMMENT RECUPERES (RECTXN)
C           EN MEMOIRE CENTRALE, PARMIS LES TABLEAUX SUIVANTS :
C           1   NREF   (      NOE) : IDENTIFICATEUR '*X1N',
C           2   NOP    (  MNNO,NE) : IDENTIFICATEUR '*X2N',
C           3   COOR   (    2,NOE) : IDENTIFICATEUR '*X3N',
C           4   NELR   (MNMAE,NEF) : IDENTIFICATEUR '*X4N',
C           5   NPARAM (     3,NE) : IDENTIFICATEUR '*X5N',
C           6   IMAT   (       NE) : IDENTIFICATEUR '*X6N',
C           DES FICHIERS 'TAB0MN.DAT' D'ETAGE N NIVGRI.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, AOUT 1990                    :
C-----------------------------------------------------------------------
C
      CHARACTER*4     CHAR,CHAR4,NOMS(7)
      INTEGER         M(*)
      COMMON /CTFMMG/ IBID2,NIVGRI,CTFMM1(9)
C
      IMPRE = IINFO ('BAVARD')
      IW    = IINFO ('I')
      IF (IMPRE.GT.10)  WRITE (IW,'(//5X,''### SUPTXN :''/9X,''SUR L''''
     .ETAGE GRILLE '',I2,''  SONT SUPPRIMES LES TABLEAUX :'')')  NIVGRI
      NBRE = 0
      DO 1 ITAB=1,6
      NOMS(ITAB) = '    '
      CHAR       = '*X  '
      CHAR       = CHAR4 (INCANO (CHAR,  ITAB,3))
      CHAR       = CHAR4 (INCANO (CHAR,NIVGRI,4))
      CALL TROUVE (NTYP,CHAR,IATAB,NLONG,NSS,M)
      IF (IATAB.GT.0)  THEN
         NBRE = NBRE+1
         NOMS(NBRE) = CHAR
         CALL TUER (CHAR,M)
      END IF
    1 CONTINUE
      IF (IMPRE.GT.10)  WRITE (IW,'(9X,7(4X,A4))')  (NOMS(I),I=1,NBRE)
C
      END
