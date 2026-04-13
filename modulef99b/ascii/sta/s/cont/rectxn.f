      SUBROUTINE RECTXN (M,IDEB,IFIN)
C
C***********************************************************************
C     BUT : LECTURE DES TABLEAUX NUMEROTES DE IDEB A IFIN DANS LA LISTE
C           (N = NIVGRI) SUIVANTE :
C           1   NREF   (      NOE) : IDENTIFICATEUR '*X1N',
C                                    DANS LE FICHIER 'TAB01N.DAT',
C           2   NOP    (  MNNO,NE) : IDENTIFICATEUR '*X2N',
C                                    DANS LE FICHIER 'TAB02N.DAT',
C           3   COOR   (    2,NOE) : IDENTIFICATEUR '*X3N',
C                                    DANS LE FICHIER 'TAB03N.DAT',
C           4   NELR   (MNMAE,NEF) : IDENTIFICATEUR '*X4N',
C                                    DANS LE FICHIER 'TAB04N.DAT',
C           5   NPARAM (     3,NE) : IDENTIFICATEUR '*X5N',
C                                    DANS LE FICHIER 'TAB05N.DAT',
C           6   IMAT   (       NE) : IDENTIFICATEUR '*X6N',
C                                    DANS LE FICHIER 'TAB06N.DAT'.
C-----------------------------------------------------------------------
C     PROGRAMMEUR  J.-C. LATIL  CNRS-LMA, AOUT 1990                    :
C-----------------------------------------------------------------------
C
      CHARACTER*4     CHAR,CHAR4,NOM*10,NOMS(6)
      INTEGER         M(*),NTYP(6)
      COMMON /CTFMMG/ IBID2,NIVGRI,CTFMM1(9)
      DATA    NTYP    /1,1,5,1,1,1/
C
      IMPRE = IINFO ('BAVARD')
C
      NBRE = 0
      DO 1 ITAB=IDEB,IFIN
      NBRE = NBRE+1
*
      CHAR = 'L  .'
      CHAR = CHAR4 (INCANO (CHAR,  ITAB,2))
      CHAR = CHAR4 (INCANO (CHAR,NIVGRI,3))
      NOM  = 'TAB'//CHAR//'DAT'
      CALL TRUNIT (NFFIC)
      IF (IMPRE.LE.10)  CALL BAVARD (0)
      CALL OUVRIS (NFFIC,NOM,'UNFORMATTED',0)
      IF (IMPRE.LE.10)  CALL BAVARD (IMPRE)
      READ (NFFIC)  LONG
*
      CHAR = '*X  '
      CHAR = CHAR4 (INCANO (CHAR,  ITAB,3))
      CHAR = CHAR4 (INCANO (CHAR,NIVGRI,4))
      CALL READRE (NTYP(ITAB),CHAR,IATAB,LONG,M,NSS)
      NOMS(NBRE) = CHAR
      READ (NFFIC)  (M(IATAB-1+I),I=1,LONG)
      IF (IMPRE.LE.10) CALL BAVARD (0)
      CALL FERMER (NFFIC)
      IF (IMPRE.LE.10)  CALL BAVARD (IMPRE)
    1 CONTINUE
C
      IF (IMPRE.GT.10)  THEN
         WRITE (IINFO ('I'),'(//5X,''### RECTXN :''/9X,''SUR L''''ETAGE 
     .GRILLE '',I2,''  SONT RECUPERES LES TABLEAUX :''/9X,6(4X,A4))')
     .          NIVGRI,(NOMS(I),I=1,NBRE)
      END IF
C
      END
