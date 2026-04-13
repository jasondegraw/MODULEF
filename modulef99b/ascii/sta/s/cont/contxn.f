      SUBROUTINE CONTXN (M)
C
C***********************************************************************
C     BUT : ECRITURE DES TABLEAUX DE LA LISTE (N = NIVGRI) SUIVANTE :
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
      INTEGER         M(*)
      COMMON /CTFMMG/ IBID2,NIVGRI,CTFMM1(9)
C
      IMPRE = IINFO ('BAVARD')
C
      NBRE = 0
      DO 1 ITAB=1,6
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
*
      CHAR = '*X  '
      CHAR = CHAR4 (INCANO (CHAR,  ITAB,3))
      CHAR = CHAR4 (INCANO (CHAR,NIVGRI,4))
      NOMS(NBRE) = CHAR
      CALL TROUVE (NTYP,CHAR,IATAB,LONG,NUMC,M)
      WRITE (NFFIC)  LONG
      WRITE (NFFIC)  (M(IATAB-1+I),I=1,LONG)
      IF (IMPRE.LE.10)  CALL BAVARD (0)
      CALL FERMER (NFFIC)
      IF (IMPRE.LE.10)  CALL BAVARD (IMPRE)
    1 CONTINUE
C
      IF (IMPRE.GT.10)  THEN
         WRITE (IINFO ('I'),'(//5X,''### CONTXN :''/9X,''SUR L''''ETAGE 
     .- GRILLE '',I2,''  SONT SAUVEGARDES LES TABLEAUX :''/9X,6(4X,A4))
     .')          NIVGRI,(NOMS(I),I=1,6)
      END IF
C
      END
