      SUBROUTINE TAVOI1(NE,NPC,NCOPNP,NOP5,MUNE,MM,IPO)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : DETERMINE LE TABLEAU MUNE
C        MUNE(I) : NOMBRE D'ELEMENTS CONTENNANT LE NOEUD I (IPO = 1)
C                  NOMBRE D'ELEMENTS CONTENNANT LE POINT I (IPO = 2)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES :
C  ----------
C  NPC   :  NOE (NOMBRE DE NOEUDS) (IPO = 1)
C           NPO (NOMBRE DE POINTS) (IPO = 2)
C  NOP5  :  TABLEAU DE  LA  S.D NOPO
C  MUNE  :  TABLEAU DE SORTIE
C  MM    : LONGUEUR DU TABLEAU NECN ( S )
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : DUPUY JEAN MARC,LABORATOIRE:LAN189,DATE:15/11/78
C                MARINA VIDRASCU   INRIA     MARS 1987
C  ...................................................................
      DIMENSION NOP5(*),MUNE(0:NPC)
  101 FORMAT(' NOMBRE D ELEMENTS CONTENANT CHAQUE NPCUD')
  102 FORMAT(' POINTEUR MUNE : NOMBRE D ELEMENTS CONTENANT CHAQUE',
     &       ' NPCUD ( SOMME )')
  103 FORMAT(' LONGUEUR DU TABLEAU NECN:MM=',I10)
  104 FORMAT(1X,12I10)
      IMPRE  = IINFO('BAVARD')
      IMPRIM = IINFO('I')
C     INITIALISATION DU TABLEAU MUNE
      DO 1 I=0,NPC
         MUNE(I) = 0
    1 CONTINUE
      IA = 0
      DO 2 I = 1,NE
         NNO  = NOP5(IA+4)
         NMAE = NOP5(IA+2)
         IF(NCOPNP.NE.1) THEN
            NPO = NOP5(IA+5+NNO)
            IF (IPO .EQ. 1) THEN
                IAC = IA+4
                NNC = NNO
            ELSE
                IAC = IA+NNO+5
                NNC = NPO
            END IF
            IA  = IA+NNO+NPO+NMAE+5
         ELSE
            IAC = IA + 4
            NNC = NNO
            IA  = IA+NNO+NMAE+4
         END IF
         DO 3 J=1,NNC
              NONO       = NOP5(IAC+J)
              MUNE(NONO) = MUNE(NONO)+1
    3    CONTINUE
    2 CONTINUE
      IF(IMPRE.GE.8) THEN
         WRITE (IMPRIM,101)
         WRITE (IMPRIM,104) (MUNE(I),I=1,NPC)
      END IF
      DO 4 I=1,NPC
           MUNE(I) = MUNE(I) + MUNE(I-1)
    4 CONTINUE
C     MUNE(I) EST EGAL AU NOMBRE D'ELEMENTS QUI CONTIENNENT LE NOEUD
C     (POINT) I,ADDITIONNE AUX NOMBRES D'ELEMENTS QUI CONTIENNENT LES
C     NOEUDS(POINTS) PRECEDENTS
      IF(IMPRE.GT.10) THEN
         WRITE (IMPRIM,102)
         WRITE (IMPRIM,104) (MUNE(I),I=1,NPC)
      END IF
      MM = MUNE(NPC)
      IF(IMPRE.GE.6) WRITE (IMPRIM,103) MM
      END
