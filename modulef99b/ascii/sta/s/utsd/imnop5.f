      SUBROUTINE IMNOP5(NCOPNP,I,NOP5,IA)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  IMPRESSION DU TABLEAU 5 DE L'ELEMENT I DE LA SD NOPO
C  ---
C  ...................................................................
      INTEGER NOP5(*)
      CHARACTER*11 TEXTE
C
      ILANG  = IINFO('LANGUE')
      IMPRIM = IINFO('I')
      NCGE = NOP5(IA+1)
      CALL TYPGEL(NCGE   ,NM1,NM2,NM3)
      NMAE = NOP5(IA+2)
      NNO  = NOP5(IA+4)
      IF ( ILANG.EQ.1 ) THEN
         TEXTE = ' NUMBER OF '
      ELSE
         TEXTE = ' NOMBRE DE '
      END IF
      WRITE (IMPRIM,1051) I,NM1,NM2,NM3,NOP5(IA+3),NMAE
      WRITE (IMPRIM,1052) TEXTE,NNO,(NOP5(IA+4+K),K=1,NNO)
      IF ( NCOPNP .NE. 0 ) GO TO 35
         NPO = NOP5(IA+4+NNO+1)
         WRITE (IMPRIM,1053) TEXTE,NPO,(NOP5(IA+5+NNO+K),K=1,NPO)
         IA = IA + NPO + 1
   35 CONTINUE
      IF ( NMAE .EQ. 0 ) GO TO 44
         INING = NOP5(IA+5+NNO)
         GO TO (41,42,43),INING
   41    CONTINUE
C         NOMBRE DE FACES
         KK =  NBFACE(NCGE)
         WRITE (IMPRIM,1054) (NOP5(IA+5+NNO+K),K=1,KK)
         IA = IA + KK
   42    CONTINUE
C         NOMBRE D'ARETES
         KK = NBARET(NCGE)
         WRITE (IMPRIM,1055) (NOP5(IA+5+NNO+K),K=1,KK)
         IA = IA + KK
   43    CONTINUE
C         NOMBRE DE SOMMETS
         KK = NBSOME(NCGE)
         WRITE (IMPRIM,1056) (NOP5(IA+5+NNO+K),K=1,KK)
         IA = IA + KK + 1
   44 CONTINUE
      IA = IA + NNO + 4
C
C1051 FORMAT(/,1X,'| ELEMENT : ',I6,' | ',3A4,' | S-D : ',I3,           #GB
C    +    ' | NUMBER OF STORED WORDS  : ',I2,/)                         #GB
C1052 FORMAT(A11,' NODES  :',I3,' :',6(3X,I6)/(25X,6(3X,I6)))           #GB
C1053 FORMAT(A11,' POINTS :',I3,' :',6(3X,I6)/(25X,6(3X,I6)))           #GB
C1054 FORMAT('  FACE REFERENCE        :',6(3X,I6)/(25X,6(3X,I6)))       #GB
C1055 FORMAT('  EDGE REFERENCE        :',6(3X,I6)/(25X,6(3X,I6)))       #GB
C1056 FORMAT('  VERTEX REFERENCE      :',6(3X,I6)/(25X,6(3X,I6)))       #GB
C
 1051 FORMAT(/,1X,'| ELEMENT : ',I6,' | ',3A4,' | S-D : ',I3,           #F
     +    ' | NOMBRE DE MOTS ASSOCIES : ',I2,/)                         #F
 1052 FORMAT(A11,' NOEUDS :',I3,' :',6(3X,I6)/(25X,6(3X,I6)))           #F
 1053 FORMAT(A11,' POINTS :',I3,' :',6(3X,I6)/(25X,6(3X,I6)))           #F
 1054 FORMAT('  REFERENCE DES FACES   :',6(3X,I6)/(25X,6(3X,I6)))       #F
 1055 FORMAT('  REFERENCE DES ARETES  :',6(3X,I6)/(25X,6(3X,I6)))       #F
 1056 FORMAT('  REFERENCE DES SOMMETS :',6(3X,I6)/(25X,6(3X,I6)))       #F
C
      END
