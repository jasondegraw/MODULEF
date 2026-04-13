      SUBROUTINE TAVEL2(NP,NE,NCOPNP,MUNE,NOP5,NECN,MN,MVEL,
     &                  LVEL,MARK)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : . DETERMINE LE TABLEAU NECN DEFINI PAR
C  ---     K = MUNE(I),NECN(K+L) CONTIENT LE NUMERO DU
C          L IEME ELEMENT CONTENANT LE POINT I
C        . DETERMINE LE TABLEAU DES VOISINS LVEL AINSI QUE SON
C          POINTEUR MVEL
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES :
C  ----------
C  NP         : NOMBRE DE POINTS DU MAILLAGE
C  NE         : NOMBRE D'ELEMENTS DU MAILLAGE
C  NCOPNP     : 1 SI NOEUDS ET POINTS COINCIDENT
C               0 SINON
C  MUNE       : TABLEAU DE POINTEURS ISSU DE TAVOI1
C               MUNE(I) - MUNE(I-1) : NOMBRE D'ELEMENTS CONTENANT
C               LE POINT I
C  NOP5       : TABLEAU DE LA  S.D NOPO
C  NECN       : NECN(MUNE(NP)): TABLEAU QUI CONTIENT L'ADRESSE DES
C               POINTS DES ELEMENTS DE MUNE DANS NOP5
C  MN         : MUNE(NP)
C  MVEL       : POINTEUR POUR LES VOISINS DES ELEMENTS
C  LVEL       : LISTE DES VOISINS
C  MARK       : TABLEAU DE TRAVAIL
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : MARINA VIDRASCU   INRIA  MARS 1987
C  ...................................................................
      DIMENSION MUNE(0:NP),NOP5(*),NECN(MN),MVEL(0:NE),LVEL(*),MARK(NE)
  101 FORMAT(' TABLEAU  NECN: K=MUNE(I),NECN(K+L) CONTIENT LA'
     &        ,' LISTE DES ELEMENTS CONTENANT LE NOEUD I')
  102 FORMAT(1X,12I10)
      IMPRE  = IINFO('BAVARD')
      IMPRIM = IINFO('I')
C     INITIALISATION DU TABLEAU NECN
      DO 1 I = 1,MN
         NECN(I) = 0
    1 CONTINUE
      IA = 0
      DO 2 NEL = 1,NE
         NNO  = NOP5(IA+4)
         NMAE = NOP5(IA+2)
         IF (NCOPNP.NE.1) THEN
            NPO = NOP5(IA+5+NNO)
            IAC = IA + NNO +5
            IA  = IA+NNO+NPO+NMAE+5
         ELSE
            IAC = IA+4
            NPO = NNO
            IA  = IA+NNO+NMAE+4
         END IF
         DO 3 J=1,NPO
            L = 1
            NONO = NOP5(IAC+J)
            NIN  = MUNE(NONO-1)
   4        IF(NECN(NIN+L).NE.0) THEN
               L=L+1
               GO TO 4
            END IF
            NECN(NIN+L) = NEL
    3    CONTINUE
    2 CONTINUE
      IF(IMPRE.GE.8)  WRITE (IMPRIM,102) (NECN(I),I=1,MN)
      DO 5 NEL = 1,NE
         MARK(NEL) = 0
  5   CONTINUE
      IA = 0
      LV = 0
      DO 6 NEL = 1,NE
         MVEL(NEL-1)=LV
         NNO  = NOP5(IA+4)
         NMAE = NOP5(IA+2)
         IF (NCOPNP.NE.1) THEN
            NPO = NOP5(IA+5+NNO)
            IAC = IA + NNO +5
            IA  = IA+NNO+NPO+NMAE+5
         ELSE
            IAC = IA+4
            NPO = NNO
            IA  = IA+NNO+NMAE+4
         END IF
         MARK(NEL) = NEL
         DO 7 J=1,NPO
            NONO = NOP5(IAC+J)
            MIN  = MUNE(NONO-1) +1
            MAX  = MUNE(NONO)
            DO 7 KEL = MIN,MAX
               NUM = NECN(KEL)
               IF (MARK(NUM) .NE. NEL) THEN
                  LV        = LV + 1
                  LVEL(LV)  = NUM
                  MARK(NUM) = NEL
               END IF
    7    CONTINUE
    6 CONTINUE
      MVEL(NE) = LV
      END
