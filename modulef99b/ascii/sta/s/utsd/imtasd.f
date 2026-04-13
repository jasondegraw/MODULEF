      SUBROUTINE IMTASD(M,NOSD,NTAC,IMPR)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : IMPRESSION DES TABLEAUX ASSOCIES
C ---
C PARAMETRES D ENTREE :
C ---------------------
C M      : SUPER-TABLEAU
C NOSD   : TABLEAU DESCRIPTIF DES TABLEAUX ASSOCIES
C NTAC   : NBRE DE TABLEAUX ASSOCIES
C IMPR  : PARAMETRE D IMPRESSION .
C          <  3 PAS D IMPRESSION
C          > =3 IMPRESSION DU TABLEAU NOSD
C          > =4 IDEM + LES TABLEAUX ASSOCIES A LA S.D
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMEUR: A.PERRONNET LAN189 ET IRIA  PARIS SEPTEMBRE 1977
C ......................................................................
      CHARACTER*4 CHAR4
      DIMENSION M(*),NOSD(*)
C
      IMPRIM = IINFO('I')
      IMPR1  = IABS(IMPR)
      IF ( IMPR1 .LT. 3 ) RETURN
      I = 0
      IF ( NTAC .EQ. 0 ) RETURN
      DO 10 J=1,NTAC
         NOMT = NOSD(I+1)
         NTY  = NOSD(I+4)
         L    = NOSD(I+3)
         CALL TYPCLA(NTY,NM1,NM2)
            WRITE (IMPRIM,106) J,NOMT,NM1,NM2,L
            WRITE (IMPRIM,107) (NOSD(I+K+4),K=1,18)
         IF ( IMPR1 .GT. 3 ) THEN
            CALL TROUVE(NYP,CHAR4(NOMT),IA1,LE,N,M)
            IF (IMPR1 .LT.8) L = MIN(L,20)
            CALL IMPTAB(M,M,M,M,NTY,IA1,L,CHAR4(NOMT))
         END IF
         I=I+22
   10 CONTINUE
C
C 106 FORMAT(' TABLE',I3,' : ',A4,' OF TYPE ',2A4,4X,', HAS ',I6,       #GB
C    +       ' WORDS')                                                  #GB
C 107 FORMAT(' CONTENTS OF THIS TABLE :   ',18A4)                       #GB
C
  106 FORMAT(' LE  TABLEAU',I3,' : ',A4,' DE TYPE ',2A4,4X,'A ',I6,     #F
     +       ' MOTS')                                                   #F
  107 FORMAT(' CONTENU DE CE TABLEAU  :   ',/,1X,18A4)                  #F
C
      END
