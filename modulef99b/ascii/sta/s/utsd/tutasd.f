      SUBROUTINE TUTASD(M,NOSD,NTASD)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : RETIRE DES TABLES LES TABLEAUX ASSOCIES A LA S.D
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PARAMETRES D ENTREE :
C  -------------------
C  NOSD  : TABLEAU UN DE LA S.D. ( VOIR BROCHURE 2 )
C  NTASD : NOMBRE DE TABLEAUX ASSOCIES A LA S.D
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : M. VIDRASCU  INRIA
C  ...................................................................
      CHARACTER*4 CHAR4
      DIMENSION M(*),NOSD(*)
C
      IF(NTASD.EQ.0) RETURN
      I=0
      DO  10  J=1,NTASD
          NNOM=NOSD(I+1)
          CALL TUER(CHAR4(NNOM),M)
          NOSD(I+2)=0
          I=I+22
   10 CONTINUE
      END
