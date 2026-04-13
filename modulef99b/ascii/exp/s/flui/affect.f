      SUBROUTINE AFFECT(S1,S2)
C ----------------------------------------------------------------------
C
C    PROCEDURE CHARGEE D'AFFECTER AU VECTEUR VITESSE  S2
C                      LA VALEUR  DU VECTEUR VITESSE  S1
C
C
C ----------------------------------------------------------------------
C
C C BOURGOIN 1984
C ----------------------------------------------------------------------
      DOUBLE PRECISION S1(*),S2(*)
      COMMON/NSC002/NSTP,NSTU,NSTU2,NTRI,NSIU,NSFU,NSIP,NSFP
      DO 10 I=1,NSTU2
      S2(I)=S1(I)
   10 CONTINUE
      END
