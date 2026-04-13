      SUBROUTINE TRITAB(NENTR,LENTR,NSORT,LSORT)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : METTRE DS LE TABLEAU NSORT TOUTES LES VAL DIFFERENTES DU TAB
C  ---   NENTR.LES 2 TAB CONTIENNENT DES ENTIERS
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : MARINA VIDRASCU    IRIA  JANVIER 1979
C  ...................................................................
      DIMENSION NENTR(*),NSORT(*)
  100 FORMAT(' %% ERREUR TRITAB : LE TABLEAU A TRIER EST DE LONG 0')
      IMPRIM = IINFO('I')
      IF(LENTR.NE.0) GO TO 1
      WRITE (IMPRIM,100)
    1 CONTINUE
      LSORT=1
      NSORT(LSORT)=NENTR(1)
      IF(LENTR.EQ.1) RETURN
C
      DO 2 I=2,LENTR
           N=NENTR(I)
           DO 3 J=1,LSORT
                IF(N.EQ.NSORT(J))  GO TO 2
    3      CONTINUE
           LSORT=LSORT+1
           NSORT(LSORT)=NENTR(I)
    2 CONTINUE
      END
