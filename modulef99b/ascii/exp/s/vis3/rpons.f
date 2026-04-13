      SUBROUTINE RPONS(IIN,IOUT,ISAUV,K)
C ----------------------------------------------------------------------
C PROGRAMMEUR : A. MARROCCO - INRIA - AVRIL 85
      CHARACTER*2 REPO
      CHARACTER*80 STRING
      K=1
      CALL LCARAS(IIN,ISAUV,STRING,80,NCAR)
      CALL DLBLKS(STRING,NCAR)
      REPO=STRING
      IF(REPO.EQ.'  ') K=0
      IF(REPO.EQ.'N ') K=0
      IF(REPO.EQ.'NO') K=0
      IF(REPO.EQ.'0 ') K=0
      IF(REPO.EQ.'00') K=0
      END
