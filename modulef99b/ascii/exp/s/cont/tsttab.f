      SUBROUTINE TSTTAB (NOMT,M)
C
C***********************************************************************
C     BUT : IMPRESSION DU CONTENU D'UN TABLEAU QUELCONQUE, RETROUVE PAR
C           SON IDENTIFICATEUR.
C-----------------------------------------------------------------------
C     PROGRAMMEUR J.-C. LATIL CNRS-LMA, MARSEILLE  JUIN 1989           :
C-----------------------------------------------------------------------
C
      CHARACTER*4      CHAR1*1,NOMT
      INTEGER          M(*)
C
      IMPRIM=IINFO ('I')
C
      CALL TROUVE (NTYPT,NOMT,IAT,LT,NUMC,M)
C
      IF (IAT.EQ.0)  THEN
         WRITE (IMPRIM,'(///10X,''ON DEMANDE L''''IMPRESSION DU TABLEAU 
     .D''''IDENTIFICATEUR '',A4,/10X,'' QUI N''''EST PAS DANS LES TABLES
     ....'')')   NOMT
         RETURN
      END IF
      IF (LT.EQ.0)  THEN
         WRITE (IMPRIM,'(///10X,''ON DEMANDE L''''IMPRESSION DU TABLEAU 
     .D''''IDENTIFICATEUR '',A4,'' QUI EST VIDE...''/10X,''TYPE : '',I2)
     .')   NOMT,NTYPT
         RETURN
      END IF
C
      IF (NTYPT.EQ.1)  THEN
         CHAR1 = NOMT(4:4)
         IF (CHAR1.NE.'%')  THEN
            CALL ECR001 (NOMT,M(IAT),LT)
         ELSE
            CALL ECRCAL (NOMT,M(IAT),LT)
         END IF
      ELSE IF (NTYPT.EQ.2)  THEN
         CALL ECR002 (NOMT,M(IAT),LT)
      ELSE IF (NTYPT.EQ.3)  THEN
         CALL ECR003 (NOMT,M(IAT),LT)
      ELSE IF (NTYPT.EQ.4)  THEN
         IF ((LT/18)*18.EQ.LT)  LT = LT/18
         CALL ECR004 (NOMT,M(IAT),LT)
      ELSE IF (NTYPT.EQ.5)  THEN
         CALL ECR005 (NOMT,M(IAT),LT/2)
      END IF
C
      END
