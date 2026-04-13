      SUBROUTINE EVALUJ(NDIM,NOE,U,NCLRL,IBDC5,DBDC6,LATER,
     +           RPHI,MODE)
C ---------------------------------------------------------------
C    EVALUE L'ENERGIE ASSOCIEE A LA PENALISATION DU CONTACT    I
C ---------------------------------------------------------------
C    PROGRAMMEUR: PATRICK LE TALLEC   M.R.C. MADISON (U.S.A.)
C ---------------------------------------------------------------
C   ENTREES :
C   --------
C     NDIM                 DIMENSION DE L ESPACE
C     NCLRL                NOMBRE DE RELATIONS LINEAIRES DE CONTACT
C     IBDC5(1)             NUMERO DES D.L SUR CONTACT
C     DBDC6(1)             COEFFICIENTS DE RELATIONS DE CONTACT
C     LATER(NCLRL) .TRUE.  INDIQUE CONTACT UNILATERAL
C     U(NOE,NDIM)          SOLUTION EN DEPLACEMENT
C     MODE                  = 1 SI ON CALCULE LA FONCTION
C                           = 0 SI ON CALCULE LA DERIVEE
C
C   SORTIES :
C   ---------
C     RPHI(NCLRL)           VALEURS DES CONTRAINTES
C
C .................................................................
      DOUBLE PRECISION DBDC6,RPHI,U,UX
      LOGICAL LATER(*)
      DIMENSION IBDC5(*),DBDC6(*),RPHI(*),U(NOE,NDIM)
      IA5 = 0
      IA6 = 0
      IF(NCLRL.EQ.0) RETURN
      DO 1 L = 1,NCLRL
         NL = IBDC5(IA5+1)
         RPHI(L) = -DBDC6(IA6+1)*MODE
         DO 10 I = 1,NL
            IDIR    = IBDC5(IA5+1+2*I)
            INOD    = IBDC5(IA5+2*I)
            UX      = U(INOD,IDIR)
            RPHI(L) = RPHI(L)+DBDC6(IA6+1+I)*UX
   10    CONTINUE
         IF (LATER(L) .AND. MODE .EQ. 1) RPHI(L) = DMAX1(0.D0,RPHI(L))
         IA5 = IA5+2*NL+1
         IA6 = IA6+NL+1
    1 CONTINUE
      END
