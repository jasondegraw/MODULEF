      SUBROUTINE ACTUAB(NE,NOE,NDIM,NCLRL,IBDC5,DBDC6,LATER,
     +           U,PENAL,R2AUX,R3AUX)
C ----------------------------------------------------------------
C     ACTUALISATION DU GRADIENT POUR TENIR COMPTE DE LA         I
C     PENALISATION DES CONDITIONS DE CONTACT                    I
C ----------------------------------------------------------------
C     PROGRAMMEUR: PATRICK LE TALLEC   M.R.C. MADISON (U.S.A.)
C ----------------------------------------------------------------
C   ENTREES :
C   ---------
C     NE                   NOMBRE D'ELEMENTS
C     NOE                  NOMBRE DE NOEUDS
C     NDIM                 DIMENSION DE L ESPACE
C     NCLRL                NOMBRE DE RELATIONS LINEAIRES DE CONTACT
C     IBDC5(1)             NUMERO DES D.L SUR CONTACT
C     DBDC6(1)             COEFFICIENTS DE RELATIONS DE CONTACT
C     LATER(NCLRL) .TRUE.  INDIQUE CONTACT UNILATERAL
C     U(NOE,3)             SOLUTION EN DEPLACEMENT
C     R2AUX(NDIM*NOE)      VALEUR INITIALE DU GRADIENT
C     PENAL                COEFFICIENT DE PENALISATION
C
C   SORTIES :
C   ---------
C     R2AUX(NOE*NDIM)      GRADIENT ACTUALISE
C
C   TABLEAUX AUXILIAIRES :
C   ----------------------
C     R3AUX(1)
C
C ....................................................................
      DOUBLE PRECISION DBDC6,U,UX,PENAL,R2AUX,R3AUX
      LOGICAL LATER(*)
      DIMENSION IBDC5(*),DBDC6(*),U(NOE,*),
     +          R2AUX(*),R3AUX(*)
C
      IF(NCLRL.EQ.0) RETURN
C     CALCULER LA VALEUR DES CONTRAINTES
      MODE = 1
      CALL EVALUJ(NDIM,NOE,U,NCLRL,IBDC5,DBDC6,LATER,R3AUX,
     +            MODE)
      DO 2 L = 1,NCLRL
         IF (LATER(L))  R3AUX(L) = R3AUX(L)**2
    2    R3AUX(L) = R3AUX(L)*PENAL
C     CORRIGER LE GRADIENT
      IA5 = 0
      IA6 = 0
      DO 3 L = 1,NCLRL
         NL = IBDC5(IA5+1)
         DO 10 I = 1,NL
            IDL        = (IBDC5(IA5+1+2*I)-1)*NOE+IBDC5(IA5+2*I)
            R2AUX(IDL) = R2AUX(IDL)+R3AUX(L)*DBDC6(IA6+1+I)
   10    CONTINUE
         IA5 = IA5+2*NL+1
         IA6 = IA6+NL+1
    3 CONTINUE
      END
