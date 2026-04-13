      SUBROUTINE CLIMII(NTY,NOEFI,IFRON,NTDL,MUA4,LMUA5,AMUA5,DMUA5,VTG,
     &                  NCART,JLOG)
C .....................................................................
C BUT : PRISE EN COMPTE DES C.L SUR LA MATRICE
C ---   PENALISATION DU COEFF DIAGONAL  (POUR PREP SOUS-DOMAINES)
C .....................................................................
C PROGRAMMEUR : MARINA VIDRASCU INRIA 1989
C .....................................................................
      DOUBLE PRECISION DMUA5
      DIMENSION MUA4(0:NTDL),AMUA5(LMUA5),DMUA5(LMUA5),IFRON(NOEFI,2)
     &          ,JLOG(NCART)
C
      IF (NTY .EQ. 2) THEN
         DO 1 J = 1,NOEFI
         IFR   =   0
         DO 111 I = 1,NCART
            IF(JLOG(I) .EQ. IFRON(J,1)) THEN
               IFR =1
               GO TO 11
            END IF
 111     CONTINUE
 11      IF (IFR.EQ.0)
     &     AMUA5(MUA4(IFRON(J,1))) = VTG*AMUA5(MUA4(IFRON(J,1)))
  1      CONTINUE
      ELSE
         DO 2 J = 1,NOEFI
         IFR   =   0
         DO 222 I = 1,NCART
            IF(JLOG(I) .EQ. IFRON(J,1)) THEN
               IFR =1
               GO TO 22
            END IF
 222     CONTINUE
 22      IF (IFR.EQ.0) THEN
            DMUA5(MUA4(IFRON(J,1))) = VTG*DMUA5(MUA4(IFRON(J,1)))
         ENDIF
  2      CONTINUE
      END IF
      END
