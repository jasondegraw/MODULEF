      SUBROUTINE SELECC(IELEM,IEL,INDIC,LINDIC,NDSDE,IELSEC)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : SELECTIONNER SELON IELEM LES ELEMENTS A TRAITER
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  IELEM  : 1 : TOUS LES ELEMENTS
C           2 : LES ELEMENTS DE N1 A N2 ( INDIC(*) )
C           3 : LES ELEMENTS DE NUMEROS STOKES DANS INDIC(1:*)
C           4 : LES ELEMENTS DE SOUS-DOMAINES STOKES DANS INDIC(1:*)
C  IELSEC : OUT 0 : NON SELECTIONNE , 1 SINON
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR :  PL.GEORGE B. MULLER   INRIA 1987
C  ...................................................................
      DIMENSION INDIC(*)
C        ---   SELECTION DES ELEMENTS A TRAITER :
      IELSEC = 0
      IF ( IELEM . EQ. 1 ) THEN
         IELSEC = 1
      ELSE IF ( IELEM .EQ. 2 ) THEN
         IEL3 = INDIC(1)
         IEL4 = INDIC(2)
         IEL1 = MIN ( IEL3,IEL4 )
         IEL2 = MAX ( IEL3,IEL4 )
         IF ( IEL .GE. IEL1 .AND. IEL .LE. IEL2 ) IELSEC = 1
      ELSE IF ( IELEM .EQ. 3 ) THEN
         DO 10 JEL=1,LINDIC
           IF ( IEL .EQ. INDIC(JEL) ) THEN
              IELSEC = 1
              GO TO 11
           END IF
   10    CONTINUE
   11    CONTINUE
      ELSE IF ( IELEM .EQ. 4 ) THEN
         DO 12 JEL=1,LINDIC
            IF ( NDSDE .EQ. INDIC(JEL) ) THEN
               IELSEC = 1
               GO TO 13
            END IF
   12    CONTINUE
   13    CONTINUE
      END IF
      END
