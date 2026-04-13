      SUBROUTINE CORREC( MOT )
C ......................................................................
C BUT : CORRIGER(DANS UNE CERTAINE MESURE) LA SYNTAXE DES MOTS ENTRES
C       AU CLAVIER  ( ABREGE !!! )
C ......................................................................
C ENTREE : MOT  : CHAINE DE CARACTERES CONTENANT LE MOT
C SORTIE : MOT  : LE MOT CORRIGE
C                 CONVERSION EN MAJUSCULE
C ......................................................................
C AUTEURS : A.GOLGOLAB ET X.DENG  ENS-CACHAN  DEC 1987
C ......................................................................
C
      CHARACTER*(*) MOT
      INTEGER LONG,I,POSD,IC,OLDLON
      CHARACTER*1 C
C
      IF ( MOT .EQ. ' ' ) RETURN
      LONG = LEN(MOT)
C
    2 CONTINUE
      IF ( MOT(1:1) .EQ. ' ' ) THEN
         LONG = LONG -1
         MOT(1:LONG) = MOT(2:LONG)//' '
         GOTO 2
      ENDIF
C - CONVERTIR EN MAJUSCULE ET LA POSITION DU DERNIER CARACTERE -
C      OLDLON = LONG      OPTIM
      DO 1 I= 1 , LONG
         C = MOT(I:I)
C         IF ( C .NE. ' ' ) POSD = I     OPTIM
         IC = ICHAR(C)
         IF ( IC.GE.97 .AND. IC.LE.122 ) MOT(I:I) = CHAR(IC-32)
   1  CONTINUE
      END
