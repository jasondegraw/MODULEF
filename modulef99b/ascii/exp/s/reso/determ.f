      SUBROUTINE DETERM(N,ADRESS,INTERN,E,I0)
C    DONNEES
C           N ENTIER;NOMBRE DE DEGRES DE LIBERTES
C           INTERN TABLEAU LOGIQUE ;VRAI SI LE D.L. EST A ELIMINER
C
C            ADRESS(1:N+1) TABLEAU ENTIER ADRESSE DES COEFFICIENTS
C                                                     DIAGONAUX
C            M(1:ADRESS(N+1)) TABLEAU REEL;CONTIENT LES COEFFICIENTS DE
C                           LA MATRICE
C
C            E ENTIER NUMERO DE LA LIGNE EXTERNE
C    RESULTAT
C             I0 ENTIER +PETIT ENTIER TEL QUE  INTERN(I) ET MIE OU MEI
C                                                        /=0
C    DECLARATION
C
C     VARIABLES INTERMEDIAIRES
      INTEGER N,ADRESS(*),E,I0
      LOGICAL INTERN(*)
      INTEGER P,J
      LOGICAL CONSOR
      P=E+1+ADRESS(E)-ADRESS(E+1)
      J=P
C     TANT QUE J<= N ET NON.INTERN(J) REPETER (1)
    2 IF(J.GT.N.OR.INTERN(J)) GOTO 1
      J=J+1
      GOTO 2
    1    IF(J.GT.E) GOTO 3
C     FIN TANT QUE                             (1)
         I0=J
         GOTO 4
C        J EST LE +PETIT D.L.INTERNE > E OU J=N+1
    3    CONSOR=.FALSE.
C        TANT QUE J<= N ET NON CONSOR REPETER  (2)
    6    IF(J.GT.N.OR.CONSOR) GOTO 5
              IF(.NOT.INTERN(J)) GOTO 7
              P=ADRESS(J)-ADRESS(J+1)+J+1
                   IF(P.GT.E) GOTO 7
                   CONSOR=.TRUE.
    7         J=J+1
         GOTO 6
C        FIN TANT QUE                          (2)
    5    I0=J-1
    4  RETURN
       END
