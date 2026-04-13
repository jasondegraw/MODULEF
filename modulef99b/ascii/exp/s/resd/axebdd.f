      SUBROUTINE AXEBDD(NTDL,NDSM,A,B,X)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                  S.P. AXEBDD
C                   --------
C +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++L
C BUT : CALCUL DE X TEL QUE A * X = B
C ----- A MATRICE DIAGONALE , B(NDSM,NTDL) LES SECONDS MEMBRES
C       X(NDSM,NTDL) LA SOLUTION
C       TOUTES LES VARIABLES REELLES SIMPLE PRECISION
C
C PARAMETRES D ENTREE :
C ---------------------
C NTDL  : ORDRE DE LA MATRICE A
C NDSM  : NBRE DES SECONDS MEMBRES
C A     : MATRICE DIAGONALE A(NTDL)
C B     : SECONDS MEMBRES
C
C PARAMETRE-RESULTAT:
C -------------------
C X     : SOLUTIONS DE A * X = B
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : A.PERRONNET LAN189 ET IRIA SEPTEMBRE 1978
C ......................................................................
      DOUBLE PRECISION A,B,X
      PARAMETER (EPS = 1.E-06)
      DIMENSION A(*),B(NDSM,*),X(NDSM,*)
C
      IMPRIM=IINFO('IMPRIME')
      DO 1 I=1,NTDL
         IF ( ABS(A(I)) .LE.  EPS) THEN
            WRITE (IMPRIM,3) I
            CALL ARRET(3) 
         ELSE
            DO 2 N=1,NDSM
                X(N,I)=B(N,I)/A(I)
    2       CONTINUE
         END IF
    1 CONTINUE
C
C   3 FORMAT(' ERROR AXEBDD : THE',I12,'-TH DIAGONAL COEFF OF ',        #GB
C    +       'A IS ZERO. A*X=B NOT INVERSABLE'/1X,130('%'))             #GB
C
    3 FORMAT(' ERREUR AXEBDD : LE',I12,'-EME COEFF DIAGONAL DE ',       #F
     +       'A EST NUL.A*X=B NON INVERSIBLE'/1X,130('%'))              #F
      END
