      SUBROUTINE NOSFAC(NFACE,NPOIN,N1,N2,N3,N4,ISMAX,NUM)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                       S.P. NOSFAC
C                       -----------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT : DONNER DANS LE TABLEAU NFACE LE NUMERO NUM DE LA FACE DE
C ----- SOMMETS N1,N2,N3,N4
C
C PARAMETRES D'ENTREE :
C ---------------------
C NFACE      : TABLEAU DES FACES (CREE PAR CFACE3)
C NPOIN      : TABLEAU DES POINTEURS SUR LES SOMMETS (CREE PAR CFACE3)
C N1,N2,...  : NUMERO DES SOMMETS DE LA FACE
C
C PARAMETRES DE SORTIE :
C ----------------------
C ISMAX      : POSITION DU PLUS GRAND NUMERO DE SOMMET DE LA FACE
C              <0 SI LA FACE EST ORIENTEE DANS L'AUTRE SENS
C NUM        : NUMERO DE LA FACE DU TYPE DE LA FACE
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR : F.PISTRE            INRIA          10/06/83
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      DIMENSION NFACE(5,*),NPOIN(*),NS(4),NSS(4)
      COMMON/UNITES/LECTEU,IMPRIM,IFI(30)
 1000 FORMAT(' ERREUR NOSFAC : FACE INCONNUE : ',I6)
      NSS(1) = N1
      NSS(2) = N2
      NSS(3) = N3
      NSS(4) = N4
      NBSF   = 4
      IF (N4 .EQ. 0) NBSF = 3
C
C    RECHERCHE DU PLUS GRAND SOMMET
C    ------------------------------
      NSMAX = 0
      DO 5 IS=1,NBSF
         IF (NSS(IS) .LT. NSMAX) GO TO 5
         ISMAX = IS
         NSMAX = NSS(IS)
    5 CONTINUE
C
C    PERMUTATION DES SOMMETS ( + GRAND EN TETE )
C    -------------------------------------------
      DO 11 IS=1,NBSF
         IIS = ISMAX + IS - 1
         IF (IIS .GT. NBSF) IIS=IIS-NBSF
         NS(IS) = NSS(IIS)
   11 CONTINUE
      IF  = NPOIN(NS(1))
   10 CONTINUE
C
C    RECHERCHE DE LA FACE DANS LE TABLEAU NFACE
C    ------------------------------------------
      DO 30 J=2,NBSF
         DO 20 I=2,NBSF
            IF (NS(I) .EQ. IABS(NFACE(J,IF))) GO TO 30
   20    CONTINUE
         GO TO 40
   30 CONTINUE
      NUM = NFACE(5,IF)
C
C    ORIENTATION DE LA FACE
C    ----------------------
      IF (NS(2) .NE. IABS(NFACE(2,IF))) ISMAX = -ISMAX
      RETURN
   40 CONTINUE
      IF = NFACE(1,IF)
      IF (IF .GT. 0) GO TO 10
C
C    ERREUR : FACE NON TROUVEE
C    -------------------------
      WRITE(IMPRIM,1000) IF
      STOP
      END
