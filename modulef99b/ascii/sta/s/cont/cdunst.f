      SUBROUTINE CDUNST (NNCV,NBNZA,COOR)
C
C=======================================================================
C     BUT : ON RECHERCHE LES ZONES DE CONTACT VIS A VIS (LES PREMIERS
C           NOEUDS DES DEUX ZONES ONT LEURS COORDONNEES CONFONDUES).
C           SI ON EN TROUVE, ON EST EN PRESENCE D'UN PROBLEME DE CONTACT
C           SANS PENETRATION DE DEUX SOLIDES DEFORMABLES.
C-----------------------------------------------------------------------
C     AUTEUR  J.-C. LATIL  CNRS-LMA, EQUIPE MMN, FEVRIER 1992          :
C-----------------------------------------------------------------------
C
      LOGICAL          CDUNS
      INTEGER          FIN,NBNZA(2,NBZC),NNCV(2,NBNC)
      DOUBLE PRECISION COOR(2,*),X0,Y0
      COMMON /CTFPAR/  CTFPA1(4),NBZCS,NBZC,CTFPA2,NBNC,CTFPA3(7)
      COMMON /CTFLOG/  CTFLO1(2),CDUNS,CTFLO2(12)
C
      NBZCS = 0
      CDUNS = .FALSE.
      IF (NBZC.EQ.1)  RETURN
C
      FIN = NBNZA(1,1)+1
      NDR = NNCV (1,  1)
      NDI = NNCV (1,FIN)
      X0  = COOR(1,NDI) - COOR(1,NDR)
      Y0  = COOR(2,NDI) - COOR(2,NDR)
      IF (DSQRT (X0*X0 + Y0*Y0) .LT. 1.D-10)  THEN
         NBZCS = NBZC
         CDUNS = .TRUE.
      END IF
C
      END
