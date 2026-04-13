      SUBROUTINE CADKIJ(E,GLAM,GM,POIDS,IA,EPAISS,RA,AK)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C                         S.P. CADKIJ
C                         ------------
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C BUT: CALCUL DE POIDS*[AIJ]
C ----
C PARAMETRES D'ENTREE:
C --------------------
C     SURFAC    :SURFAC(1)=MODULE D'YOUNG
C                SURFAC(2)=COEFFICIENT DE POISSON
C                SURFAC(3)=LE N DE LA DECOMPOSITION PAR FOURIER
C                SURFAC(4)=LA VALEUR DE L'EPAISSEUR SI NOTEL=2
C     GLAM,GM   :DES MATRICES QUI SORTENT DU CALCUL DE L'ENERGIE
C      RA       :RACINE DETERMINENT
C     POIDS     :POIDS DU SCHEMA D'INTEGRATION NUMERIQUE
C     EPAISS    :EPAISSEUR DE LA COQUE TRIDIMENSIONNELLE AU POINT
C                D'INTEGRATION NUMERIQUE
C PARAMETRES DE SORTIE:
C ---------------------
C     AK        :LA MATRICE AK(7,7)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C PROGRAMMEUR: S.MEHREZ UNIV. DE NICE ET INRIA OCT. 1986
C ......................................................................
      DOUBLE PRECISION EPAISS,RA,GLAM(4,7),GM(4,7),POIDS,AK(28),AIJ,
     +                 E(4,4),C1,C2
      IF( IA .NE. 30 ) THEN
              C1 = EPAISS*RA
              C2 = (EPAISS**2)/12.D0
              ELSE
        IF( IA .EQ. 30 ) THEN
C        DERIVEE PAR RAPPORT A EPAISS
                 C1 = RA
                 C2=(EPAISS**2)/4.D0
         ENDIF
      ENDIF
C
      DO 30 I=1,7
      J1=I
      DO 20 J=J1,7
        AIJ = 0.
        DO 15 IA = 1,4
        DO 15 JA = 1,4
          AIJ= AIJ + C1*E(IA,JA)*(GLAM(IA,I)*GLAM(JA,J)
     +        +C2*GM(IA,I)*GM(JA,J))
   15   CONTINUE
      KI=(J*(J-1))/2+I
      AK(KI)=POIDS*AIJ
   20 CONTINUE
   30 CONTINUE
      END
