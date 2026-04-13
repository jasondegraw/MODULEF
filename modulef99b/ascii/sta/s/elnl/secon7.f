      SUBROUTINE SECON7(M,F,X,Y,Z,P,NOREF,NONEU,IPRES,NBPRE,NOPRE,
     +   FONINT,EFFORT)
C ...................................................................
C
C           CALCULE LE SECOND MEMBRE LOCAL SUR UN ELEMENT L PAR
C           P(I)=SOMME(2*PI*X*F(X)*PHII)-COEF(I,J)*XX(J)
C           PUIS AJOUTE LES INTEGRALES DE SURFACE
C
C -------------------------------------------------------------------
C                       ENTREES
C                      =========
C         F(3,3)             : VALEURS DES FORCES AUX NOEUDS
C         X(3),Y(3),Z(3)     : COORDONNEES DES NOEUDS
C         NOREF(3)           : NUMERO DE REFERENCE DES ARETES
C         EFFORT(I,J,X,Y,Z)  : FONCTION FOURNIE PAR L UTILISATEUR
C                              QUI DONNE LES VALEURS DES
C                              FORCES SURFACIQUES
C
C                      SORTIES
C                      =======
C          P(3,7)            : SECOND MEMBRE
C -------------------------------------------------------------------
C
      DOUBLE PRECISION F(3,3),P(3,7),EFFORT
      DIMENSION M(*),X(3),Y(3),Z(3),X1(7),NOREF(3),IND(3,3),NONEU(7),
     +          IPRES(*),NOPRE(*)
      LOGICAL FONINT
      EXTERNAL EFFORT
      DATA PI/3.1415925/
      DATA IND/1,2,4,2,3,5,3,1,6/
C
C     INITIALISATION
C     --------------
      DO 1 J=1,3
         DO 11 I =1,7
            P(J,I)=0.0
   11    CONTINUE
         DO 12 I = 1,3
            IF (FONINT) THEN
               F(J,I) = EFFOR1(M,J,-1,X(I),Y(I),Z(I))
            ELSE
               F(J,I) = EFFORT(J,-1,X(I),Y(I),Z(I))
            END IF
   12    CONTINUE
    1 CONTINUE
C
C     INTEGRALES DE VOLUME PAR NEWTON A 7 POINTS
C     ------------------------------------------
      C15=2./15.
      SURF=((X(1)-X(2))*(Y(1)-Y(3))-(X(1)-X(3))*(Y(1)-Y(2)))*PI
      DO 20 J =1,3
         P(J,1)=P(J,1)+SURF*.05*X(1)*F(J,1)
         P(J,2)=P(J,2)+SURF*.05*X(2)*F(J,2)
         P(J,3)=P(J,3)+SURF*.05*X(3)*F(J,3)
         P(J,4)=P(J,4)+SURF*C15*.25*(X(1)+X(2))*(F(J,1)+F(J,2))
         P(J,5)=P(J,5)+SURF*C15*.25*(X(2)+X(3))*(F(J,2)+F(J,3))
         P(J,6)=P(J,6)+SURF*C15*.25*(X(3)+X(1))*(F(J,3)+F(J,1))
         P(J,7)=P(J,7)+SURF*.05*(X(1)+X(2)+X(3))*(F(J,1)+F(J,2)+F(J,3))
C
C        INTEGRALES DE SURFACES
C        ----------------------
         DO 2 IFACE=1,3
            IF (NOREF(IFACE) .NE. 0) THEN
               I1=IND(1,IFACE)
               I2=IND(2,IFACE)
               I3=IND(3,IFACE)
               SURF=SQRT((X(I1)-X(I2))**2+(Y(I1)-Y(I2))**2)*PI/3.
               X33=(X(I1)+X(I2))*.5
               Y33=(Y(I1)+Y(I2))*.5
               Z33=0.
               IF (FONINT) THEN
                  P(J,I1)=P(J,I1)+SURF*X(I1)*EFFOR1(M,J,NOREF(IFACE),
     +                        X(I1),Y(I1),Z(I1))
                  P(J,I2)=P(J,I2)+SURF*X(I2)*EFFOR1(M,J,NOREF(IFACE),
     +                        X(I2),Y(I2),Z(I2))
                  P(J,I3)=P(J,I3)+SURF*X33*4.*EFFOR1(M,J,NOREF(IFACE),
     +                         X33,Y33,Z33)
              ELSE
                  P(J,I1)=P(J,I1)+SURF*X(I1)*EFFORT(J,NOREF(IFACE),
     +                        X(I1),Y(I1),Z(I1))
                  P(J,I2)=P(J,I2)+SURF*X(I2)*EFFORT(J,NOREF(IFACE),
     +                        X(I2),Y(I2),Z(I2))
                  P(J,I3)=P(J,I3)+SURF*X33*4.*EFFORT(J,NOREF(IFACE),
     +                         X33,Y33,Z33)
              END IF
              DO 31 IP = 1,NBPRE
                 IF (NOREF(IFACE) .EQ. NOPRE(IP) .AND. J .EQ. 1) THEN
                    IPRES(2)      = IPRES(2) + 1
                    IDEB          = IPRES(1) + 1
                    IPRES(IDEB)   = NOREF(IFACE)
                    IPRES(IDEB+1) = 2
                    IPRES(IDEB+2) = NONEU(I1)
                    IPRES(IDEB+3) = NONEU(I2)
                    IPRES(IDEB+4) = NONEU(I3)
                    IPRES(1)      = IPRES(1) + 5
                    GO TO 2
                 END IF
   31      CONTINUE
           END IF
    2    CONTINUE
   20 CONTINUE
      END
