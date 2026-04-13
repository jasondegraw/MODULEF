      SUBROUTINE TRTHD2(NOCAL,NOTEL,NMMAST,NTYTA,NINDI,NSTOC,X,Y,SURF,
     +                  LSURF,ARET,LARET,NDSDE,NOREF,AE)
C ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT: CALCUL DE LA MATRICE ELEMENTAIRE DE RAIDEUR POUR LE PROBLEME
C  ---  THERMIQUE EN DIMENSION 2 ELEMENT TRIANGULAIRE DROIT
C       METHODE HYBRIDE DUALE D'ORDRE 2
C  PARAMETRES D'ENTREE :   VOIR TR2P1D
C  -------------------
C    IGEO = 0 SI LES CARACTERISTIQUES GEOMETRIQUES DE L'ELEMENT
C             N'ONT PAS ETE CALCULEES , #0 SINON
C    IRAID = 0 SI LE PROGRAMME DE CALCUL DE LA MATRICE DE RAIDEUR
C              N'A PAS ETE EFFECTUE
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : P. LEGENDRE PARIS 6
C  ....................................................................
      DIMENSION X(*),Y(*),SURF(*),AE( *),ARET(*),NOREF(*),NOTEL(*)
      DIMENSION B(6,6)
      COMMON /THELA0 /IGEO,IRAID,ICHARG,IREST,FK1,FK2,FK3,FK4,FKDEL
     +              ,COT(3),AK1,AK2,AK3,A1M1(3),A2M1(10),
     +              AFLU(6,6),BFLU(106,6),FK(106,3),REST(6)
      DATA B /-0.5,-0.5, 1.0, 1.0, 0.0, 0.8,
     +         0.5, 0.0,-1.0, 0.0,-1.0, 0.8,
     +         0.0, 0.5, 0.0,-1.0, 1.0, 0.8,
     +         0.0,-2.0, 0.0,-2.0, 2.0,-0.8,
     +         2.0, 2.0, 2.0, 2.0, 0.0,-0.8,
     +        -2.0, 0.0,-2.0, 0.0,-2.0,-0.8/
C
C LA MATRICE B CORRESPONDANT AU TERME B(Q,L) EST INDEPENDANTE DE
C L'ELEMENT
C
      NMMAST = 21
      NSTOC  = 1
      IF ( NOCAL .LE. 1 ) THEN
         NMMAST = 21
         NTYTA  = 2
         NINDI  = 1
         NSTOC  = 1
         LSURF  = 3
         LARET  = 1
         RETURN
      END IF
      IF ( IGEO .LE. 0 ) THEN
C
C  CALCUL DES CARACTERISTIQUES GEOMETRIQUES DE L'ELEMENT
C  LORS DU PREMIER TRAITEMENT DE CELUI-CI E.I.:
C    1)MATRICE JACOBIENNE (FK1..FK4) ET |DET.JAC|(FKDEL)
C    2)LONGUEUR DES TROIS COTES
C
       FK1 = X(2)-X(1)
       FK2 = Y(2)-Y(1)
       FK3 = X(3)-X(1)
       FK4 = Y(3)-Y(1)
       FK5 = X(3)-X(2)
       FK6 = Y(3)-Y(2)
       FKDEL = FK1*FK4-FK2*FK3
       IF (FKDEL.LT.0) FKDEL=-FKDEL
       COT(1) = SQRT(FK1*FK1+FK2*FK2)
       COT(2) = SQRT(FK5*FK5+FK6*FK6)
       COT(3) = SQRT(FK3*FK3+FK4*FK4)
       IGEO = 1
      END IF
C
C  CALCUL DE L'INVERSE DE LA MATRICE A CORRESPONDANT AU TERME A(P,Q)
C  SOUS LA FORME DE DEUX BLOCS DIAGONAUX (2*2) (4*4) CONSERVES DS THELA0
C
C 31 CALCUL DE LA MATRICE AK DES COEFF. RAMENES A L'ELEMENT DE REFERENCE
C
C
      IF ( ABS(NOTEL(1)) .GE. 20 ) THEN
         XG     = (X(1)+X(2)+X(3))/3.
         YG     = (Y(1)+Y(2)+Y(3))/3.
         LONG   = 1
         IF ( NOTEL(1) .LT. 0 ) LONG = 3
         N      = 0
         CALL SPUTTH('COND',NDSDE,XG,YG,N,LONG,SURF(1))
      END IF
C
      IF ( NOTEL(1) .GT. 0 ) THEN
C        -- MATERIAU ISOTROPE
         SURF(3) = 0.
         SURF(2) = SURF(1)
      END IF
      D=FKDEL*(SURF(1)*SURF(2)-SURF(3)*SURF(3))
      AK1=(SURF(2)*FK1*FK1-2.*SURF(3)*FK1*FK2+SURF(1)*FK2*FK2)/D
      AK2=(SURF(2)*FK3*FK3-2.*SURF(3)*FK3*FK4+SURF(1)*FK4*FK4)/D
      AK3=(SURF(2)*FK1*FK3-SURF(3)*(FK1*FK4+FK2*FK3)+SURF(1)*FK2*FK4)/D
C
C     CALCUL ET INVERSION DES 2 BLOCS DIAG. DE A ->A1M1,A2M1
C
C        INVERSION DIRECTE DU PREMIER BLOC
C
      D=(AK1*AK2-AK3*AK3)/2.
      A1M1(1)=AK2/D
      A1M1(2)=-AK3/D
      A1M1(3)=AK1/D
C
C        CALCUL DU SECOND BLOC(4*4): A2
C
      A2M1(1)=AK1
      A2M1(2)=-AK3/2.
      A2M1(3)=AK2
      A2M1(4)=(AK3-AK1)/2.
      A2M1(5)=(AK2-AK3)/2.
      A2M1(6)=AK1+AK2-2.*AK3
      A2M1(7)=(2.*AK3-AK1)/5.
      A2M1(8)=(2.*AK3-AK2)/5.
      A2M1(9)=(AK2-AK1)/5.
      A2M1(10)=2.*(AK1+AK2-AK3)/5.
C
C        INVERSION DU SECOND BLOC PAR CHOLESKI->A2M1
C
      EPS =1.0E-05
      CALL SYMINV(A2M1,4,EPS,IER)
C
C  CALCUL DE LA MATRICE DE RAIDEUR:(TRANSP(B)*INV(A)*B)/9
C
      IE=1
      DO 10 J=1,6
        AFLU(1,J)=A1M1(1)*B(1,J)+A1M1(2)*B(2,J)
        AFLU(2,J)=A1M1(2)*B(1,J)+A1M1(3)*B(2,J)
        K1=0
        DO 11 K=3,6
           AFLU(K,J)=0
           K2=K1
           DO 12 L=3,K
             K2=K2+1
   12        AFLU(K,J)=AFLU(K,J)+A2M1(K2)*B(L,J)
           IF (K.EQ.6) GOTO 11
           K3=K+1
           DO 20 L=K3,6
             K2=K2+L-3
   20        AFLU(K,J)=AFLU(K,J)+A2M1(K2)*B(L,J)
           K1=K1+K-2
   11      CONTINUE
        DO 13 I=1,J
           AE(IE)=0
           DO 14 K=1,6
   14        AE(IE)=AE(IE)+AFLU(K,J)*B(K,I)
           AE(IE)=AE(IE)/9.
   13      IE=IE+1
   10   CONTINUE
C
C  ADJONCTION DU TERME DE BORD  ECHANGE CONSTANT PAR ARETE
C
        DO 100 I=1,3
           IF ( ABS(NOTEL(I+1)) .GE. 20 ) THEN
               IF( I .NE. 3 ) THEN
                  IS=I+1
               ELSE
                  IS=1
               ENDIF
               XG     = ( X(I) + X(IS) ) / 2.
               YG     = ( Y(I) + Y(IS) ) / 2.
               LONG   = 1
               N      = 0
               CALL SPUTTH('ECHA',NOREF(I),XG,YG,N,LONG,ARET(I))
           END IF
  100 CONTINUE
C
      DO 50 I=1,3
        IF ( NOREF(I) .EQ. 0 ) GO TO 50
           C=(COT(I)*ARET(I))/15.
           IS=I+1
           IT=I
           IF ( I .NE. 3 ) GO TO 51
           IS=1
           IT=-2
   51      K1=(I*(I+1))/2
           K2=(IS*(IS+1))/2
           K3=((I+2)*(I+3))/2
           AE(K1)=AE(K1)+2.*C
           AE(K2)=AE(K2)+2.*C
           AE(K1+IT)=AE(K1+IT)-C/2.
           AE(K3+I)=AE(K3+I)+C
           AE(K3+IS)=AE(K3+IS)+C
           AE(K3+I+3)=AE(K3+I+3)+8.*C
   50   CONTINUE
      IRAID = 1
      END
