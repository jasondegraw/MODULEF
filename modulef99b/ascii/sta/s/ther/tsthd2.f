      SUBROUTINE TSTHD2 (NOCAL,NOTELF,NMMAST,NTYTA,NINDI,NSTOC,X,Y,
     +                   SURF,LSURF,
     +                   ARET,LARET,NDSDE,NOREF,NDSM,SM)
C *******************************************************************
C              SOUS PROGRAMME TSTHD2
C ******************************************************************
C BUT: CALCUL DU SECOND MEMBRE ELEMENTAIRE
C      POUR LE PROBLEME THERMIQUE EN DIMENSION 2
C      ELEMENT TRIANGULAIRE DROIT
C      METHODE HYBRIDE DUAL D'ORDRE 2
C ******************************************************************
C SIGNIFICATION DES PARAMETRES:
C   -NOCAL: OPTION DE CALCUL
C   -X,Y  :TABLEAUX DES COORDONNEES DES SOMMETS
C   -SURF :TABLEAU DES COEFFICIENTS DE CONDUCTIVITE
C   -LSURF:     -SA LONGUEUR=3
C   -ARET :TABLEAU DES COEFFICIENTS DE TRANSFERT
C   -LARET:     -SA LONGUEUR=3
C   -SM   :SECONDS MEMBRES
C   -NDSM       -LEUR NOMBRE
C   -NMMAST     -LEUR LONGUEUR=6
C   -NTYTA      -LEUR TYPE=REEL SIMPLE
C   -NINDI      -LE NOMBRE DE LEURS INDICES=2
C   -NSTOC      -LEUR TYPE DE STOCKAGE=NON SYMETRIQUE
C   -NOREF:REFERENCES DES SOMMETS ET DES COTES DE L'ELEMENT
C ******************************************************************
C
C
      DIMENSION X(*),Y(*),SURF(NDSM,*),ARET(NDSM,*),NOREF(*),SM(NDSM,*)
      DIMENSION B(6,6),A1P(6,3),F1P(6),NOTELF(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
      COMMON /THELA0/IGEO,IRAID,ICHARG,IREST,FK1,FK2,FK3,FK4,FKDEL,
     +               COT(3),AK1,AK2,AK3,A1M1(3),A2M1(10),AFLU(6,6),
     +               BFLU(106,6),FK(106,3),REST(6)
      DATA B /-0.5,-0.5, 1.0, 1.0, 0.0, 0.8,
     +         0.5, 0.0,-1.0, 0.0,-1.0, 0.8,
     +         0.0, 0.5, 0.0,-1.0, 1.0, 0.8,
     +         0.0,-2.0, 0.0,-2.0, 2.0,-0.8,
     +         2.0, 2.0, 2.0, 2.0, 0.0,-0.8,
     +        -2.0, 0.0,-2.0, 0.0,-2.0,-0.8/
 1000 FORMAT(5X,'LE SECOND MEMBRE DOIT ETRE CALCULE APRES LA MATRICE DE
     +RAIDEUR')
C
      GOTO (1,2) ,NOCAL
    1 NMMAST=6*NDSM
      NTYTA=2
      NINDI=2
      NSTOC=-1
      LSURF=3*NDSM
      LARET=3*NDSM
      RETURN
    2 IF (IRAID.NE.0) GOTO 3
      WRITE (IMPRIM,1000)
      STOP
C
C     CALCUL DE LA MATRICE A1P INDEPENDANTE DES DONNEES CONCERNANT
C     LE SECOND MEMBRE
C
    3   NMMAST=6*NDSM
        NSTOC=-1
      A1P(1,1)=-AK1/6.
      A1P(1,2)=0.
      A1P(1,3)=-AK3/6.
      A1P(2,1)=-AK3/6.
      A1P(2,2)=0.
      A1P(2,3)=-AK2/6.
      A1P(3,1)=(9.*AK1-6.*AK3)/120.
      A1P(3,2)=-(AK1+2.*AK3)/120.
      A1P(3,3)=(37.*AK1-22.*AK3)/120.
      A1P(4,1)=(37.*AK2-22.*AK3)/120.
      A1P(4,2)=-(AK2+2.*AK3)/120.
      A1P(4,3)=(9.*AK2-6.*AK3)/120.
      A1P(5,1)=(13.*AK1-44.*AK3+31.*AK2)/120.
      A1P(5,2)=(AK1-AK2)/40.
      A1P(5,3)=(-31.*AK1+44.*AK3-13.*AK2)/120.
      A1P(6,1)=-(7.*AK1-13.*AK3+AK2)/90.
      A1P(6,2)=-(AK1-AK3+AK2)/90.
      A1P(6,3)=-(AK1-13.*AK3+7.*AK2)/90.
C
C     BOUCLE SUR LES SECONDS MEMBRES
C
      IF ( ABS(NOTELF(1)) .GE. 20 ) THEN
         DO 100 I=1,3
            J = I + 1
            IF ( I .EQ. 3 ) J = 1
            XG = ( X(I) + X(J) ) / 2.
            YG = ( Y(I) + Y(J) ) / 2.
            ZG = 0.
            CALL SPUTTH('SOUR',NDSDE,XG,YG,ZG,NDSM,SURF(1,I))
  100    CONTINUE
      ENDIF
C
       DO 200 I=1,3
           IF ( ABS(NOTELF(I+1)) .GE. 20 ) THEN
               IF( I .NE. 3 ) THEN
                  IS=I+1
               ELSE
                  IS=1
               ENDIF
C              FORMULE DE SIMPSON : LES 2 SOMMETS PUIS LE MILIEU
               XG     = X(I)
               YG     = Y(I)
               ZG     = 0.
               J      = 3 * I
               CALL SPUTTH('FLUX',NOREF(I),XG,YG,ZG,NDSM,ARET(1,J-2))
               XG     = X(IS)
               YG     = Y(IS)
               CALL SPUTTH('FLUX',NOREF(I),XG,YG,ZG,NDSM,ARET(1,J-1))
               XG     = ( X(I) + X(IS) ) / 2.
               YG     = ( Y(I) + Y(IS) ) / 2.
               CALL SPUTTH('FLUX',NOREF(I),XG,YG,ZG,NDSM,ARET(1,J))
           END IF
  200 CONTINUE
C
      DO 4 N=1,NDSM
C
C 1      CALCUL DU VECTEUR FK
C
         FK(N,1) = FKDEL * SURF(N,1)
         FK(N,2) = FKDEL * SURF(N,2)
         FK(N,3) = FKDEL * SURF(N,3)
C
C 2      CALCUL DU VECTEUR -F1P=A1P*FK
C
         DO 5 I=1,6
            F1P(I)=0
            DO 6 J=1,3
    6         F1P(I)=F1P(I)+A1P(I,J)*FK(N,J)
    5    CONTINUE
C
C 3      CALCUL DU VECTEUR BFLU(N,.)=-AM1*F1P
C        STOCKE DANS THELA0 POUR LE CALCUL DU FLUX
C
         BFLU(N,1)=A1M1(1)*F1P(1)+A1M1(2)*F1P(2)
         BFLU(N,2)=A1M1(2)*F1P(1)+A1M1(3)*F1P(2)
         BFLU(N,3)=A2M1(1)*F1P(3)+A2M1(2)*F1P(4)+
     +             A2M1(4)*F1P(5)+A2M1(7)*F1P(6)
         BFLU(N,4)=A2M1(2)*F1P(3)+A2M1(3)*F1P(4)+
     +             A2M1(5)*F1P(5)+A2M1(8)*F1P(6)
         BFLU(N,5)=A2M1(4)*F1P(3)+A2M1(5)*F1P(4)+
     +             A2M1(6)*F1P(5)+A2M1(9)*F1P(6)
         BFLU(N,6)=A2M1(7)*F1P(3)+A2M1(8)*F1P(4)+
     +             A2M1(9)*F1P(5)+A2M1(10)*F1P(6)
C
C 4      CALCUL DU VECTEUR -F2P STOCKE DANS SM
C
         SM(N,1)=-5.*(FK(N,1)+FK(N,3))/36.
         SM(N,2)=(7.*FK(N,1)+FK(N,2))/36.
         SM(N,3)=(FK(N,2)+7.*FK(N,3))/36.
         SM(N,4)=FK(N,1)/9.
         SM(N,5)=FK(N,2)/9.
         SM(N,6)=FK(N,3)/9.
C
C 5      CALCUL DU SECOND MEMBRE
C
C        SM(N,.)=SM(N,.)+TRANSP(B)*BFLU(N,.)
C
         DO 7 I=1,6
            DO 8 J=1,6
    8          SM(N,I)=SM(N,I)+B(J,I)*BFLU(N,J)/3.
    7    CONTINUE
C
C 6      ADJONCTION DU TERME DE BORD : -F2G
C
         DO 10 I=1,3
            IF( NOREF(I) .GT. 0 ) THEN
               IS=I+1
               IF(IS.EQ.4) IS=1
               J=3*I
               C=COT(I)/6.
               SM(N,I)  =SM(N,I ) +  C * ARET(N,J-2)
               SM(N,IS) =SM(N,IS) +  C * ARET(N,J-1)
               SM(N,I+3)=SM(N,I+3)+4*C * ARET(N,J)
            ENDIF
   10    CONTINUE
    4 CONTINUE
      ICHARG=1
      END
