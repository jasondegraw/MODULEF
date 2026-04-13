      SUBROUTINE PROXCO(R,V,B,N,RR,VV,BB,RR1,VV1,BB1)
C *********************************************************************
C BUT : SUBROUTINE UTILISER DANS LE PROGRAMME DE TEST DE L'
C          IMPLEMENTATION  D'UN PERIPHERIQUE GRAPHIQUE
C *********************************************************************
      INTEGER ICOUL,I,N
      REAL R(0:N),V(0:N),B(0:N),RR,VV,BB,RR1,VV1,BB1
      REAL DD,DD1,DD2,DD3
      DD = RINFO('GRAND')
      IF(N.GT.2)THEN
        DO 10 I=0,N
          DD1=(RR-R(I))**2+(VV-V(I))**2+(BB-B(I))**2
          DD1=SQRT(DD1)
          DD2=MAX(ABS(RR-R(I)),ABS(VV-V(I)),ABS(BB-B(I)))
          DD3=(ABS(RR-R(I))+ABS(VV-V(I))+ABS(BB-B(I))) /3.
          DD1=MIN(DD1,DD2,DD3)
          IF(DD1.LT.DD)THEN
            ICOUL=I
            DD=DD1
          ENDIF
   10   CONTINUE
      ELSE
        IF(RR.EQ.R(0).AND.VV.EQ.V(0).AND.BB.EQ.B(0))THEN
          ICOUL=0
        ELSE
          ICOUL=1
        ENDIF
      ENDIF
C     DISTANCES ENTRE LES COULEUR QUE L'ON A TROUVE (ICOUL) ET CELLE
C      TROUVEE PAR LE SYSTEM (RR1,VV1,BB1) AVEC LA COULEUR DEMANDEE
C                (RR,VV,BB)
      DD1=(RR-R(ICOUL))**2+(VV-V(ICOUL))**2+(BB-B(ICOUL))**2
      DD1=SQRT(DD1)
      DD2=(RR-RR1)**2+(VV-VV1)**2+(BB-BB1)**2
      DD2=SQRT(DD2)
      IF(DD1.LT.DD2)THEN
        PRINT*,' WARNING PROXCO : ON PEUT SE RAPPROCHER ',
     +   ' DAVANTAGE DE LA COULEUR DEMANDEE'
        PRINT*,'     COULEUR DEMANDEE:'
     +                    ,'  R=',RR,' V=',VV, ' B=',BB
        PRINT*,'     COULEUR TROUVEE PAR LE SYSTEM:'
     +                    ,' R=',RR1,' V=',VV1, ' B=',BB1
        PRINT*,'     COULEUR PLUS PROCHE:'
     +                    ,' R=',R(ICOUL),' V=',V(ICOUL), ' B=',B(ICOUL)
        PRINT*,'     DISTANCE COULEUR DEMANDEE/COULEUR SYSTEM:',DD2
        PRINT*,'     DISTANCE COULEUR DEMANDEE/COULEUR MEILLEURE:',DD1
       ENDIF
      END
