      SUBROUTINE COLIS3(X,Y,Z,F,V,COL,NV,ITRAIT,OPTION,IMARQ,NUM,VMAX)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  TRACE OU REMPLISSAGE DES ISOVALEURS EN COULEURS
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C      X(NS),Y(NS),Z(NS)= COORDONNEES D'UN POLYGONE CONVEXE
C                         ( TRIANGLE: NS=3 )
C      F(NS)  = VALEURS AUX SOMMETS DU POLYGONE (F DOIT ETRE UNE
C               FONCTION LINEAIRE SUR LE POLYGONE
C      V(NV1)  = TABLEAU DE VALEURS CROISSANTES DES ISO_VALEURS
C      COL(NV1)= TABLEAU DES COULEURS DES ISO_VALEURS
C      ITRAIT = TYPE DE TRAIT POUR LES ISOVALEURS
C      SI OPTION =0 ALORS  TRACE LES ISO AU TRAIT EN COULEUR
C                =-1 TRACE LES ISO AU TRAIT EN COULEUR
C                     SINON  REMPLI LES INTER-ISO EN COULEUR
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C   PROGRAMMEURS :  ERIC.SALTEL (A.GOLGOLAB) INRIA 1987
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      INTEGER NS,NV,COL(NV),OPTION,IMARQ(*),COULRF
      PARAMETER(NS=3)
      REAL X(NS),Y(NS),Z(NS)
      REAL V(NV),F(NS)
      CHARACTER*4 MARQUE,BUF
C
      INTEGER MXPTS
      PARAMETER (MXPTS=16)
      REAL COOR1(MXPTS),COOR2(MXPTS),COOR3(MXPTS)
      REAL FMAX,FMIN,VI,VA,F1,F2,D,D11,D12,D21,D22
      INTEGER I,J,ISIGN,JSIGN,IZONE,ISC
C
  200 FORMAT('(I',I1,')')
 1000 FORMAT('  %% ERREUR COLIS3 : LE TABLEAU DES VALEURS DES ISO N',
     +          '''EST PAS CROISSANT')
C
      IMPRIM = IINFO('I')
      FMAX=F(1)
      FMIN=F(1)
      DO 5 I=2,NS
        FMAX=MAX(FMAX,F(I))
        FMIN=MIN(FMIN,F(I))
    5 CONTINUE
      IF (OPTION .LE. 0) THEN
       IF ( FMAX .EQ. FMIN ) THEN
         DO 100 IZONE = 1,NV
            VI = V(IZONE)
            IF (IZONE .EQ. NV) THEN
               VA = VMAX
            ELSE
               VA=V(IZONE+1)
            ENDIF
            IF(VA.LT.VI) THEN
              WRITE(IMPRIM,1000)
              CALL ARRET(999)
            END IF
            IF ( FMAX.EQ.VI   ) THEN
              CALL POLY3F(X,Y,Z,3,0,COL(IZONE),1)
              RETURN
            ENDIF
  100    CONTINUE
         RETURN
       ENDIF
      ENDIF
      IF(OPTION.LE.0)  CALL THICK(0.01)
      DO 20 IZONE=1,NV
        ISC=0
        VI=V(IZONE)
        IF (IZONE .EQ. NV) THEN
          VA = VMAX
        ELSE
          VA=V(IZONE+1)
        ENDIF
        IF(VA.LT.VI) THEN
          WRITE(IMPRIM,1000)
          CALL ARRET(1000)
        END IF
       IF(VI.GT.FMAX.OR.VA.LT.FMIN) GOTO 20
       IF(F(1).LT.VI) THEN
         ISIGN=-1
       ELSE IF(F(1).GT.VA) THEN
         ISIGN= 1
       ELSE
         ISIGN=0
       ENDIF
C      POUR TOUS LES SOMMETS
       DO 10 I=1,NS
         J=MOD(I,NS)+1
         IF(ISIGN.EQ.0.AND.OPTION.GT.0) THEN
           ISC=ISC+1
           COOR1(ISC)=X(I)
           COOR2(ISC)=Y(I)
           COOR3(ISC)=Z(I)
         END IF
         IF(F(J).LT.VI) THEN
           JSIGN =-1
         ELSE IF(F(J).GT.VA) THEN
           JSIGN = 1
         ELSE
           JSIGN = 0
         ENDIF
         F1=F(I)
         F2=F(J)
         D=F1-F2
         IF(JSIGN*ISIGN.EQ.-1) THEN
C                                     2 INTERSECTIONS
         IF(ISIGN.EQ.-1) THEN
           D11=F1-VI
           D12=VI-F2
           D21=F1-VA
           D22=VA-F2
           ISC=ISC+1
           COOR1(ISC)=(D12*X(I)+D11*X(J))/D
           COOR2(ISC)=(D12*Y(I)+D11*Y(J))/D
           COOR3(ISC)=(D12*Z(I)+D11*Z(J))/D
           IF(OPTION.GT.0)THEN
             ISC=ISC+1
             COOR1(ISC)=(D22*X(I)+D21*X(J))/D
             COOR2(ISC)=(D22*Y(I)+D21*Y(J))/D
             COOR3(ISC)=(D22*Z(I)+D21*Z(J))/D
           ENDIF
         ELSE
           D21=F1-VI
           D22=VI-F2
           D11=F1-VA
           D12=VA-F2
           IF(OPTION.GT.0)THEN
             ISC=ISC+1
             COOR1(ISC)=(D12*X(I)+D11*X(J))/D
             COOR2(ISC)=(D12*Y(I)+D11*Y(J))/D
             COOR3(ISC)=(D12*Z(I)+D11*Z(J))/D
           ENDIF
           ISC=ISC+1
           COOR1(ISC)=(D22*X(I)+D21*X(J))/D
           COOR2(ISC)=(D22*Y(I)+D21*Y(J))/D
           COOR3(ISC)=(D22*Z(I)+D21*Z(J))/D
         ENDIF
        ELSEIF(ISIGN.NE.JSIGN) THEN
C                                     1 INTERSECTION
         IF(ISIGN+JSIGN.EQ.-1) THEN
           D11=F1-VI
           D12=VI-F2
           ISC=ISC+1
           COOR1(ISC)=(D12*X(I)+D11*X(J))/D
           COOR2(ISC)=(D12*Y(I)+D11*Y(J))/D
           COOR3(ISC)=(D12*Z(I)+D11*Z(J))/D
         ELSE
           D11=F1-VA
           D12=VA-F2
           IF(OPTION.GT.0)THEN
             ISC=ISC+1
             COOR1(ISC)=(D12*X(I)+D11*X(J))/D
             COOR2(ISC)=(D12*Y(I)+D11*Y(J))/D
             COOR3(ISC)=(D12*Z(I)+D11*Z(J))/D
           ENDIF
         ENDIF
        ENDIF
        ISIGN=JSIGN
   10  CONTINUE
       IF(OPTION.LE.0)THEN
C        TRACE COULEUR AU TRAIT
          IF(ISC.EQ.2)THEN
C           IF(IZONE.EQ.1.OR.IZONE.EQ.NV-1)THEN
C             CALL THICK(0.01)
C           ELSE
C             CALL THICK(0.01)
C           ENDIF
           CALL DRAW3(ITRAIT)
           IF (OPTION .EQ. 0) THEN
              CALL LIGH3(-1,-1,COL(IZONE))
           ELSE
              CALL LIGH3(-1,-1,COULRF(-2))
           ENDIF
           CALL MOV3TO(COOR1(1),COOR2(1),COOR3(1))
           CALL LIN3TO(COOR1(2),COOR2(2),COOR3(2))
          ENDIF
       ELSE
C        TRACE COULEUR REMPLISSAGE
         CALL POLY3F(COOR1,COOR2,COOR3,ISC,COL(IZONE)
     +               ,COL(IZONE),0)
       ENDIF
       IF ( NUM .EQ. 0 ) GO TO 20
       IF ( ISC .LT. 2 ) GO TO 20
       IF ( OPTION .GT. 0 ) GOTO 20
C      ---   MARQUAGE :
       LONG = 75
       NSTEP = MAX( NINT(FLOAT(NV)/15.) , 1 )
       IF ( MOD( IZONE, NSTEP ) .NE. 0 .AND. IZONE .NE. 1 ) GO TO 20
       IF ( IMARQ(IZONE) .EQ. LONG .OR. IMARQ(IZONE) .EQ. 0 ) THEN
          XMAR = 0.5 * ( COOR1(1) + COOR1(2) )
          YMAR = 0.5 * ( COOR2(1) + COOR2(2) )
          ZMAR = 0.5 * ( COOR3(1) + COOR3(2) )
          IMARQ(IZONE) = 1
          MARQUE = '   '
          WRITE ( BUF,200 ) INT( LOG10( FLOAT(IZONE) + .0001 ) ) + 1
          WRITE ( MARQUE, BUF ) IZONE
          CALL TXT3D(MARQUE,4,XMAR,YMAR,ZMAR)
       ELSE
          IMARQ(IZONE) = IMARQ(IZONE) + 1
       END IF
   20 CONTINUE
      CALL THICK(0.01)
      END
