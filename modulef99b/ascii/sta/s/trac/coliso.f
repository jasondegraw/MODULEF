      SUBROUTINE COLISO (X,Y,F,V,COL,NV,OPTION,IMARQ,NUM,VMAX)    
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  TRACE OU REMPLISSAGE DES ISOVALEURS EN COULEURS
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C      X(NS),Y(NS)= COORDONNEES D'UN POLYGONE CONVEXE ( TRIANGLE: NS=3 )
C      F(NS)  = VALEURS AUX SOMMETS DU POLYGONE (F DOIT ETRE UNE
C               FONCTION LINEAIRE SUR LE POLYGONE
C      V(NV)  = TABLEAU DE VALEURES CROISSANTES DES ISO_VALEURS
C      COL(NV)= TABLEAU DES COULEURS DES ISO_VALEURS
C      SI OPTION =0 ALORS  TRACE LES ISO AU TRAIT EN COULEUR
C                 -1   TRACE LES ISO AU TRAIT EN COULEUR  FOND
C                   SINON  REMPLI LES INTER-ISO EN COULEUR
C  ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      INTEGER NS,NV,COL(NV),OPTION,COULRF,IMARQ(NV)
      PARAMETER(NS=3)
      REAL X(NS),Y(NS),VMAX
      REAL V(NV),F(NS)
      CHARACTER*4 MARQUE,BUF
C
      INTEGER MXPTS
      PARAMETER (MXPTS=16)
      INTEGER I,J,ISIGN,JSIGN,IZONE,ISC
      INTEGER JEUX,NSTEP,LONG,N,IMPRIM,NUM,NBCOLO
      REAL COOR1(MXPTS),COOR2(MXPTS)
      REAL FMAX,FMIN,VI,VA,F1,F2,D,D11,D12,D21,D22,LISO,LTXT
      REAL TAILLE,SENS,VV(2),A
      REAL XMAR,YMAR,XMIN,YMIN,XMAX,YMAX,X0,X1,Y0,Y1
      EXTERNAL IINFO,LONGG
      INTEGER  IINFO,LONGG
C
  100 FORMAT('(I',I1,')')
  200 FORMAT(' ** ERREUR COLISO : LE TABLEAU V N',
     +          '''EST PAS CROISSANT',2E15.6,I6,' STOP ')

C      PRINT*,'COLISO  F=',F
      CALL INBCOL(NBCOLO)
      FMAX=F(1)
      FMIN=F(1)
      DO 5 I=2,NS
        FMAX=MAX(FMAX,F(I))
        FMIN=MIN(FMIN,F(I))
    5 CONTINUE
      CALL THICK(0.01)
      CALL INQPTX(TAILLE,SENS,JEUX)
      DO 20 IZONE=1,NV
        ISC=0
        VI=V(IZONE)
        IF (IZONE .EQ. NV) THEN
          VA = VMAX
        ELSE
          VA=V(IZONE+1)
        ENDIF
        IF(VA.LT.VI) THEN
         IMPRIM = IINFO('I')
         WRITE(IMPRIM,200) VI,VA,IZONE
         CALL ARRET(100)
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
             IF(OPTION.GT.0)THEN
               ISC=ISC+1
               COOR1(ISC)=(D22*X(I)+D21*X(J))/D
               COOR2(ISC)=(D22*Y(I)+D21*Y(J))/D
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
             ENDIF
             ISC=ISC+1
             COOR1(ISC)=(D22*X(I)+D21*X(J))/D
             COOR2(ISC)=(D22*Y(I)+D21*Y(J))/D
           ENDIF
         ELSEIF(ISIGN.NE.JSIGN) THEN
C                                      1 INTERSECTION
           IF(ISIGN+JSIGN.EQ.-1) THEN
             D11=F1-VI
             D12=VI-F2
             ISC=ISC+1
             COOR1(ISC)=(D12*X(I)+D11*X(J))/D
             COOR2(ISC)=(D12*Y(I)+D11*Y(J))/D
           ELSE
             D11=F1-VA
             D12=VA-F2
             IF(OPTION.GT.0)THEN
               ISC=ISC+1
               COOR1(ISC)=(D12*X(I)+D11*X(J))/D
               COOR2(ISC)=(D12*Y(I)+D11*Y(J))/D
             ENDIF
           ENDIF
         ENDIF
         ISIGN=JSIGN
   10  CONTINUE
       IF(OPTION.LE.0)THEN
C        TRACE COULEUR AU TRAIT
         IF(ISC.EQ.2)THEN
           IF (OPTION .EQ. -1) THEN
             CALL LIGH3(-1,-1,COULRF(-2))
           ELSE
             CALL LIGH3(-1,-1,COL(IZONE))
           ENDIF
           IF(NBCOLO.LT.8)THEN
             CALL DRAW3(MOD(IZONE,4))
           ENDIF
           IF ( NUM .EQ. 0 )THEN
             CALL MOV2TO(COOR1(1),COOR2(1))
             CALL LIN2TO(COOR1(2),COOR2(2))
             GO TO 20
           ENDIF
C        ---   MARQUAGE :     
            LONG = 15
            NSTEP = MAX( NV / 19 , 1 )
            IF ( MOD( IZONE, NSTEP ) .NE. 0 .AND. IZONE .NE. 1 )THEN
              CALL MOV2TO(COOR1(1),COOR2(1))
              CALL LIN2TO(COOR1(2),COOR2(2))
              GO TO 20
            ENDIF
            IF ( IMARQ(IZONE) .EQ. LONG .OR. IMARQ(IZONE) .EQ. 0 ) THEN
              CALL INQMSQ(XMIN,XMAX,YMIN,YMAX)
              XMAR = 0.5 * ( COOR1(1) + COOR1(2) )
              YMAR = 0.5 * ( COOR2(1) + COOR2(2) )
              IF ( XMAR .LT. XMIN  .OR.  XMAR .GT. XMAX )THEN
                CALL MOV2TO(COOR1(1),COOR2(1))
                CALL LIN2TO(COOR1(2),COOR2(2))
                GO TO 20
              ENDIF
              IF ( YMAR .LT. YMIN  .OR.  YMAR .GT. YMAX )THEN
                CALL MOV2TO(COOR1(1),COOR2(1))
                CALL LIN2TO(COOR1(2),COOR2(2))
                GO TO 20
              ENDIF
C                POUR AVOIR UNE SEULE VALEUR SUR UNE ISO....
              IMARQ(IZONE) = -100
              MARQUE = '    '
              WRITE ( BUF,100 ) INT( LOG10( FLOAT(IZONE) + .0001 ) ) + 1
              WRITE ( MARQUE, BUF ) IZONE
              N=LONGG(MARQUE)
              CALL CTRTXT(0.5,0.5)
              CALL TXT2D(MARQUE,N,XMAR,YMAR)
C             IL FAUDRAIT TRACER UNE PARTIE DE L'ISO POUR NE PAS LAISSER
C                UN TROP GROS BLANC
              VV(1)=COOR1(2)-COOR1(1)
              VV(2)=COOR2(2)-COOR2(1)
C             LONGUEUR DE L'ISO SUPRIMEE
              CALL POSIT(0.,0.,X0,Y0,0)
              CALL POSIT(SQRT(VV(1)**2 + VV(2)**2),0.,X1,Y1,0)
              LISO=SQRT( (X1-X0)**2 + (Y1-Y0)**2) 
C             LONGUEUR DU TEXTE
              LTXT=1.5*MAX(TAILLE*N*ABS(VV(1))/SQRT(VV(1)**2+VV(2)**2)
     +                 ,TAILLE)
              IF(LISO.GT.0.01)THEN
                A=LTXT/LISO
                IF(A.LT.1.)THEN
C                  ON TRACE 2 SEGMENTS (AVANT ET APRES LE TEXTE)
                   CALL MOV2TO(COOR1(1),COOR2(1))
                   CALL LIN2OF(VV(1)*(1.-A)/2. , VV(2)*(1.-A)/2.)
                   CALL MOV2TO(COOR1(2),COOR2(2))
                   CALL LIN2OF(-VV(1)*(1.-A)/2. , -VV(2)*(1.-A)/2.)
                ENDIF
              ENDIF
            ELSE
              CALL MOV2TO(COOR1(1),COOR2(1))    
              CALL LIN2TO(COOR1(2),COOR2(2))
              IMARQ(IZONE) = IMARQ(IZONE) + 1
            END IF
         ENDIF
       ELSE
C        TRACE COULEUR REMPLISSAGE
         CALL POLY2F(COOR1,COOR2,ISC,COL(IZONE),COL(IZONE),0)
       ENDIF
   20 CONTINUE
      CALL THICK(0.01)
      CALL CTRTXT(0.,0.)
      CALL DRAW3(0)
      END     
