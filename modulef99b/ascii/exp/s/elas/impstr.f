      SUBROUTINE IMPSTR(NDSM,NC,NDIM,ITAE6,TAE62,TAE63,DTAE62,DTAE63,
     +                  NREL,NDSDE,NOEL1,NOEL2,IMPRES)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : IMPRESSION DES CONTRAINTES PAR ELEMENT ET CALCUL DES VALEURS
C  ---   ET VECTEURS PROPRES CORRESPONDANTS
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  LES PARAMETRES :
C  --------------
C   NC      : NOMBRE DE COMPOSANTES DES CONTRAINTES
C   NTAE6   : PREMIERE PARTIE DU TABLEAU DES CONTRAINTES : CONTIENT LES
C             ENTIERS QUI DECRIVENT LES SOUS-TABLEAUX QUI SUIVENT
C   TAE62,DTAE62 : DEUXIEME PARTIE DU TABLEAU DES CONTRAINTES : CONTIENT
C                  LES COORDONNEES DES POINTS DE CALCUL DES CONTRAINTES
C   TAE63,DTAE63 : TROISIEME PARTIE DU TABLEAU DES CONTRAINTES:CONTIENT
C                  LES CONTRAINTES POUR L'ELEMENT
C   NREL    : NUMERO DE L'ELEMENT COURANT
C   NOEL1(2): NOM DE L'ELEMENT
C   IMPRES  : OPTION DE CALCUL
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C     PROGRAMMEUR : MARINA VIDRASCU         ** INRIA **   MAI 1979
C  ...................................................................
      DOUBLE PRECISION DTAE62,DTAE63,DA,DLAM(3),VPROP(3,3)
      DIMENSION ITAE6(*),TAE62(NDIM,*),DTAE62(NDIM,*),TAE63(NDSM,NC,*),
     +          DTAE63(NDSM,NC,*),A(8),DA(9),IMPRES(*)
      COMMON /UNITES/ LECTEU,IMPRIM,FILUNI(30)
C
      NTY1 = ITAE6(4)
      NTY2 = ITAE6(7)
      NDI  = NDIM - 1
      WRITE (IMPRIM,100) NREL,NOEL1,NOEL2,NDSDE
C
      NP   = ITAE6(6)
      DO 18 I=1,NP
         IF ( NTY1 .NE. 5 ) THEN
            WRITE (IMPRIM,101) I,(TAE62(J,I),J=1,NDIM)
         ELSE
            WRITE (IMPRIM,102) I,(DTAE62(J,I),J=1,NDIM)
         END IF
         DO 9 J=1,NDSM
            IF ( NTY2 .NE. 5 ) THEN
C              ------   SIMPLE PRECISION   ------
C              REORDONNER LE TABLEAU DES CONTRAINTES
               IF (NDIM .EQ. 2) THEN
C                 ---   BIDIM   ---
                  IF ( NC .EQ. 3 ) THEN
C                    ---  CAS STANDARD   ---
                     A(1)  = TAE63(J,1,I)
                     A(2)  = TAE63(J,3,I)
                     A(3)  = TAE63(J,2,I)
                     A(4)  = A(2)
                     WRITE (IMPRIM,103) J,(A(K),K=1,NC)
                  ELSE IF(NC .EQ. 4) THEN
C                    ---   AXISYMETRIQUE   ---
                     A(1)  = TAE63(J,2,I)
                     A(2)  = TAE63(J,4,I)
                     A(3)  = TAE63(J,1,I)
                     A(4)  = TAE63(J,3,I)
                     WRITE (IMPRIM,112) J,(A(K),K=1,NC)
                     A(4)  = A(2)
                  ELSE IF ( NC .EQ. 5 ) THEN
C                    ---   PLAQUE HENCKY-MIDLIN : 3 INCONNUES   ---
                     A(1)  = TAE63(J,1,I)
                     A(2)  = TAE63(J,3,I)
                     A(3)  = TAE63(J,2,I)
                     A(4)  = TAE63(J,4,I)
                     A(5)  = TAE63(J,5,I)
                     WRITE (IMPRIM,116) J,(A(K),K=1,NC)
                  ELSE IF ( NC .EQ. 8 ) THEN
C                    ---   PLAQUE HENCKY-MIDLIN : 5 INCONNUES   ---
                     A(1)  = TAE63(J,1,I)
                     A(2)  = TAE63(J,3,I)
                     A(3)  = TAE63(J,2,I)
                     A(4)  = TAE63(J,4,I)
                     A(5)  = TAE63(J,6,I)
                     A(6)  = TAE63(J,5,I)
                     A(7)  = TAE63(J,7,I)
                     A(8)  = TAE63(J,8,I)
                     WRITE (IMPRIM,117) J,(A(K),K=1,NC)
                  END IF
               ELSE
C                 ---   TRIDIM   ---
                  IF ( NOEL2 .EQ. ICHAR4('CQFA') ) THEN
C                    ---  TRIA CQFA (COQUE A FACETTES)  ---
                     DA(1)  = TAE63(J,1,I)
                     DA(2)  = TAE63(J,2,I)
                     DA(3)  = TAE63(J,3,I)
                     DA(4)  = TAE63(J,4,I)
                     DA(5)  = TAE63(J,6,I)
                     DA(6)  = TAE63(J,5,I)
                     WRITE (IMPRIM,117) J,(DA(K),K=1,NC)
                  ELSE IF ( (NOEL2 .EQ. ICHAR4('PP1D')) .OR.
     +                       (NOEL2 .EQ. ICHAR4('PQ1D')) .OR.
     +                       (NOEL2 .EQ. ICHAR4('PR1D')) ) THEN
C                    -- ELEMENTS PIEZZO
                     DA(1)  = TAE63(J,1,I)
                     DA(2)  = TAE63(J,6,I)
                     DA(3)  = TAE63(J,2,I)
                     DA(4)  = TAE63(J,5,I)
                     DA(5)  = TAE63(J,4,I)
                     DA(6)  = TAE63(J,3,I)
                     DA(7)  = TAE63(J,7,I)
                     DA(8)  = TAE63(J,8,I)
                     DA(9)  = TAE63(J,9,I)
                     WRITE (IMPRIM,127) J,(DA(K),K=1,9)
C
                  ELSE
C                    ---  CAS STANDARD 3-D  ---
                     DA(1)  = TAE63(J,1,I)
                     DA(2)  = TAE63(J,4,I)
                     DA(3)  = TAE63(J,2,I)
                     DA(4)  = TAE63(J,6,I)
                     DA(5)  = TAE63(J,5,I)
                     DA(6)  = TAE63(J,3,I)
                     WRITE (IMPRIM,107) J,(DA(K),K=1,NC)
                  END IF
               END IF
               IF ( IMPRES(2) .NE. 0 ) THEN
C                 ------   VALEURS ET VECTEURS PROPRES   ------
                  GO TO (7,17),NDI
C                 ---   BIDIM   ---
    7             CONTINUE
                  IF ( NC .EQ. 5 .OR. NC .EQ. 8 ) THEN
                      WRITE (IMPRIM,999)
                      GO TO 9
                  END IF
                  CALL VPM2DR(A,VP1,VP2,XV1,YV2,IRES)
                  IF(IRES.NE.0)THEN
                    WRITE(IMPRIM,105)
                    CALL ARRET(99)
                  ENDIF
                  WRITE (IMPRIM,106) VP1,VP2,XV1,YV2
C                 ---    TRIDIM  ---
   17             CONTINUE
                  CALL VAM3DD(DA,DLAM,IRES)
                  IF(IRES.NE.0)THEN
                    WRITE(IMPRIM,105)
                    CALL ARRET(99)
                  ENDIF
                  WRITE (IMPRIM,109) (DLAM(K),K=1,3)
                  IF ( IMPRES(3) .EQ. 0 ) GO TO 9
                  CALL VPM3DD(DA,DLAM,VPROP,IRES)
                  IF(IRES.NE.0)THEN
                    WRITE(IMPRIM,105)
                    CALL ARRET(99)
                  ENDIF
                  WRITE (IMPRIM,110) (KK,(VPROP(K,KK),K=1,3),KK=1,3)
               END IF
C
           ELSE
C            ------   DOUBLE PRECISION   ------
               IF (NDIM .EQ. 2) THEN
                  IF(NC .EQ. 1) THEN
C                    --- BARRE ARTICULEE
                     DA(1)  = DTAE63(J,1,I)
                     WRITE(IMPRIM,120) J,DA(1)
                   ELSE IF(NC .EQ. 3) THEN
                     DA(1)  = DTAE63(J,1,I)
                     DA(2)  = DTAE63(J,3,I)
                     DA(3)  = DTAE63(J,2,I)
                     DA(4)  = DA(2)
                     WRITE (IMPRIM,113) J,(DA(K),K=1,NC)
                  ELSE IF ( NC .EQ. 4 ) THEN
C
                     IF( NOEL2 .EQ. ICHAR4('ARGC') .OR.
     +                  NOEL2 .EQ. ICHAR4('ARGA') ) THEN
                        DA(1)  = DTAE63(J,1,I)
                        DA(2)  = DTAE63(J,3,I)
                        DA(3)  = DTAE63(J,4,I)
                        DA(4)  = DTAE63(J,2,I)
                        IF(I .LT. 7) THEN
                           WRITE (IMPRIM,114) J,(DA(K),K=1,NC)
                        ELSE
                           WRITE (IMPRIM,115) J,(DA(K),K=1,NC)
                        ENDIF
                     ELSE IF (NOEL2 .EQ. ICHAR4('ACQH')) THEN
                              DA(1) = DTAE63(J,1,I)
                              DA(2) = DTAE63(J,2,I)
                              DA(3) = DTAE63(J,3,I)
                              DA(4) = DTAE63(J,4,I)
                              WRITE (IMPRIM,125) J,(DA(K),K=1,NC)
                     ELSE
C                      ---  AXISYMETRIQUE   ---
                        DA(1)  = DTAE63(J,2,I)
                        DA(2)  = DTAE63(J,4,I)
                        DA(3)  = DTAE63(J,1,I)
                        DA(4)  = DTAE63(J,3,I)
                        WRITE (IMPRIM,111) J,(DA(K),K=1,NC)
                        DA(4)  = DA(2)
                     END IF
                  ELSE IF ( NC .EQ. 5 ) THEN
C                   ---   PLAQUE HENCKY-MIDLIN : 3 INCONNUES   ---
                     DA(1)  = DTAE63(J,1,I)
                     DA(2)  = DTAE63(J,3,I)
                     DA(3)  = DTAE63(J,2,I)
                     DA(4)  = DTAE63(J,4,I)
                     DA(5)  = DTAE63(J,5,I)
                     WRITE (IMPRIM,118) J,(DA(K),K=1,NC)
                  ELSE IF ( NC .EQ. 8 ) THEN
C                  ---   PLAQUE HENCKY-MIDLIN : 5 INCONNUES   ---
                     DA(1)  = DTAE63(J,1,I)
                     DA(2)  = DTAE63(J,3,I)
                     DA(3)  = DTAE63(J,2,I)
                     DA(4)  = DTAE63(J,4,I)
                     DA(5)  = DTAE63(J,6,I)
                     DA(6)  = DTAE63(J,5,I)
                     DA(7)  = DTAE63(J,7,I)
                     DA(8)  = DTAE63(J,8,I)
                     WRITE (IMPRIM,119) J,(DA(K),K=1,NC)
                  ELSE IF (NOEL2 .EQ. ICHAR4('HLCR') ) THEN
C                     ---   SEGM HLCR (COQUE DE REVOLUTION)  ---
                     DA(1)  = DTAE63(J,1,I)
                     DA(2)  = DTAE63(J,3,I)
                     DA(3)  = DTAE63(J,2,I)
                     DA(4)  = DTAE63(J,4,I)
                     DA(5)  = DTAE63(J,6,I)
                     DA(6)  = DTAE63(J,5,I)
                     WRITE (IMPRIM,119) J,(DA(K),K=1,NC)
                  END IF
               ELSE
C                 ---   TRIDIM   ---
                  IF ( NOEL2 .EQ. ICHAR4('CQFA') ) THEN
C                    ---  TRIA CQFA (COQUE A FACETTES)  ---
                     DA(1)  = DTAE63(J,1,I)
                     DA(2)  = DTAE63(J,2,I)
                     DA(3)  = DTAE63(J,3,I)
                     DA(4)  = DTAE63(J,4,I)
                     DA(5)  = DTAE63(J,6,I)
                     DA(6)  = DTAE63(J,5,I)
                     WRITE (IMPRIM,119) J,(DA(K),K=1,NC)
                  ELSE IF (NOEL2.EQ.ICHAR4('3BAR')) THEN
C                    ----- SEGM 3BAR ---------------------
                     DA(1) = DTAE63(J,1,I)
                     WRITE(IMPRIM,121) DA(1)
                     RETURN
                  ELSE IF (NOEL2 .EQ.ICHAR4('3POR')) THEN
C                    ---  SEGM 3POR ----------------------
                     WRITE(IMPRIM,99) 1,(TAE62(JJ,2),JJ=1,NDIM)
                     WRITE(IMPRIM,99) 2,(TAE62(JJ,3),JJ=1,NDIM)
                     WRITE(IMPRIM,99) 3,(TAE62(JJ,4),JJ=1,NDIM)
                     DA(1)  = DTAE63(J,1,I)
                     DA(2)  = DTAE63(J,2,I)
                     DA(3)  = DTAE63(J,3,I)
                     DA(4)  = DTAE63(J,4,I)
                     WRITE(IMPRIM,121) DA(1)
                     WRITE(IMPRIM,122) DA(2)
                     WRITE(IMPRIM,123) DA(3)
                     WRITE(IMPRIM,124) DA(4)
                     RETURN
C
                  ELSE IF ( (NOEL2 .EQ. ICHAR4('PP1D')) .OR.
     +                       (NOEL2 .EQ. ICHAR4('PQ1D')) .OR.
     +                       (NOEL2 .EQ. ICHAR4('PR1D')) ) THEN
C                    -- ELEMENTS PIEZZO
                     DA(1)  = DTAE63(J,1,I)
                     DA(2)  = DTAE63(J,6,I)
                     DA(3)  = DTAE63(J,2,I)
                     DA(4)  = DTAE63(J,5,I)
                     DA(5)  = DTAE63(J,4,I)
                     DA(6)  = DTAE63(J,3,I)
                     DA(7)  = DTAE63(J,7,I)
                     DA(8)  = DTAE63(J,8,I)
                     DA(9)  = DTAE63(J,9,I)
                     WRITE (IMPRIM,127) J,(DA(K),K=1,9)
C
                  ELSE
C                    ---  CAS STANDARD 3-D  ---
                     DA(1)  = DTAE63(J,1,I)
                     DA(2)  = DTAE63(J,4,I)
                     DA(3)  = DTAE63(J,2,I)
                     DA(4)  = DTAE63(J,6,I)
                     DA(5)  = DTAE63(J,5,I)
                     DA(6)  = DTAE63(J,3,I)
                     WRITE (IMPRIM,107) J,(DA(K),K=1,NC)
                END IF
               END IF
               IF ( IMPRES(2) .NE. 0 ) THEN
C                 ------   VALEURS ET VECTEURS PROPRES   ------
                  GO TO (15,16),NDI
   15             CONTINUE
C                 ---   BIDIM   ---
                  IF ( NC .EQ. 5 .OR. NC .EQ. 8 ) THEN
                     WRITE (IMPRIM,999)
                     GO TO 9
                  END IF
                  CALL VPM2DD(DA,DLAM(1),DLAM(2),VPROP(1,1),VPROP(2,1)
     +                           ,IRES)
                  IF(IRES.NE.0)THEN
                    WRITE(IMPRIM,105)
                    CALL ARRET(99)
                  ENDIF
               WRITE (IMPRIM,108) DLAM(1),DLAM(2),VPROP(1,1),VPROP(2,1)
                  GO TO 9
   16             CONTINUE
C                 ---   TRIDIM   ---
                  CALL VAM3DD(DA,DLAM,IRES)
                  IF(IRES.NE.0)THEN
                    WRITE(IMPRIM,105)
                    CALL ARRET(99)
                  ENDIF
                  WRITE (IMPRIM,109) (DLAM(K),K=1,3)
                  IF ( IMPRES(3) .EQ. 0 ) GO TO 9
                  CALL VPM3DD(DA,DLAM,VPROP,IRES)
                  IF(IRES.NE.0)THEN
                    WRITE(IMPRIM,105)
                    CALL ARRET(99)
                  ENDIF
                  WRITE (IMPRIM,110) (KK,(VPROP(K,KK),K=1,3),KK=1,3)
               END IF
            END IF
    9    CONTINUE
   18 CONTINUE
C
C  99 FORMAT(' AXE : ',I6,3(3X,E15.7))                                  #GB
C 100 FORMAT(1X,78('-')/'  ELEMENT : ',I6,4X,2A4,4X,'SUB-DOMAIN ',I3)   #GB
C 101 FORMAT('   POINT : ',I6,3(3X,G15.7))                              #GB
C 102 FORMAT('   POINT : ',I6,3(3X,D15.7))                              #GB
C 103 FORMAT(2X,I4,'  SXX : ',G15.7,'  SXY : ',G15.7,'  SYY : ',G15.7)  #GB
C 104 FORMAT(2X,I4,'  SXX : ',G15.7,'  SXY : ',G15.7,'  SYY : ',G15.7/  #GB
C    +    6X,'  SXZ : ',G15.7,'  SYZ : ',G15.7,'  SZZ : ',G15.7)        #GB
C 105 FORMAT('  %% ERROR EIGENS VALUES NOT PROPRELY COMPILED')          #GB
C 106 FORMAT(7X,'  CP1',G15.7,'  CP2',G15.7,'   DP',G15.7,3X,G15.7)     #GB
C 999 FORMAT(' %% ERROR IMPSTR : CASE NOT TREATED PRESENTLY')           #GB
C 107 FORMAT(2X,I4,'  SXX : ',D15.7,'  SXY : ',D15.7,'  SYY : ',D15.7/  #GB
C    +    6X,'  SXZ : ',D15.7,'  SYZ : ',D15.7,'  SZZ : ',D15.7)        #GB
C 127 FORMAT(2X,I4,'  SXX : ',D15.7,'  SXY : ',D15.7,'  SYY : ',D15.7/  #GB
C    +    6X,'  SXZ : ',D15.7,'  SYZ : ',D15.7,'  SZZ : ',D15.7/        #GB
C    +    6X,'   D1 : ',D15.7,'   D2 : ',D15.7,'   D3 : ',D15.7)        #GB
C 113 FORMAT(2X,I4,'  SXX : ',D15.7,'  SXY : ',D15.7,'  SYY : ',D15.7)  #GB
C 108 FORMAT(7X,'  CP1',D15.7,'  CP2',D15.7,'   DP',D15.7,3X,D15.7)     #GB
C 109 FORMAT(7X,'  CP1',D15.7,'  CP2',D15.7,'  CP3',D15.7)              #GB
C 110 FORMAT(1X,T15,' DP',I1,2X,D15.7,T40,D15.7,T60,D15.7)              #GB
C 111 FORMAT(2X,I4,'  SRR : ',D15.7,'  SRZ : ',D15.7,'  SZZ : ',D15.7,  #GB
C    +      '  STA : ',D15.7)                                           #GB
C 112 FORMAT(2X,I4,'  SRR : ',E15.7,'  SRZ : ',E15.7,'  SZZ : ',E15.7,  #GB
C    +      '  STA : ',E15.7)                                           #GB
C 114 FORMAT(2X,I4,' AMONT','  S11',D15.7,'  S12',D15.7,'  S21',D15.7,  #GB
C    +             '  S22',D15.7)                                       #GB
C 115 FORMAT(2X,I4,' AVAL ','  S11',D15.7,'  S12',D15.7,'  S21',D15.7,  #GB
C    +             '  S22',D15.7)                                       #GB
C 116 FORMAT(2X,I4,'  M11',G15.7,'  M12',G15.7,'  M22',G15.7,'   Q1',   #GB
C    +             G15.7,'   Q2',G15.7)                                 #GB
C 117 FORMAT(2X,I4,'  N11',G15.7,'  N12',G15.7,'  N22',G15.7,/,6X,      #GB
C    +             '  M11',G15.7,'  M12',G15.7,'  M22',G15.7,/,6X,      #GB
C    +             '   Q1',G15.7,'   Q2',G15.7)                         #GB
C 118 FORMAT(2X,I4,'  M11',D15.7,'  M12',D15.7,'  M22',D15.7,'   Q1',   #GB
C    +             D15.7,'   Q2',D15.7)                                 #GB
C 119 FORMAT(2X,I4,'  N11',D15.7,'  N12',D15.7,'  N22',D15.7,/,6X,      #GB
C    +             '  M11',D15.7,'  M12',D15.7,'  M22',D15.7,/,6X,      #GB
C    +             '   Q1',D15.7,'   Q2',D15.7)                         #GB
C 120 FORMAT(2X,I4,' TENSION',D15.7)                                    #GB
C 121 FORMAT(10X,'NORMAL EFFORT : ',D15.7)                              #GB
C 122 FORMAT(9X,'TORSION MOMENT : ',D15.7)                              #GB
C 123 FORMAT(4X,'BENDING MOMENT ''XY'' : ',D15.7)                       #GB
C 124 FORMAT(4X,'BENDING MOMENT ''XZ'' : ',D15.7)                       #GB
C 125 FORMAT(2X,I4,'  N11 : ',D15.7,'  N22 : ',D15.7,                   #GB
C    +             '  M11 : ',D15.7,'  M22 : ',D15.7)                   #GB
C
   99 FORMAT(' AXE : ',I6,3(3X,E15.7))                                  #F
  100 FORMAT(1X,78('-')/'  ELEMENT : ',I6,4X,2A4,4X,'SOUS-DOMAINE ',I3) #F
  101 FORMAT('   POINT : ',I6,3(3X,G15.7))                              #F
  102 FORMAT('   POINT : ',I6,3(3X,D15.7))                              #F
  103 FORMAT(2X,I4,'  SXX : ',G15.7,'  SXY : ',G15.7,'  SYY : ',G15.7)  #F
  104 FORMAT(2X,I4,'  SXX : ',G15.7,'  SXY : ',G15.7,'  SYY : ',G15.7/  #F
     +    6X,'  SXZ : ',G15.7,'  SYZ : ',G15.7,'  SZZ : ',G15.7)        #F
  105 FORMAT('  %% ERREUR LES VALEURS PROPRES NON PU ETRE CALCULEES')   #F
  106 FORMAT(7X,'  CP1',G15.7,'  CP2',G15.7,'   DP',G15.7,3X,G15.7)     #F
  999 FORMAT(' %% ERREUR IMPSTR : CAS NON TRAITE ACTUELLEMENT')         #F
  107 FORMAT(2X,I4,'  SXX : ',D15.7,'  SXY : ',D15.7,'  SYY : ',D15.7/  #F
     +    6X,'  SXZ : ',D15.7,'  SYZ : ',D15.7,'  SZZ : ',D15.7)        #F
  127 FORMAT(2X,I4,'  SXX : ',D15.7,'  SXY : ',D15.7,'  SYY : ',D15.7/  #F
     +    6X,'  SXZ : ',D15.7,'  SYZ : ',D15.7,'  SZZ : ',D15.7/        #F
     +    6X,'  D1  : ',D15.7,'  D2  : ',D15.7,'  D3  : ',D15.7)        #F
  113 FORMAT(2X,I4,'  SXX : ',D15.7,'  SXY : ',D15.7,'  SYY : ',D15.7)  #F
  108 FORMAT(7X,'  CP1',D15.7,'  CP2',D15.7,'   DP',D15.7,3X,D15.7)     #F
  109 FORMAT(7X,'  CP1',D15.7,'  CP2',D15.7,'  CP3',D15.7)              #F
  110 FORMAT(1X,T15,' DP',I1,2X,D15.7,T40,D15.7,T60,D15.7)              #F
  111 FORMAT(2X,I4,'  SRR : ',D15.7,'  SRZ : ',D15.7,'  SZZ : ',D15.7,  #F
     +      '  STA : ',D15.7)                                           #F
  112 FORMAT(2X,I4,'  SRR : ',E15.7,'  SRZ : ',E15.7,'  SZZ : ',E15.7,  #F
     +      '  STA : ',E15.7)                                           #F
  114 FORMAT(2X,I4,' AMONT','  S11',D15.7,'  S12',D15.7,'  S21',D15.7,  #F
     +             '  S22',D15.7)                                       #F
  115 FORMAT(2X,I4,' AVAL ','  S11',D15.7,'  S12',D15.7,'  S21',D15.7,  #F
     +             '  S22',D15.7)                                       #F
  116 FORMAT(2X,I4,'  M11',G15.7,'  M12',G15.7,'  M22',G15.7,'   Q1',   #F
     +             G15.7,'   Q2',G15.7)                                 #F
  117 FORMAT(2X,I4,'  N11',G15.7,'  N12',G15.7,'  N22',G15.7,/,6X,      #F
     +             '  M11',G15.7,'  M12',G15.7,'  M22',G15.7,/,6X,      #F
     +             '   Q1',G15.7,'   Q2',G15.7)                         #F
  118 FORMAT(2X,I4,'  M11',D15.7,'  M12',D15.7,'  M22',D15.7,'   Q1',   #F
     +             D15.7,'   Q2',D15.7)                                 #F
  119 FORMAT(2X,I4,'  N11',D15.7,'  N12',D15.7,'  N22',D15.7,/,6X,      #F
     +             '  M11',D15.7,'  M12',D15.7,'  M22',D15.7,/,6X,      #F
     +             '   Q1',D15.7,'   Q2',D15.7)                         #F
  120 FORMAT(2X,I4,' TENSION',D15.7)                                    #F
  121 FORMAT(10X,'EFFORT NORMAL : ',D15.7)                              #F
  122 FORMAT(9X,'MOMENT TORSION : ',D15.7)                              #F
  123 FORMAT(4X,'MOMENT FLEXION ''XY'' : ',D15.7)                       #F
  124 FORMAT(4X,'MOMENT FLEXION ''XZ'' : ',D15.7)                       #F
  125 FORMAT(2X,I4,'  N11 : ',D15.7,'  N22 : ',D15.7,                   #F
     +             '  M11 : ',D15.7,'  M22 : ',D15.7)                   #F
C
      END

