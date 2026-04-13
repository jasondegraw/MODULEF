      SUBROUTINE IMGEO2(NG2,NG3,NV,NG4,NF,NG5,NA,G6,NG7,NDIM,NS,IMPRE)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT : IMPRESSION D'UNE SD GEOM
C  ---
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  PROGRAMMEUR : F. HECHT PL. GEORGE  INRIA 1985
C  ...................................................................
      DIMENSION NG2(*),NG3(*),NG4(*),NG5(3,*),G6(NDIM,*),NG7(*)
 1020 FORMAT(/' TABLEAU  G E O 2 '/1X,16('-')/
     +      '  CARACTERISTIQUES DU MAILLAGE'//
     +      ' DIMENSION DE L''ESPACE                    (NDIM) : ',I6/
     +      ' NOMBRE DE SOMMETS                       (NBSOM) : ',I6/
     +      ' NOMBRE D''ARETES                        (NBARET) : ',I6/
     +      ' NOMBRE DE FACES                         (NBFAC) : ',I6/
     +      ' NOMBRE D'' ELEMENTS                         (NE) : ',I6)
 1021 FORMAT('   NOMBRE DE TRIANGLES                    (NTRI) : ',I6)
 1022 FORMAT('   NOMBRE DE QUADRANGLES                  (NQUA) : ',I6)
 1023 FORMAT('   NOMBRE DE TETRAEDRES                  (NTETR) : ',I6)
 1024 FORMAT('   NOMBRE DE PENTAEDRES                  (NPENT) : ',I6)
 1025 FORMAT('   NOMBRE D''HEXAEDRES                     (NHEX) : ',I6)
 1030 FORMAT(' NOMBRE DE SOMMETS FRONTALIERS            (NBSF) : ',I6/
     +      ' NOMBRE D''ARETES FRONTALIERES             (NBAF) : ',I6/
     +      ' NOMBRE DE FACES FRONTALIERES             (NBFF) : ',I6/
     +      ' ** INFORMATIONS DE CONTROLE :  '/
     +      '    NOMBRE DE COMPOSANTES CONNEXES DE L''OUVERT     : ',I6/
     +      '    NOMBRE DE COMPOSANTES CONNEXES DE LA FRONTIERE : ',I6/
     +      '    NOMBRE D''EULER DE LA TRIANGULATION             : ',I6/
     +      '    NOMBRE D''EULER DE LA FRONTIERE                 : ',I6/
     +      ' %% SI CES 2 NOMBRES SONT NON NULS ,',
     +      ' L''OUVERT N''EST PAS SIMPLEMENT CONNEXE '/)
 2020 FORMAT(/' TABLE  G E O 2 '/1X,14('-')/
     +      '  CARACTERISTICS OF THE MESH'//
     +      ' SPACE DIMENSION                        (NDIM ) : ',I6/
     +      ' NUMBER OF VERTICES                     (NBSOM) : ',I6/
     +      ' NUMBER OF EDGES                       (NBARET) : ',I6/
     +      ' NUMBER OF FACES                        (NBFAC) : ',I6/
     +      ' NUMBER OF ELEMENTS                      (NBVOL) : ',I6)
 2021 FORMAT('   NUMBER OF TRIANGLES                   (NTRI) : ',I6)
 2022 FORMAT('   NUMBER OF QUADRANGLES                 (NQUA) : ',I6)
 2023 FORMAT('   NUMBER OF TETRAEDRA                  (NTETR) : ',I6)
 2024 FORMAT('   NUMBER OF PENTAEDRA                  (NPENT) : ',I6)
 2025 FORMAT('   NUMBER OF HEXAEDRA                    (NHEX) : ',I6)
 2030 FORMAT(' NUMBER OF BOUNDARY VERTICES             (NBSF) : ',I6/
     +      ' NUMBER OF BOUNDARY EDGES                (NBAF) : ',I6/
     +      ' NUMBER OF BOUNDARY FACES                (NBFF) : ',I6/
     +      ' ** CHECKING INFORMATIONS  :  '/
     +      '    NUMBER OF CONNEX COMPOSANTS OF THE DOMAIN     : ',I6/
     +      '    NUMBER OF CONNEX COMPOSANTS OF THE BOUNDARY   : ',I6/
     +      '    EULER NUMBER OF THE MESH                      : ',I6/
     +      '    EULER NUMBER OF THE BOUNDARY                  : ',I6/
     +      ' %% IF THESE 2 NUMBERS ARE NOT ZERO ,',
     +      ' THE DOMAIN IS NOT SIMPLY CONNEX '/)
 1000 FORMAT(/' TABLEAU  G E O 3 '/1X,16('-')/
     +        ' DESCRIPTION DES VOLUMES'//1X,63('-')/
     +' | ELEMENT | POINTEUR | NB FACE | S-D  |  ',
     +        'FACES DE L''ELEMENT   |'/
     +        1X,63('-'))
 2000 FORMAT(/' TABLE  G E O 3 '/1X,14('-')/
     +        ' DESCRIPTOR OF VOLUMES'//1X,63('-')/
     +' | ELEMENT | POINTER  | NB FACE | S-D  |  ',
     +        'FACES OF THE ELEMENT |'/
     +        1X,63('-'))
 1001 FORMAT(' | ',I7,' | ',I8,' | ',I7,' | ',I4,' |',8(1X,I5))
 1003 FORMAT(1X,63('-')//)
 2001 FORMAT(/' TABLEAU  G E O 4 '/1X,16('-')/
     +       '  DESCRIPTION DES FACES'//1X,63('-')/
     +' |  FACE   | POINTEUR | NB ARET | NREF |  ',
     +       ' ARETES DE LA FACE   |'/
     +       1X,63('-'))
 2201 FORMAT(/' TABLE  G E O 4 '/1X,14('-')/
     +       '  DESCRIPTOR OF FACES'//1X,63('-')/
     +' |  FACE   | POINTER  | NB EDGE | NREF |  ',
     +       ' EDGES OF THE FACE   |'/
     +       1X,63('-'))
 3001 FORMAT(/' TABLEAU G E O 5 '/1X,16('-')/
     +        ' DESCRIPTION DES ARETES '//1X,77('-')/
     +        2(' | ARETE   | SOMMETS  1  ET  2 | NREF |')/1X,77('-')/
     +        2(' | ',I7,' | ',I8,1X,I8,' | ',I4,' |'))
 3201 FORMAT(/' TABLE G E O 5 '/1X,14('-')/
     +        ' DESCRIPTOR OF EDGES '//1X,77('-')/
     +        2(' | EDGE    | VERTICES 1  ET  2 | NREF |')/1X,77('-')/
     +        2(' | ',I7,' | ',I8,1X,I8,' | ',I4,' |'))
 3002 FORMAT(1X,77('-'),//)
 4000 FORMAT(/' TABLEAUX  G E O 6  ET  G E O 7 '/1X,30('-')/
     +        ' DESCRIPTION DES SOMMETS '//
     +1X,74('-'),/,' | SOMMET | REFERENCE | COORDONNEES    '/
     +1X,74('-'))
 4200 FORMAT(/' TABLES  G E O 6  ET  G E O 7 '/1X,28('-')/
     +        ' DESCRIPTOR OF VERTICES '//
     +1X,74('-'),/,' | VERTEX | REFERENCE | COORDINATES    '/
     +1X,74('-'))
 4001 FORMAT(' | ',I6,' |  ',I6,'   | ',3(E15.7,' |'))
 4002 FORMAT(1X,74('-'),/)
      IMPRIM = IINFO('IMPRIMANTE')
      ILANG  = IINFO('LANGUE')
      IMP=MIN(IABS(IMPRE),10)
      IF ( IMP .GE. 2 ) THEN
         NBRVOL = NG2(8) + NG2(9) + NG2(10)
         ID  = NG2(2)-NG2(3)+NG2(4)-NBRVOL-NG2(14)
         IDF = NG2(11)-NG2(12)+NG2(13)-NG2(15)-NG2(15)
         IF ( ILANG.EQ.1 ) THEN
            WRITE(IMPRIM,2020)  (NG2(I),I=1,5)
            IF ( NG2(6) .NE. 0 ) WRITE(IMPRIM,2021)  NG2(6)
            IF ( NG2(7) .NE. 0 ) WRITE(IMPRIM,2022)  NG2(7)
            IF ( NG2(8) .NE. 0 ) WRITE(IMPRIM,2023)  NG2(8)
            IF ( NG2(9) .NE. 0 ) WRITE(IMPRIM,2024)  NG2(9)
            IF ( NG2(10) .NE. 0 ) WRITE(IMPRIM,2025)  NG2(10)
            WRITE(IMPRIM,2030)  (NG2(I),I=11,15),ID,IDF
         ELSE
            WRITE(IMPRIM,1020)  (NG2(I),I=1,5)
            IF ( NG2(6) .NE. 0 ) WRITE(IMPRIM,1021)  NG2(6)
            IF ( NG2(7) .NE. 0 ) WRITE(IMPRIM,1022)  NG2(7)
            IF ( NG2(8) .NE. 0 ) WRITE(IMPRIM,1023)  NG2(8)
            IF ( NG2(9) .NE. 0 ) WRITE(IMPRIM,1024)  NG2(9)
            IF ( NG2(10) .NE. 0 ) WRITE(IMPRIM,1025)  NG2(10)
            WRITE(IMPRIM,1030)  (NG2(I),I=11,15),ID,IDF
         END IF
      END IF
      IF ( IMP .LE. 4 ) RETURN
      IF ( NV .EQ. 0 ) GOTO 100
      NNV = NV*(IMP-4)/6
      J3 = 0
      IF ( ILANG.EQ.1 ) THEN
         WRITE(IMPRIM,2000)
      ELSE
         WRITE(IMPRIM,1000)
      END IF
      DO 10 IE=1,NNV
         J3=J3+1
         IP=J3
C
C      DECODAGE DU NOMBRE DES FACES
C       NBFE = 1000*NUMERO DE L'ELEMENT + 10*TYPE DE L'ELEMENT + NBRE DE
C
         NBFE=NG3(J3)
         II1=J3+1
         II2=J3+IABS(NBFE)
         J3=II2+1
         WRITE(IMPRIM,1001) IE,IP,NBFE,NG3(J3),(NG3(I),I=II1,II2)
   10 CONTINUE
       WRITE(IMPRIM,1003)
  100 CONTINUE
      J4=0
      IF(NF.EQ.0) GOTO 200
      IF ( ILANG.EQ.1 ) THEN
          WRITE(IMPRIM,2201)
      ELSE
          WRITE(IMPRIM,2001)
      END IF
      NNF=NF*(IMP-4)/6
      DO 20 JF=1,NNF
         IP=J4+1
         NOF=NG4(IP)
         J4=J4+2
         NBAF=NG4(J4)
         II1=J4+1
         II2=J4+IABS(NBAF)
         J4= II2+1
         WRITE(IMPRIM,1001) NOF,IP,NBAF,NG4(J4),(NG4(I),I=II1,II2)
   20 CONTINUE
      WRITE(IMPRIM,1003)
  200 CONTINUE
      IF(NA.EQ.0) GOTO 300
      NNA=NA*(IMP-4)/6
      IF ( ILANG.EQ.1 ) THEN
         WRITE(IMPRIM,3201) (J,(NG5(I,J),I=1,3),J=1,NNA)
      ELSE
         WRITE(IMPRIM,3001) (J,(NG5(I,J),I=1,3),J=1,NNA)
      END IF
      WRITE(IMPRIM,3002)
  300 CONTINUE
      IF(NS.EQ.0) RETURN
      NNS=NS*(IMP-4)/6
      NNS=MAX(NNS,10)
      NNS=MIN(NS,NNS)
      IF ( ILANG.EQ.1 ) THEN
         WRITE(IMPRIM,4200)
      ELSE
         WRITE(IMPRIM,4000)
      END IF
      DO 40 I=1,NNS
         WRITE(IMPRIM,4001) I,NG7(I),(G6(J,I),J=1,NDIM)
   40 CONTINUE
      WRITE(IMPRIM,4002)
      END
