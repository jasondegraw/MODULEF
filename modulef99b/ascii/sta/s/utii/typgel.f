      SUBROUTINE TYPGEL(N,NM1,NM2,NM3)
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
C  BUT :  ECRIRE EN CLAIR SUR 3 MOTS NM1, NM2, NM3 LE
C  ---    TYPE GEOMETRIQUE DE L'ELEMENT DE CODE N
C  +++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
      CHARACTER*4 MNEMO2(30)
      DATA MNEMO2/'NOEU','D   ','    ','SEGM','ENT ','    ',
     +            'TRIA','NGLE','    ',        'QUAD','RANG','LE  ',
     +            'TETR','AEDR','E   ',      'PENT','AEDR','E   ',
     +            'HEXA','EDRE','    ',     'SUPE','R-EL','MENT',
     +            'CHAR','NIER','E   ',    'CHAR','NIER','E   '/
      NM3 = 3 * N
      NM1 = ICHAR4(MNEMO2(NM3-2))
      NM2 = ICHAR4(MNEMO2(NM3-1))
      NM3 = ICHAR4(MNEMO2(NM3))
      END
