. *****************
. FUNCTION IVIRT(N)
. *****************
.
. RETOURNE L'ADRESSE-MEMOIRE DU PARAMETRE N
.
. VERSION    U N I V A C
. DEFFAY D. - CCSA - 09/05/78
.
          AXR$                        .
          ASCII                       .
$(1) .
IVIRT*    L         A0,0,A0           .
          J         0,X11             .
          END                         .
