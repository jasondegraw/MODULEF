#include "macro.h"
#include "eio.h"
#include "element.h"

int TRIAsubedge_nodes []={ 1,2,  4,
			   2,3,  5,
			   3,1,  6
};
int QUADsubedge_nodes []={ 1,2,  5,
			   2,3,  6,
			   3,4,  7,
			   4,1,  8
};
int TETRAsubedge_nodes[]={ 1,2,  5,
			   2,3,  6,
			   3,1,  7,
			   1,4,  8,
			   2,4,  9,
			   3,4, 10
};
int PENTAsubedge_nodes[]={ 1,2,  7,
			   2,3,  8,
			   3,1,  9,
			   1,4, 10,
			   2,5, 11,
			   3,6, 12,
			   4,5, 13,
			   5,6, 14,
			   6,4, 15
};
int HEXAsubedge_nodes []={ 1,2,  9,
			   2,3, 10,
			   3,4, 11,
			   4,1, 12,
			   1,5, 13,
			   2,6, 14,
			   3,7, 15,
			   4,8, 16,
			   5,6, 17,
			   6,7, 18,
			   7,8, 19,
			   8,5, 20
};
int TETRAsubface_nodes[]={ 1,3,2,    7,  6,  5,
			   1,4,3,    8, 10,  7,
			   1,2,4,    5,  9,  8,
			   2,3,4,    6, 10,  9
};
int PENTAsubface_nodes[]={ 1,3,2,    9,  8,  7,
			   1,4,6,3, 10, 15, 12,  9,
			   1,2,5,4,  7, 11, 13, 10,
			   4,5,6,   13, 14, 15,
			   2,3,6,5,  8, 12, 14, 11
};
int HEXAsubface_nodes[]={  1,4,3,2, 12, 11, 10,  9,
			   1,5,8,4, 13, 20, 16, 12,
			   1,2,6,5,  9, 14, 17, 13,
			   5,6,7,8, 17, 18, 19, 20,
			   2,3,7,6, 10, 15, 18, 14,
			   3,4,8,7, 11, 16, 19, 15
};

t_item TRIA6subedge  []={{BAR3,&TRIAsubedge_nodes [ 0]},
			 {BAR3,&TRIAsubedge_nodes [ 3]},
			 {BAR3,&TRIAsubedge_nodes [ 6]},
};
t_item TRIA3subedge  []={{BAR2,&TRIAsubedge_nodes [ 0]},
			 {BAR2,&TRIAsubedge_nodes [ 3]},
			 {BAR2,&TRIAsubedge_nodes [ 6]},
};

t_item QUAD8subedge  []={{BAR3,&QUADsubedge_nodes [ 0]},
			 {BAR3,&QUADsubedge_nodes [ 3]},
			 {BAR3,&QUADsubedge_nodes [ 6]},
			 {BAR3,&QUADsubedge_nodes [ 9]},
};
t_item QUAD4subedge  []={{BAR2,&QUADsubedge_nodes [ 0]},
			 {BAR2,&QUADsubedge_nodes [ 3]},
			 {BAR2,&QUADsubedge_nodes [ 6]},
			 {BAR2,&QUADsubedge_nodes [ 9]},
};
t_item TETRA10subedge[]={{BAR3,&TETRAsubedge_nodes[ 0]},
			 {BAR3,&TETRAsubedge_nodes[ 3]},
			 {BAR3,&TETRAsubedge_nodes[ 6]},
			 {BAR3,&TETRAsubedge_nodes[ 9]},
			 {BAR3,&TETRAsubedge_nodes[12]},
			 {BAR3,&TETRAsubedge_nodes[15]}
};
t_item TETRA4subedge []={{BAR2,&TETRAsubedge_nodes[ 0]},
			 {BAR2,&TETRAsubedge_nodes[ 3]},
			 {BAR2,&TETRAsubedge_nodes[ 6]},
			 {BAR2,&TETRAsubedge_nodes[ 9]},
			 {BAR2,&TETRAsubedge_nodes[12]},
			 {BAR2,&TETRAsubedge_nodes[15]}
};
t_item HEXA20subedge []={{BAR3,&HEXAsubedge_nodes [ 0]},
			 {BAR3,&HEXAsubedge_nodes [ 3]},
			 {BAR3,&HEXAsubedge_nodes [ 9]},
			 {BAR3,&HEXAsubedge_nodes [ 6]},
};
t_item HEXA8subedge  []={{BAR2,&HEXAsubedge_nodes [ 0]},
			 {BAR2,&HEXAsubedge_nodes [ 3]},
			 {BAR2,&HEXAsubedge_nodes [ 6]},
			 {BAR2,&HEXAsubedge_nodes [ 9]},
};
t_item PENTA6subedge []={{BAR2,&PENTAsubedge_nodes[ 0]},
			 {BAR2,&PENTAsubedge_nodes[ 3]},
			 {BAR2,&PENTAsubedge_nodes[ 6]},
			 {BAR2,&PENTAsubedge_nodes[ 9]},
			 {BAR2,&PENTAsubedge_nodes[12]},
			 {BAR2,&PENTAsubedge_nodes[15]},
			 {BAR2,&PENTAsubedge_nodes[18]},
			 {BAR2,&PENTAsubedge_nodes[21]},
			 {BAR2,&PENTAsubedge_nodes[24]}
};

t_item TETRA10subface[]={{TRIA6,&TETRAsubface_nodes[ 0]},
			 {TRIA6,&TETRAsubface_nodes[ 6]},
			 {TRIA6,&TETRAsubface_nodes[12]},
			 {TRIA6,&TETRAsubface_nodes[18]}
};
t_item TETRA4subface []={{TRIA3,&TETRAsubface_nodes[ 0]},
			 {TRIA3,&TETRAsubface_nodes[ 6]},
			 {TRIA3,&TETRAsubface_nodes[12]},
			 {TRIA3,&TETRAsubface_nodes[18]}
};
t_item HEXA20subface[]= {{QUAD8,&HEXAsubface_nodes [ 0]},
			 {QUAD8,&HEXAsubface_nodes [ 8]},
			 {QUAD8,&HEXAsubface_nodes [16]},
			 {QUAD8,&HEXAsubface_nodes [24]},
			 {QUAD8,&HEXAsubface_nodes [32]},
			 {QUAD8,&HEXAsubface_nodes [40]},
};
t_item HEXA8subface[] = {{QUAD4,&HEXAsubface_nodes [ 0]},
			 {QUAD4,&HEXAsubface_nodes [ 8]},
			 {QUAD4,&HEXAsubface_nodes [16]},
			 {QUAD4,&HEXAsubface_nodes [24]},
			 {QUAD4,&HEXAsubface_nodes [32]},
			 {QUAD4,&HEXAsubface_nodes [40]},
};
t_item PENTA6subface[]= {{TRIA3,&PENTAsubface_nodes[ 0]},
			 {QUAD4,&PENTAsubface_nodes[ 6]},
			 {QUAD4,&PENTAsubface_nodes[14]},
			 {TRIA3,&PENTAsubface_nodes[22]},
			 {QUAD4,&PENTAsubface_nodes[28]}

};

t_ELEMENT ELEMENT[] = {
  {BAR2,2,0,0,NULL,NULL},
  {BAR3,3,0,0,NULL,NULL},

  {TRIA3,3,3,0,NULL,TRIA3subedge},
  {TRIA6,6,3,0,NULL,TRIA6subedge},
  {QUAD4,4,4,0,NULL,QUAD4subedge},
  {QUAD8,8,4,0,NULL,QUAD8subedge},

  {TETRA4,  4,6,4,TETRA4subface, TETRA4subedge},
  {TETRA10,10,6,4,TETRA10subface,TETRA10subedge},

  {HEXA8,  8,12,6,HEXA8subface,  HEXA8subedge},
  {HEXA20,20,12,6,HEXA20subface, HEXA20subedge},

  {PENTA6, 6, 9,5,PENTA6subface, PENTA6subedge}
};


