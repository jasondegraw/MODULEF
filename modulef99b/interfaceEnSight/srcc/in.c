
/*
 *		    Copyright (c) 1994, 1995, 1996
 *	    Computational Engineering International, Inc.
 *			 All Rights Reserved.
 */

#include <stdio.h>
#include <string.h>
#include "eio.h"

#define MAXPARTS	512	/* artificial - can be raised */
#define MAXELEMSETS	 16	/* (per part) artificial - can be raised */

#define UNTESTED \
	fprintf(stderr,"Using untested code at line %d in %s!\n", \
		__LINE__,__FILE__)


static FILE *saveFP=NULL;

/* Internal routines */
char *readDescrip(FILE *);
static int IDscheme(FILE *);
static ElementSet *readElemSet(FILE *, int, int);
static int elementType(char *);


/*
 * Read a geometry file header
 */

Geometry *ReadGeoHeader(char *fname) {
    Geometry *geo;
    FILE *fp;
    char tmp[8];

    if(!fname) fp = stdin;
    else if((fp = fopen(fname,"r")) == NULL) return (Geometry *)NULL;

    allocate(geo,Geometry,1);

  /* Determine if ASCII or BINARY and load descriptors */
    fread(tmp,sizeof(char),8,fp);

  /* Watch out for a Fortran binary! */
    if(strncmp(tmp,"Fortran ",8)==0) {
	fprintf(stderr,"Error: can't handle Fortran binary format!\n");
	return NULL;
    }

    EnSightFileType = (strncmp(tmp,"C Binary",8)==0) ? BINARY : ASCII;
    rewind(fp);
    if(EnSightFileType == BINARY) readDescrip(fp);
    geo->descrip1 = strdup(readDescrip(fp));
    geo->descrip2 = strdup(readDescrip(fp));

  /* Determine node and element ID numbering schemes */
    geo->nodeID = IDscheme(fp);
    geo->elemID = IDscheme(fp);

    geo->coords = NULL;
    geo->parts = NULL;

  /* Need to maintain a handle on the input file so */
  /* possible subsequent external calls to ReadCoords */
  /* and ReadParts will have an input pipe. */
    saveFP = fp;

    return geo;
}


/*
 * Read a geometry file
 */

Geometry *ReadGeometry(char *fname) {
    Geometry *geo;
    FILE *fp;
    char tmp[8];

    if(!fname) fp = stdin;
    else if((fp = fopen(fname,"r")) == NULL) return (Geometry *)NULL;

    allocate(geo,Geometry,1);

  /* Determine if ASCII or BINARY and load descriptors */
    fread(tmp,sizeof(char),8,fp);

  /* Watch out for a Fortran binary! */
    if(strncmp(tmp,"Fortran ",8)==0) {
	fprintf(stderr,"Error: can't handle Fortran binary format!\n");
	return NULL;
    }

    EnSightFileType = (strncmp(tmp,"C Binary",8)==0) ? BINARY : ASCII;
    rewind(fp);
    if(EnSightFileType == BINARY) readDescrip(fp);
    geo->descrip1 = strdup(readDescrip(fp));
    geo->descrip2 = strdup(readDescrip(fp));

  /* Determine node and element ID numbering schemes */
    geo->nodeID = IDscheme(fp);
    geo->elemID = IDscheme(fp);

  /* Read coordinates and parts */
    geo->coords = ReadCoords(False,fp,geo->nodeID);
    geo->parts = ReadParts(fp, &geo->numparts, geo->elemID);

    fclose(fp);
    return geo;
}


/*
 * Read a measured/particle geometry file
 */

ParticleGeometry *ReadParticleGeometry(char *fname) {
    ParticleGeometry *geo;
    FILE *fp;
    char tmp[8];

    if(!fname) fp = stdin;
    else if((fp = fopen(fname,"r")) == NULL) return (ParticleGeometry *)NULL;

    allocate(geo,ParticleGeometry,1);

  /* Determine if ASCII or BINARY and load descriptors */
    fread(tmp,sizeof(char),8,fp);
    EnSightFileType = (strncmp(tmp,"C Binary",8)==0) ? BINARY : ASCII;
    rewind(fp);
    if(EnSightFileType == BINARY) readDescrip(fp);
    geo->descrip1 = strdup(readDescrip(fp));
    geo->descrip2 = strdup(readDescrip(fp));

  /* Read coordinates */
    geo->coords = ReadCoords(True,fp,ID_GIVEN);

    fclose(fp);
    return geo;
}


/*
 * Read a descriptor line
 */

char *readDescrip(FILE *fp) {
    static char buf[81];
    char *cp;

    if(EnSightFileType == ASCII) {
	if((fgets(buf,81,fp)) == NULL)
	    return NULL;

	if(buf[strlen(buf)-1] == '\n')
	    buf[strlen(buf)-1] = '\0';

	if(buf[0] == '\n') return NULL;
    }
    else {
	if((fread(buf,sizeof(char),80,fp)) != 80)
	    return NULL;

      /* Trim trialing white space */
	for(cp = &buf[78]; cp != buf; cp--) {
	    if(!isspace(*cp)) break;
	    *cp = '\0';
	}
    }

    return buf;
}


/*
 * Read a "node/element" "id off/given/assign/ignore"
 * line and return the appropriate numbering scheme code.
 */

static int IDscheme(FILE *fp) {
    char *buf;
    int i;	/* index into buf for <off/given/assign/ignore> start pos */

    buf = readDescrip(fp);
    i = (buf[0] == 'n') ? 8 : 11;

    if(buf[i] == 'o') return ID_OFF;
    if(buf[i] == 'g') return ID_GIVEN;
    if(buf[i] == 'a') return ID_ASSIGN;
    if(buf[i] == 'i') return ID_IGNORE;

    return ID_UNKNOWN;
}


/*
 * Read coordinates
 */

Coords *ReadCoords(int pc, FILE *fp, int nodeID) {
    Coords *cp;
    int i,j;

    if(!fp) fp = saveFP;
    if(!fp) {
	fprintf(stderr,"Bad file handle in ReadCoords\n");
	return (Coords *)NULL;
    }

    if(!pc) readDescrip(fp);	/* skip "coordinates" line */
    allocate(cp,Coords,1);

    if(EnSightFileType == ASCII) {
	fscanf(fp,"%d\n",&(cp->num));
	allocate(cp->coords,float,cp->num*3);

	if(nodeID == ID_GIVEN || nodeID == ID_IGNORE) {
	    allocate(cp->id,int,cp->num);
	    for(i=0,j=0; i<cp->num*3; i+=3) {
		fscanf(fp,"%8d%12e%12e%12e\n",
		       &(cp->id[j++]),&(cp->coords[i]),
		       &(cp->coords[i+1]),&(cp->coords[i+2]));
	    }
	}
	else {
	    for(i=0; i<cp->num*3; i+=3) {
		fscanf(fp,"%12e%12e%12e\n",
		       &(cp->coords[i]),&(cp->coords[i+1]),&(cp->coords[i+2]));
	    }
	}
    }
    else {
	fread(&(cp->num),sizeof(int),1,fp);
	if(nodeID == ID_GIVEN || nodeID == ID_IGNORE) {
	    allocate(cp->id,int,cp->num);
	    fread(cp->id,sizeof(int),cp->num,fp);
	}
	allocate(cp->coords,float,cp->num*3);
	fread(cp->coords,sizeof(float),cp->num*3,fp);	
    }

    return cp;
}


/*
 * Read parts
 */

Part **ReadParts(FILE *fp, int *numout, int elemID) {
    Part **pap;
    char *buf;
    int num=0,type,eof=False;

    if(!fp) fp = saveFP;
    if(!fp) {
	fprintf(stderr,"Bad file handle in ReadParts\n");
	return (Part **)NULL;
    }

    allocate(pap,Part *,MAXPARTS);
    readDescrip(fp);	/* first "part #" line */

    while(True) {
	allocate(pap[num],Part,1);
	pap[num]->descrip = strdup(readDescrip(fp));

	pap[num]->numelemsets = 0;
	allocate(pap[num]->elemSets,ElementSet *,MAXELEMSETS);

      /* Determine type of first element set */
	type = elementType(readDescrip(fp));

	while(True) {
	    pap[num]->elemSets[pap[num]->numelemsets] =
		readElemSet(fp,type,elemID);
	    if(++pap[num]->numelemsets == MAXELEMSETS) {
		fprintf(stderr,
			"Max element sets exceeded.  Raise MAXELEMSETS.\n");
		exit(1);
	    }

	  /* Read next line and watch for new part or EOF */
	    buf = readDescrip(fp);
	    if(buf == NULL || buf[0] == '\0') {
		eof = True;
		break;
	    }

	    if((strncmp(buf,"part",4)) == 0)
		break;

	  /* Otherwise we have another element set */
	    type = elementType(buf);
	}

	if(++num == MAXPARTS) {
	    fprintf(stderr,"Max parts exceeded.  Raise MAXPARTS.\n");
	    exit(1);
	}

	if(eof) break;
    }

    *numout = num;
    return pap;
}    


/*
 * Read an element set
 */

static ElementSet *readElemSet(FILE *fp, int type, int elemID) {
    ElementSet *ep;
    char *buf;
    int *id, *nindx;
    int i;

    allocate(ep,ElementSet,1);
    ep->type = type;
    ep->id = NULL;

  /* Read elements */
    if(EnSightFileType == ASCII) {

      /* Determine number of elements */
	buf = readDescrip(fp);
	sscanf(buf,"%d\n",&(ep->numelems));

	if(elemID == ID_GIVEN || elemID == ID_IGNORE) {
	    allocate(ep->id,int,ep->numelems);
	    id = ep->id;
	}

	switch (ep->type) {
	  case BAR2:
	    allocate(ep->nindx,int,ep->numelems*2);
	    nindx = ep->nindx;
	    if(elemID == ID_GIVEN || elemID == ID_IGNORE) {
		for(i=0; i<ep->numelems; i++,nindx+=2) {
		    fscanf(fp,"%8d%8d%8d\n",id++,nindx,nindx+1);
		}
	    }
	    else {
		for(i=0; i<ep->numelems; i++,nindx+=2) {
		    fscanf(fp,"%8d%8d\n",nindx,nindx+1);
		}
	    }
	    break;

	  case BAR3:
	  case TRIA3:
	    allocate(ep->nindx,int,ep->numelems*3);
	    nindx = ep->nindx;
	    if(elemID == ID_GIVEN || elemID == ID_IGNORE) {
		for(i=0; i<ep->numelems; i++,nindx+=3) {
		    fscanf(fp,"%8d%8d%8d%8d\n",id++,nindx,nindx+1,nindx+2);
		}
	    }
	    else {
		for(i=0; i<ep->numelems; i++,nindx+=3) {
		    fscanf(fp,"%8d%8d%8d\n",nindx,nindx+1,nindx+2);
		}
	    }
	    break;

	  case QUAD4:
	  case TETRA4:
	    allocate(ep->nindx,int,ep->numelems*4);
	    nindx = ep->nindx;
	    if(elemID == ID_GIVEN || elemID == ID_IGNORE) {
		for(i=0; i<ep->numelems; i++,nindx+=4) {
		    fscanf(fp,"%8d%8d%8d%8d%8d\n",id++,
			   nindx,nindx+1,nindx+2,nindx+3);
		}
	    }
	    else {
		for(i=0; i<ep->numelems; i++,nindx+=4) {
		    fscanf(fp,"%8d%8d%8d%8d\n",nindx,nindx+1,nindx+2,nindx+3);
		}
	    }
	    break;

	  case TRIA6:
	  case PENTA6:
	    allocate(ep->nindx,int,ep->numelems*6);
	    nindx = ep->nindx;
	    if(elemID == ID_GIVEN || elemID == ID_IGNORE) {
		for(i=0; i<ep->numelems; i++,nindx+=6) {
		    fscanf(fp,"%8d%8d%8d%8d%8d%8d%8d\n",
			   id++,nindx,nindx+1,nindx+2,nindx+3,
			   nindx+4,nindx+5);
		}
	    }
	    else {
		for(i=0; i<ep->numelems; i++,nindx+=6) {
		    fscanf(fp,"%8d%8d%8d%8d%8d%8d\n",
			   nindx,nindx+1,nindx+2,nindx+3,
			   nindx+4,nindx+5);
		}
	    }
	    break;

	  case QUAD8:
	  case HEXA8:
	    allocate(ep->nindx,int,ep->numelems*8);
	    nindx = ep->nindx;
	    if(elemID == ID_GIVEN || elemID == ID_IGNORE) {
		for(i=0; i<ep->numelems; i++,nindx+=8) {
		    fscanf(fp,"%8d%8d%8d%8d%8d%8d%8d%8d%8d\n",
			   id++,nindx,nindx+1,nindx+2,nindx+3,
			   nindx+4,nindx+5,nindx+6,nindx+7);
		}
	    }
	    else {
		for(i=0; i<ep->numelems; i++,nindx+=8) {
		    fscanf(fp,"%8d%8d%8d%8d%8d%8d%8d%8d\n",
			   nindx,nindx+1,nindx+2,nindx+3,
			   nindx+4,nindx+5,nindx+6,nindx+7);
		}
	    }

	    break;

	  case TETRA10:
	    allocate(ep->nindx,int,ep->numelems*10);
	    nindx = ep->nindx;
	    if(elemID == ID_GIVEN || elemID == ID_IGNORE) {
		for(i=0; i<ep->numelems; i++,nindx+=10) {
		    fscanf(fp,"%8d%8d%8d%8d%8d%8d%8d%8d%8d%8d%8d\n",
			   id++,nindx,nindx+1,nindx+2,nindx+3,
			   nindx+4,nindx+5,nindx+6,nindx+7,nindx+8,nindx+9);
		}
	    }
	    else {
		for(i=0; i<ep->numelems; i++,nindx+=10) {
		    fscanf(fp,"%8d%8d%8d%8d%8d%8d%8d%8d%8d%8d\n",
			   nindx,nindx+1,nindx+2,nindx+3,
			   nindx+4,nindx+5,nindx+6,nindx+7,nindx+8,nindx+9);
		}
	    }
	    break;

	  case HEXA20:
	    UNTESTED;
	    allocate(ep->nindx,int,ep->numelems*20);
	    nindx = ep->nindx;
	    if(elemID == ID_GIVEN || elemID == ID_IGNORE) {
		for(i=0; i<ep->numelems; i++,nindx+=20) {
		    fscanf(fp,
	   "%8d%8d%8d%8d%8d%8d%8d%8d%8d%8d%8d%8d%8d%8d%8d%8d%8d%8d%8d%8d%8d\n",
			   id++,nindx,nindx+1,nindx+2,nindx+3,
			   nindx+4,nindx+5,nindx+6,nindx+7,nindx+8,nindx+9,
			   nindx+10,nindx+11,nindx+12,nindx+13,nindx+14,
			   nindx+15,nindx+16,nindx+17,nindx+18,nindx+19);
		}
	    }
	    else {
		for(i=0; i<ep->numelems; i++,nindx+=20) {
		    fscanf(fp,
	      "%8d%8d%8d%8d%8d%8d%8d%8d%8d%8d%8d%8d%8d%8d%8d%8d%8d%8d%8d%8d\n",
			   nindx,nindx+1,nindx+2,nindx+3,
			   nindx+4,nindx+5,nindx+6,nindx+7,nindx+8,nindx+9,
			   nindx+10,nindx+11,nindx+12,nindx+13,nindx+14,
			   nindx+15,nindx+16,nindx+17,nindx+18,nindx+19);
		}
	    }
	    break;
	}
    }
    else {
	fread(&(ep->numelems),sizeof(int),1,fp);
	allocate(ep->nindx,int,ep->numelems*elemTypes[ep->type].numnodes);
	if(elemID == ID_GIVEN || elemID == ID_IGNORE) {
	    allocate(ep->id,int,ep->numelems);
	    fread(ep->id,sizeof(int),ep->numelems,fp);
	}
	fread(ep->nindx,sizeof(int),
	       ep->numelems*elemTypes[ep->type].numnodes,fp);
    }

    return ep;
}


/*
 * Determine element set type
 */

static int elementType(char *buf) {

    if(strncmp(buf,"bar2",4) == 0)	return BAR2;
    if(strncmp(buf,"bar3",4) == 0)	return BAR3;
    if(strncmp(buf,"tria3",5) == 0)	return TRIA3;
    if(strncmp(buf,"tria6",5) == 0)	return TRIA6;
    if(strncmp(buf,"quad4",5) == 0)	return QUAD4;
    if(strncmp(buf,"quad8",5) == 0)	return QUAD8;
    if(strncmp(buf,"tetra4",6) == 0)	return TETRA4;
    if(strncmp(buf,"tetra10",7) == 0)	return TETRA10;
    if(strncmp(buf,"hexa8",5) == 0)	return HEXA8;
    if(strncmp(buf,"hexa20",6) == 0)	return HEXA20;
    if(strncmp(buf,"penta6",6) == 0)	return PENTA6;

    fprintf(stderr,"unknown element type: %s\n",buf);
    return -1;
}


/* end in.c */
