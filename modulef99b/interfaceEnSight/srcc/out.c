
/*
 *		    Copyright (c) 1994, 1995, 1996
 *	    Computational Engineering International, Inc.
 *			 All Rights Reserved.
 */

#include <stdio.h>
#include <string.h>
#include "eio.h"

static FILE *fp=NULL;

static int NodeID,ElemID,PartNum=1;

ElemType elemTypes[] = {	/* Indexed by element type defines */
    { "bar2",		2  },
    { "bar3",		3  },
    { "tria3",		3  },
    { "tria6",		6  },
    { "quad4",		4  },
    { "quad8",		8  },
    { "tetra4",		4  },
    { "tetra10",	10 },
    { "hexa8",		8  },
    { "hexa20",		20 },
    { "penta6",		6  },
};


int EnSightFileType=BINARY;

void writeDescrip(FILE *, char *);
void SaveGeoFile(char *);


/*
 * Set output type (ASCII or binary)
 */

void SetFileType(int type) {
    EnSightFileType = type;
}


/*
 * Write a complete geometry structure
 */

int WriteGeometry(char *fname, Geometry *geo) {
    int i,j;

    if(WriteGeoHeader(fname,geo->descrip1,geo->descrip2,
		   geo->nodeID,geo->elemID) < 0)
	return -1;

    WriteGeoCoords(False,geo->coords->num,geo->coords->id,geo->coords->coords);
    for(i=0; i<geo->numparts; i++) {
	WriteGeoPart(geo->parts[i]->descrip);
	for(j=0; j<geo->parts[i]->numelemsets; j++) {
	    WriteGeoElem(geo->parts[i]->elemSets[j]->type,
			 geo->parts[i]->elemSets[j]->numelems,
			 geo->parts[i]->elemSets[j]->id,
			 geo->parts[i]->elemSets[j]->nindx);
	}
    }

    return 1;
}


/*
 * Write geometry file header
 */

int WriteGeoHeader(char *fname, char *line1, char *line2,
		   int nodeid, int elemid) {

    if(fp != stdout && fp != NULL) fclose(fp);

    if(!fname) fp = stdout;
    else if((fp = fopen(fname,"w")) == NULL) return -1;

    SaveGeoFile(fname);

    NodeID = nodeid;
    ElemID = elemid;
    PartNum = 1;

    if(EnSightFileType == ASCII) {
	writeDescrip(fp,line1);
	writeDescrip(fp,line2);

	switch(nodeid) {
	  case ID_OFF:		fprintf(fp,"node id off\n");	break;
	  case ID_GIVEN:	fprintf(fp,"node id given\n");	break;
	  case ID_ASSIGN:	fprintf(fp,"node id assign\n");	break;
	  case ID_IGNORE:	fprintf(fp,"node id ignore\n");	break;
	  default:
	    fprintf(stderr,"Unknown node id scheme: %d\n",nodeid);
	    return -1;
	}
	
	switch(elemid) {
	  case ID_OFF:		fprintf(fp,"element id off\n");		break;
	  case ID_GIVEN:	fprintf(fp,"element id given\n");	break;
	  case ID_ASSIGN:	fprintf(fp,"element id assign\n");	break;
	  case ID_IGNORE:	fprintf(fp,"element id ignore\n");	break;
	  default:
	    fprintf(stderr,"Unknown element id scheme: %d\n",elemid);
	    return -1;
	}
	fflush(fp);
    }
    else {
	writeDescrip(fp,"C Binary");
	writeDescrip(fp,line1);
	writeDescrip(fp,line2);

	switch(nodeid) {
	  case ID_OFF:		writeDescrip(fp,"node id off");		break;
	  case ID_GIVEN:	writeDescrip(fp,"node id given");	break;
	  case ID_ASSIGN:	writeDescrip(fp,"node id assign");	break;
	  case ID_IGNORE:	writeDescrip(fp,"node id ignore");	break;
	  default:
	    fprintf(stderr,"Unknown node id scheme: %d\n",nodeid);
	    return -1;
	}
	
	switch(elemid) {
	  case ID_OFF:		writeDescrip(fp,"element id off");	break;
	  case ID_GIVEN:	writeDescrip(fp,"element id given");	break;
	  case ID_ASSIGN:	writeDescrip(fp,"element id assign");	break;
	  case ID_IGNORE:	writeDescrip(fp,"element id ignore");	break;
	  default:
	    fprintf(stderr,"Unknown element id scheme: %d\n",elemid);
	    return -1;
	}
    }

    return 1;
}


/*
 * Write particle geometry file header
 */

int WriteParticleGeoHeader(char *fname, char *line1) {

    if(fp != stdout && fp != NULL) fclose(fp);

    if(!fname) fp = stdout;
    else if((fp = fopen(fname,"w")) == NULL) return -1;

    if(EnSightFileType == BINARY)
	writeDescrip(fp,"C Binary");

    writeDescrip(fp,line1);
    writeDescrip(fp,"particle coordinates");

    return 1;
}


/*
 * Write a complete particle geometry structure
 */

int WriteParticleGeometry(char *fname, ParticleGeometry *geo) {

    if(WriteParticleGeoHeader(fname,geo->descrip1) < 0)
	return -1;

  /* Particle files ALWAYS have coord IDs */
    if(!geo->coords->id) {
	fprintf(stderr,"Error: particle files must always have coord IDs\n");
	return -1;
    }

    NodeID = ID_GIVEN;
    WriteGeoCoords(True,geo->coords->num,geo->coords->id,geo->coords->coords);
    return 1;
}


/*
 * Write coordinates for geometry file
 */

void WriteGeoCoords(int pc, int num, int *id, float *coords) {
    register int i;

    if(!pc)
	writeDescrip(fp,"coordinates");

    if(EnSightFileType == ASCII) {
	fprintf(fp,"%8d\n",num);

	if(NodeID == ID_GIVEN || NodeID == ID_IGNORE) {
	    for(i=0; i<num; i++) {
		fprintf(fp,"%8d%12.5e%12.5e%12.5e\n",id[i],
			*coords,*(coords+1),*(coords+2));
		coords += 3;
	    }
	}
	else {
	    for(i=0; i<num; i++) {
		fprintf(fp,"%12.5e%12.5e%12.5e\n",
			*coords,*(coords+1),*(coords+2));
		coords += 3;
	    }
	}
	fflush(fp);
    }
    else {
	fwrite(&num,sizeof(int),1,fp);
	if(NodeID == ID_GIVEN || NodeID == ID_IGNORE)
	    fwrite(id,sizeof(int),num,fp);
	fwrite(coords,sizeof(float),num*3,fp);
    }
}


/*
 * Set up for another part in geometry file
 */

void WriteGeoPart(char *line) {
    char buf[80];

    sprintf(buf,"part %d",PartNum++);
    writeDescrip(fp,buf);
    writeDescrip(fp,line);
}


/*
 * Write element info for geometry file.  Note the
 * use of the Elem structure to simplify the code.
 */

void WriteGeoElem(int elemtype, int num, int *id, int *nd) {
    register int i,j;

    writeDescrip(fp,elemTypes[elemtype].name);

    if(EnSightFileType == ASCII) {
	fprintf(fp,"%8d\n",num);
	for(i=0; i<num; i++) {
	    if(ElemID == ID_GIVEN || ElemID == ID_IGNORE)
		fprintf(fp,"%8d",id[i]);
	    for(j=0; j<elemTypes[elemtype].numnodes; j++)
		fprintf(fp,"%8d",*nd++);
	    fprintf(fp,"\n");
	}	
	fflush(fp);
    }
    else {
	fwrite(&num,sizeof(int),1,fp);
	if(ElemID == ID_GIVEN || ElemID == ID_IGNORE)
	    fwrite(id,sizeof(int),num,fp);
	fwrite(nd,sizeof(int),num*elemTypes[elemtype].numnodes,fp);
    }
}


/*
 * Write a descriptor line
 */

void writeDescrip(FILE *fp, char *cp) {
    char buf[80];

    if(EnSightFileType == ASCII) {
	fprintf(fp,"%s\n",cp);
	fflush(fp);
    }
    else {
	bzero(buf,80);
	strcpy(buf,cp);
	fwrite(buf,sizeof(char),80,fp);
    }
}


/* end out.c */
