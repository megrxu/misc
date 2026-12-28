#include <iostream>
#include <fstream>
#include "hash_func.h"
#include <math.h>
#include <string.h>
#include <cstdlib>

void PBKDF2(unsigned char* passwd, int C, char* salt, u32* pswCheck);
void swap(char* a, char*b);

int main() {
	char filename[100];
 	printf("Please input the filename(shorter than 100 chars):\n");
	gets(filename);
	std::ifstream inFile(filename, std::ios::binary | std::ios::ate);
	std::ifstream::pos_type size;

	size = inFile.tellg();
	inFile.seekg(0, std::ios::beg);
	char oData[(int)size];
	u32 offset;
	inFile.read(oData, sizeof(char) * size);
	char* salt;
	int C;
	char* pwdCheck;
	
	if (((int*)(oData))[0] == 0x21726152 && ((int*)(oData))[1] == 0x0001071a)
		printf("\nRAR 5.0 Signature checked!\n");
	else{
		printf("\nNot an RAR 5.0 file!\n");
		exit(0);
	}
	
	for(int i=8;i<size-3;i++){
		if(oData[i] == 0x04 && oData[i+1] == 0x00 && oData[i+2] == 0x00 && oData[i+3] == 0x01){
			offset = i+4;
			break;
		}
	}
	
	C = pow(2, (int)*(oData + offset)) + 32;
	salt = oData + offset+1;
	pwdCheck = oData + offset+17;
	unsigned char password[5] = "0000";
	
	for(int i=0;i<4;i++){
		swap(salt+i*4, salt+i*4+3);
		swap(salt+i*4+1, salt+i*4+2);
	}
	for(int i=0;i<2;i++){
		swap(pwdCheck+i*4, pwdCheck+i*4+3);
		swap(pwdCheck+i*4+1, pwdCheck+i*4+2);
	}
	
	int m = '0' + 10;
	for(int i=0;i<10;i++){
		if ((password[0])==m)
			password[0] = '0';
		for(int j=0;j<10;j++){
			if ((password[1])==m)
				password[1] = '0';
			printf("%c%c\%\n", password[0], password[1]);
			for(int k=0;k<10;k++){
				if ((password[2])==m)
					password[2] = '0';
				for(int l=0;l<10;l++){
					if ((password[3])==m)
						password[3] = '0';
					PBKDF2(password, C, salt, (u32*)pwdCheck);
					password[3]++;
				}
				password[2]++;
			}
			password[1]++;
		}
		password[0]++;
	}
	
	inFile.close();
	printf("No password found: %s\n");
	return 0;
}

void swap(char* a, char*b){
	char k;
	k = *a;
	*a = *b;
	*b = k;
	return;
}

void PBKDF2(unsigned char* password, int C, char* salt, u32* pswCheck){
	
	u32 T1[8], T2[8];
	u32 mes[16] = { 0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0 };
	u32 pwd[16] = { 0,0,0,0,0x01,0x80000000,0,0,0,0,0,0,0,0,0,64*8+32*5};
	u32 check[2], _out[8], _salt[8];
	u32 INT2_0[4] = {0x80000000,0,0,0};
	u32 INT2_1[4] = {0,0,0,(64+32)*8};
	
	memcpy(pwd, salt, 16);
	memcpy(mes, password, 4);
	
 	hmac_sha256_pad(mes, mes+4, mes+8, mes+12, T1, T2);
	hmac_sha256_run(pwd, pwd+4, pwd+8, pwd+12, T1, T2, _salt);
	
	for(int i=0; i<8; i++){
		_out[i] = _salt[i];
	}
	
	for (int i=1;i<C;i++){
		memcpy(pwd, _salt, 32);
		hmac_sha256_run(pwd, pwd+4, INT2_0, INT2_1, T1, T2, _salt);
		for(int j=0; j<8; j++){
			_out[j] ^= _salt[j];
		}
	}
	check[0] = ((_out[0] ^ _out[2]) ^ _out[4]) ^ _out[6];
	check[1] = ((_out[1] ^ _out[3]) ^ _out[5]) ^ _out[7];
	
	if((check[0] == pswCheck[0]) && (check[1] == pswCheck[1])){
		printf("Password found: %c%c%c%c\n", password[3], password[2], password[1], password[0]);
		exit(0);
	}
}


