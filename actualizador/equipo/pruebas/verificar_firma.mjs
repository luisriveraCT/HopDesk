// Verifica con Node una firma del actualizador, igual que la Lambda:
//   node verificar_firma.mjs <archivo.json>   con {"texto","firma","n","e"}  ->  imprime true o false
import { readFileSync } from "node:fs";
import crypto from "node:crypto";
const { texto, firma, n, e } = JSON.parse(readFileSync(process.argv[2], "utf8").replace(/^﻿/, ""));
const llave = crypto.createPublicKey({ key: { kty: "RSA", n, e }, format: "jwk" });
console.log(crypto.verify("sha256", Buffer.from(texto, "utf8"), llave, Buffer.from(firma, "base64")));
