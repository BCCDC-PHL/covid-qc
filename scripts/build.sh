#!/bin/bash

mkdir -p target/release/{js,css}

npm run release

cp resources/public/js/main.js target/release/js/
cp resources/public/css/* target/release/css/
cp resources/public/index.html target/release/
cp -r resources/public/images target/release/
