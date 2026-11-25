#!/bin/bash

cargo build;
for example in scripts/*.la; do target/debug/lantern $example; done
