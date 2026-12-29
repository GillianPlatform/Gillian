"use strict";

/**
  @id touch
  @pre (this == undefined) * (b == #b) * DataProp(#b, "x", 2)
  @post (ret == 0) * DataProp(#b, "x", 2)
*/
function touch(b) {
  return 0;
}

// Consuming b.x through #b empties the entry at the resolved location.
// The caller must reach its postcondition after touch returns the field.
/**
  @id valid
  @pre (this == undefined) * JSInternals() *
       scope(touch : #t) * JSFunctionObject(#t, "touch", #sc, #len, #proto) *
       (b == #b) * DataProp(#b, "x", 2)
  @post (ret == 7) * DataProp(#b, "x", 2)
*/
function valid(b) {
  touch(b);
  return 7;
}

/**
  @id framed
  @pre (this == undefined) * JSInternals() *
       scope(touch : #t) * JSFunctionObject(#t, "touch", #sc, #len, #proto) *
       (b == #b) * DataProp(#b, "x", 2) * DataProp(#b, "y", 3)
  @post (ret == 7) * DataProp(#b, "x", 2) * DataProp(#b, "y", 3)
*/
function framed(b) {
  touch(b);
  return 7;
}

/**
  @id invalid
  @pre (this == undefined) * JSInternals() *
       scope(touch : #t) * JSFunctionObject(#t, "touch", #sc, #len, #proto) *
       (b == #b) * DataProp(#b, "x", 2)
  @post (ret == 8) * DataProp(#b, "x", 2)
*/
function invalid(b) {
  touch(b);
  return 7;
}
