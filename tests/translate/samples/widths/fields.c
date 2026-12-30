struct bits { unsigned f:3; };
unsigned inc(unsigned v) { struct bits b; b.f = v; b.f++; return b.f; }
unsigned inc_front(unsigned v) { struct bits b; b.f = v; ++b.f; return b.f; }
unsigned dec(unsigned v) { struct bits b; b.f = v; b.f--; return b.f; }
unsigned inc_value(unsigned v) { struct bits b; b.f = v; unsigned old = b.f++; return old * 16 + b.f; }
