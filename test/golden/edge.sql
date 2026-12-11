-- create table ghost (id int);
/* create table phantom (
     id int
   ); */
create table users (
    id int primary key, -- trailing comment; with a semicolon
    "Display Name" text,
    _hidden int,
    "2fa_secret" text,
    age int check (age > 0 and age in (1,2,3)),
    check (id in (1,2))
);

create table "audit log" (
    id int,
    actor_id int not null,
    constraint actor_fk foreign key (actor_id) references Users (id)
);

create table users (id int, dup text);
create table Users (other int);

create table empty_cols ();

this is not sql ) ;

create table broken (id int, name 'unterminated
