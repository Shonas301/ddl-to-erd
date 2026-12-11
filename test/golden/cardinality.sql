create table people (
    id int primary key,
    email text unique
);

create table posts (
    id int primary key,
    author_id int not null references people(id),
    editor_id int references people(id),
    parent_id int references posts(id)
);

-- 1:1, not null
create table passports (
    person_id int not null unique references people(id),
    number text
);

-- 1:1 via pk
create table avatars (
    person_id int primary key references people(id)
);

-- 1:1, nullable
create table badges (
    owner_id int unique references people(id),
    label text
);

create table post_tags (
    post_id int not null,
    tag text not null,
    primary key (post_id, tag)
);

create table tag_votes (
    post_id int not null,
    tag text not null,
    voter_id int,
    foreign key (post_id, tag) references post_tags (post_id, tag),
    foreign key (voter_id) references voters (id)
);
