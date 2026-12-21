#[allow(unused_imports)]
use crate::proof_kernel::*;
use ::aver_rt::aver_list_match;

::aver_rt::thin_sum! {
    #[derive(Debug)]
    pub Proof / Proof__view / Proof__pair {
        0 PJoint(Proof__PJoint),
        1 PMeasure(Proof__PMeasure),
        2 PRefl(Proof__PRefl),
        3 PSymm(Proof__PSymm),
        4 PTrans(Proof__PTrans),
        5 PCongr(Proof__PCongr),
        6 PUnfold(Proof__PUnfold),
        7 PConst(Proof__PConst),
        8 PArm(Proof__PArm),
        9 PProj(Proof__PProj),
        10 PCell(Proof__PCell),
        11 PHyp(Proof__PHyp),
        12 PRule(Proof__PRule),
        13 PLaw(Proof__PLaw),
        14 PCompute(Proof__PCompute),
        15 PCases(Proof__PCases),
        16 PSplit(Proof__PSplit),
        17 PHave(Proof__PHave),
        18 PEnum(Proof__PEnum),
        19 PAbsurd(Proof__PAbsurd),
        20 PInduct(Proof__PInduct),
        21 PListInduct(Proof__PListInduct),
        22 PListCases(Proof__PListCases),
        23 PLenInduct(Proof__PLenInduct),
        24 PSizeInduct(Proof__PSizeInduct),
        25 PSubterm(Proof__PSubterm),
        26 PRing(Proof__PRing),
        27 PLinear(Proof__PLinear),
    }
}

impl std::fmt::Debug for Proof {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        std::fmt::Debug::fmt(&self.view(), f)
    }
}

impl std::hash::Hash for Proof {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        aver_rt::shared_hash::hash(self, state)
    }
}

impl aver_rt::WalkHash for Proof {
    fn stream<H: std::hash::Hasher>(&self, state: &mut H, left: u32) -> u32 {
        match self.view() {
            Proof__view::PJoint(f) => {
                std::hash::Hash::hash(&0u32, state);
                if left == 0 {
                    return 0;
                }
                let left = left - 1;
                std::hash::Hash::hash(&f.0, state);
                std::hash::Hash::hash(&f.1, state);
                let left = aver_rt::shared_items::stream_items(
                    f.2.iter(),
                    state,
                    left,
                    |x, state, left| aver_rt::WalkHash::stream(&(*x), state, left),
                );
                let left = aver_rt::shared_items::stream_items(
                    f.3.iter(),
                    state,
                    left,
                    |x, state, left| aver_rt::WalkHash::stream(&(*x), state, left),
                );
                left
            }
            Proof__view::PMeasure(f) => {
                std::hash::Hash::hash(&1u32, state);
                let left = aver_rt::shared_items::stream_items(
                    f.0.iter(),
                    state,
                    left,
                    |x, state, left| aver_rt::WalkHash::stream(&(*x), state, left),
                );
                left
            }
            Proof__view::PRefl(f) => {
                std::hash::Hash::hash(&2u32, state);
                let left = aver_rt::WalkHash::stream(&f.0, state, left);
                left
            }
            Proof__view::PSymm(f) => {
                std::hash::Hash::hash(&3u32, state);
                let left = aver_rt::WalkHash::stream(&f.0, state, left);
                left
            }
            Proof__view::PTrans(f) => {
                std::hash::Hash::hash(&4u32, state);
                if left == 0 {
                    return 0;
                }
                let left = left - 1;
                let left = aver_rt::shared_items::stream_items(
                    f.0.iter(),
                    state,
                    left,
                    |x, state, left| aver_rt::WalkHash::stream(&(*x), state, left),
                );
                let left = aver_rt::shared_items::stream_items(
                    f.1.iter(),
                    state,
                    left,
                    |x, state, left| aver_rt::WalkHash::stream(&(*x), state, left),
                );
                left
            }
            Proof__view::PCongr(f) => {
                std::hash::Hash::hash(&5u32, state);
                if left == 0 {
                    return 0;
                }
                let left = left - 1;
                let left = aver_rt::WalkHash::stream(&f.0, state, left);
                let left = aver_rt::WalkHash::stream(&f.1, state, left);
                left
            }
            Proof__view::PUnfold(f) => {
                std::hash::Hash::hash(&6u32, state);
                if left == 0 {
                    return 0;
                }
                let left = left - 1;
                std::hash::Hash::hash(&f.1, state);
                std::hash::Hash::hash(&f.0, state);
                let left = aver_rt::shared_items::stream_items(
                    f.2.iter(),
                    state,
                    left,
                    |x, state, left| aver_rt::WalkHash::stream(&(*x), state, left),
                );
                let left = aver_rt::shared_items::stream_items(
                    f.3.iter(),
                    state,
                    left,
                    |x, state, left| aver_rt::WalkHash::stream(&(*x), state, left),
                );
                let left = aver_rt::shared_items::stream_items(
                    f.4.iter(),
                    state,
                    left,
                    |x, state, left| aver_rt::WalkHash::stream(&(*x), state, left),
                );
                left
            }
            Proof__view::PConst(f) => {
                std::hash::Hash::hash(&7u32, state);
                std::hash::Hash::hash(&f.0, state);
                left
            }
            Proof__view::PArm(f) => {
                std::hash::Hash::hash(&8u32, state);
                if left == 0 {
                    return 0;
                }
                let left = left - 1;
                std::hash::Hash::hash(&f.0, state);
                let left = aver_rt::shared_items::stream_items(
                    f.1.iter(),
                    state,
                    left,
                    |x, state, left| aver_rt::WalkHash::stream(&(*x), state, left),
                );
                let left = aver_rt::WalkHash::stream(&f.2, state, left);
                let left = aver_rt::WalkHash::stream(&f.3, state, left);
                left
            }
            Proof__view::PProj(f) => {
                std::hash::Hash::hash(&9u32, state);
                let left = aver_rt::WalkHash::stream(&f.0, state, left);
                left
            }
            Proof__view::PCell(f) => {
                std::hash::Hash::hash(&10u32, state);
                let left = aver_rt::WalkHash::stream(&f.0, state, left);
                left
            }
            Proof__view::PHyp(f) => {
                std::hash::Hash::hash(&11u32, state);
                std::hash::Hash::hash(&f.0, state);
                left
            }
            Proof__view::PRule(f) => {
                std::hash::Hash::hash(&12u32, state);
                std::hash::Hash::hash(&f.0, state);
                std::hash::Hash::hash(&f.1, state);
                let left = aver_rt::shared_items::stream_items(
                    f.2.iter(),
                    state,
                    left,
                    |x, state, left| aver_rt::WalkHash::stream(&(*x), state, left),
                );
                left
            }
            Proof__view::PLaw(f) => {
                std::hash::Hash::hash(&13u32, state);
                std::hash::Hash::hash(&f.0, state);
                std::hash::Hash::hash(&f.1, state);
                let left = aver_rt::shared_items::stream_items(
                    f.2.iter(),
                    state,
                    left,
                    |x, state, left| aver_rt::WalkHash::stream(&(*x), state, left),
                );
                left
            }
            Proof__view::PCompute(f) => {
                std::hash::Hash::hash(&14u32, state);
                if left == 0 {
                    return 0;
                }
                let left = left - 1;
                let left = aver_rt::WalkHash::stream(&f.0, state, left);
                let left = aver_rt::WalkHash::stream(&f.1, state, left);
                left
            }
            Proof__view::PCases(f) => {
                std::hash::Hash::hash(&15u32, state);
                if left == 0 {
                    return 0;
                }
                let left = left - 1;
                let left = aver_rt::WalkHash::stream(&f.0, state, left);
                std::hash::Hash::hash(&f.1, state);
                let left = aver_rt::WalkHash::stream(&f.2, state, left);
                let left = aver_rt::WalkHash::stream(&f.3, state, left);
                left
            }
            Proof__view::PSplit(f) => {
                std::hash::Hash::hash(&16u32, state);
                if left == 0 {
                    return 0;
                }
                let left = left - 1;
                let left = aver_rt::WalkHash::stream(&f.0, state, left);
                std::hash::Hash::hash(&f.1, state);
                let left = aver_rt::shared_items::stream_items(
                    f.2.iter(),
                    state,
                    left,
                    |x, state, left| aver_rt::WalkHash::stream(&(*x), state, left),
                );
                let left = aver_rt::shared_items::stream_items(
                    f.3.iter(),
                    state,
                    left,
                    |x, state, left| aver_rt::WalkHash::stream(&(*x), state, left),
                );
                left
            }
            Proof__view::PHave(f) => {
                std::hash::Hash::hash(&17u32, state);
                if left == 0 {
                    return 0;
                }
                let left = left - 1;
                std::hash::Hash::hash(&f.0, state);
                let left = aver_rt::WalkHash::stream(&f.1, state, left);
                let left = aver_rt::WalkHash::stream(&f.2, state, left);
                let left = aver_rt::WalkHash::stream(&f.3, state, left);
                left
            }
            Proof__view::PEnum(f) => {
                std::hash::Hash::hash(&18u32, state);
                if left == 0 {
                    return 0;
                }
                let left = left - 1;
                std::hash::Hash::hash(&f.0, state);
                let left = aver_rt::WalkHash::stream(&f.1, state, left);
                let left = aver_rt::WalkHash::stream(&f.2, state, left);
                let left = aver_rt::shared_items::stream_items(
                    f.3.iter(),
                    state,
                    left,
                    |x, state, left| aver_rt::WalkHash::stream(&(*x), state, left),
                );
                left
            }
            Proof__view::PAbsurd(f) => {
                std::hash::Hash::hash(&19u32, state);
                if left == 0 {
                    return 0;
                }
                let left = left - 1;
                let left = aver_rt::WalkHash::stream(&f.0, state, left);
                let left = aver_rt::WalkHash::stream(&f.1, state, left);
                let left = aver_rt::WalkHash::stream(&f.2, state, left);
                left
            }
            Proof__view::PInduct(f) => {
                std::hash::Hash::hash(&20u32, state);
                if left == 0 {
                    return 0;
                }
                let left = left - 1;
                std::hash::Hash::hash(&f.0, state);
                let left = aver_rt::shared_items::stream_items(
                    f.1.iter(),
                    state,
                    left,
                    |x, state, left| aver_rt::WalkHash::stream(&(*x), state, left),
                );
                let left = aver_rt::WalkHash::stream(&f.2, state, left);
                let left = aver_rt::WalkHash::stream(&f.3, state, left);
                std::hash::Hash::hash(&f.4, state);
                let left = aver_rt::shared_items::stream_items(
                    f.5.iter(),
                    state,
                    left,
                    |x, state, left| aver_rt::WalkHash::stream(&(*x), state, left),
                );
                left
            }
            Proof__view::PListInduct(f) => {
                std::hash::Hash::hash(&21u32, state);
                if left == 0 {
                    return 0;
                }
                let left = left - 1;
                let left = aver_rt::WalkHash::stream(&f.0, state, left);
                let left = aver_rt::WalkHash::stream(&f.1, state, left);
                let left = aver_rt::WalkHash::stream(&f.2, state, left);
                std::hash::Hash::hash(&f.3, state);
                let left = aver_rt::WalkHash::stream(&f.4, state, left);
                std::hash::Hash::hash(&f.5, state);
                std::hash::Hash::hash(&f.6, state);
                std::hash::Hash::hash(&f.7, state);
                let left = aver_rt::shared_items::stream_items(
                    f.8.iter(),
                    state,
                    left,
                    |x, state, left| aver_rt::WalkHash::stream(&(*x), state, left),
                );
                let left = aver_rt::WalkHash::stream(&f.9, state, left);
                left
            }
            Proof__view::PListCases(f) => {
                std::hash::Hash::hash(&22u32, state);
                if left == 0 {
                    return 0;
                }
                let left = left - 1;
                std::hash::Hash::hash(&f.0, state);
                let left = aver_rt::WalkHash::stream(&f.1, state, left);
                let left = aver_rt::WalkHash::stream(&f.2, state, left);
                let left = aver_rt::WalkHash::stream(&f.3, state, left);
                std::hash::Hash::hash(&f.4, state);
                std::hash::Hash::hash(&f.5, state);
                let left = aver_rt::WalkHash::stream(&f.6, state, left);
                left
            }
            Proof__view::PLenInduct(f) => {
                std::hash::Hash::hash(&23u32, state);
                if left == 0 {
                    return 0;
                }
                let left = left - 1;
                std::hash::Hash::hash(&f.0, state);
                let left = aver_rt::WalkHash::stream(&f.1, state, left);
                let left = aver_rt::WalkHash::stream(&f.2, state, left);
                std::hash::Hash::hash(&f.3, state);
                std::hash::Hash::hash(&f.4, state);
                std::hash::Hash::hash(&f.5, state);
                std::hash::Hash::hash(&f.6, state);
                std::hash::Hash::hash(&f.7, state);
                let left = aver_rt::WalkHash::stream(&f.8, state, left);
                left
            }
            Proof__view::PSizeInduct(f) => {
                std::hash::Hash::hash(&24u32, state);
                if left == 0 {
                    return 0;
                }
                let left = left - 1;
                std::hash::Hash::hash(&f.0, state);
                let left = aver_rt::WalkHash::stream(&f.1, state, left);
                let left = aver_rt::WalkHash::stream(&f.2, state, left);
                std::hash::Hash::hash(&f.3, state);
                std::hash::Hash::hash(&f.4, state);
                std::hash::Hash::hash(&f.5, state);
                std::hash::Hash::hash(&f.6, state);
                std::hash::Hash::hash(&f.7, state);
                let left = aver_rt::WalkHash::stream(&f.8, state, left);
                left
            }
            Proof__view::PSubterm(f) => {
                std::hash::Hash::hash(&25u32, state);
                if left == 0 {
                    return 0;
                }
                let left = left - 1;
                let left = aver_rt::WalkHash::stream(&f.0, state, left);
                let left = aver_rt::WalkHash::stream(&f.1, state, left);
                std::hash::Hash::hash(&f.2, state);
                left
            }
            Proof__view::PRing(f) => {
                std::hash::Hash::hash(&26u32, state);
                if left == 0 {
                    return 0;
                }
                let left = left - 1;
                let left = aver_rt::WalkHash::stream(&f.0, state, left);
                let left = aver_rt::WalkHash::stream(&f.1, state, left);
                left
            }
            Proof__view::PLinear(f) => {
                std::hash::Hash::hash(&27u32, state);
                let left = aver_rt::WalkHash::stream(&f.1, state, left);
                std::hash::Hash::hash(&f.0, state);
                std::hash::Hash::hash(&f.2, state);
                std::hash::Hash::hash(&f.3, state);
                std::hash::Hash::hash(&f.4, state);
                left
            }
        }
    }

    fn walk_hash(&self, walk: aver_rt::HashWalk<'_>) -> u64 {
        match self.view() {
            Proof__view::PJoint(f) => walk.node(self, |walk, h| {
                std::hash::Hash::hash(&0u32, h);
                std::hash::Hash::hash(&f.0, h);
                std::hash::Hash::hash(&f.1, h);
                std::hash::Hasher::write_u64(
                    h,
                    aver_rt::shared_items::parts_list(&f.2, walk, |x, walk| {
                        aver_rt::WalkHash::walk_hash(&(*x), walk)
                    }),
                );
                std::hash::Hasher::write_u64(
                    h,
                    aver_rt::shared_items::parts_list(&f.3, walk, |x, walk| {
                        aver_rt::WalkHash::walk_hash(&(*x), walk)
                    }),
                );
            }),
            Proof__view::PMeasure(f) => walk.node(self, |walk, h| {
                std::hash::Hash::hash(&1u32, h);
                std::hash::Hasher::write_u64(
                    h,
                    aver_rt::shared_items::parts_list(&f.0, walk, |x, walk| {
                        aver_rt::WalkHash::walk_hash(&(*x), walk)
                    }),
                );
            }),
            Proof__view::PRefl(f) => walk.node(self, |walk, h| {
                std::hash::Hash::hash(&2u32, h);
                std::hash::Hasher::write_u64(h, aver_rt::WalkHash::walk_hash(&f.0, walk));
            }),
            Proof__view::PSymm(f) => walk.node(self, |walk, h| {
                std::hash::Hash::hash(&3u32, h);
                std::hash::Hasher::write_u64(h, aver_rt::WalkHash::walk_hash(&f.0, walk));
            }),
            Proof__view::PTrans(f) => walk.node(self, |walk, h| {
                std::hash::Hash::hash(&4u32, h);
                std::hash::Hasher::write_u64(
                    h,
                    aver_rt::shared_items::parts_list(&f.0, walk, |x, walk| {
                        aver_rt::WalkHash::walk_hash(&(*x), walk)
                    }),
                );
                std::hash::Hasher::write_u64(
                    h,
                    aver_rt::shared_items::parts_list(&f.1, walk, |x, walk| {
                        aver_rt::WalkHash::walk_hash(&(*x), walk)
                    }),
                );
            }),
            Proof__view::PCongr(f) => walk.node(self, |walk, h| {
                std::hash::Hash::hash(&5u32, h);
                std::hash::Hasher::write_u64(h, aver_rt::WalkHash::walk_hash(&f.0, walk));
                std::hash::Hasher::write_u64(h, aver_rt::WalkHash::walk_hash(&f.1, walk));
            }),
            Proof__view::PUnfold(f) => walk.node(self, |walk, h| {
                std::hash::Hash::hash(&6u32, h);
                std::hash::Hash::hash(&f.1, h);
                std::hash::Hash::hash(&f.0, h);
                std::hash::Hasher::write_u64(
                    h,
                    aver_rt::shared_items::parts_list(&f.2, walk, |x, walk| {
                        aver_rt::WalkHash::walk_hash(&(*x), walk)
                    }),
                );
                std::hash::Hasher::write_u64(
                    h,
                    aver_rt::shared_items::parts_list(&f.3, walk, |x, walk| {
                        aver_rt::WalkHash::walk_hash(&(*x), walk)
                    }),
                );
                std::hash::Hasher::write_u64(
                    h,
                    aver_rt::shared_items::parts_list(&f.4, walk, |x, walk| {
                        aver_rt::WalkHash::walk_hash(&(*x), walk)
                    }),
                );
            }),
            Proof__view::PConst(f) => walk.node(self, |_, h| {
                std::hash::Hash::hash(&7u32, h);
                std::hash::Hash::hash(&f.0, h);
            }),
            Proof__view::PArm(f) => walk.node(self, |walk, h| {
                std::hash::Hash::hash(&8u32, h);
                std::hash::Hash::hash(&f.0, h);
                std::hash::Hasher::write_u64(
                    h,
                    aver_rt::shared_items::parts_list(&f.1, walk, |x, walk| {
                        aver_rt::WalkHash::walk_hash(&(*x), walk)
                    }),
                );
                std::hash::Hasher::write_u64(h, aver_rt::WalkHash::walk_hash(&f.2, walk));
                std::hash::Hasher::write_u64(h, aver_rt::WalkHash::walk_hash(&f.3, walk));
            }),
            Proof__view::PProj(f) => walk.node(self, |walk, h| {
                std::hash::Hash::hash(&9u32, h);
                std::hash::Hasher::write_u64(h, aver_rt::WalkHash::walk_hash(&f.0, walk));
            }),
            Proof__view::PCell(f) => walk.node(self, |walk, h| {
                std::hash::Hash::hash(&10u32, h);
                std::hash::Hasher::write_u64(h, aver_rt::WalkHash::walk_hash(&f.0, walk));
            }),
            Proof__view::PHyp(f) => walk.node(self, |_, h| {
                std::hash::Hash::hash(&11u32, h);
                std::hash::Hash::hash(&f.0, h);
            }),
            Proof__view::PRule(f) => walk.node(self, |walk, h| {
                std::hash::Hash::hash(&12u32, h);
                std::hash::Hash::hash(&f.0, h);
                std::hash::Hash::hash(&f.1, h);
                std::hash::Hasher::write_u64(
                    h,
                    aver_rt::shared_items::parts_list(&f.2, walk, |x, walk| {
                        aver_rt::WalkHash::walk_hash(&(*x), walk)
                    }),
                );
            }),
            Proof__view::PLaw(f) => walk.node(self, |walk, h| {
                std::hash::Hash::hash(&13u32, h);
                std::hash::Hash::hash(&f.0, h);
                std::hash::Hash::hash(&f.1, h);
                std::hash::Hasher::write_u64(
                    h,
                    aver_rt::shared_items::parts_list(&f.2, walk, |x, walk| {
                        aver_rt::WalkHash::walk_hash(&(*x), walk)
                    }),
                );
            }),
            Proof__view::PCompute(f) => walk.node(self, |walk, h| {
                std::hash::Hash::hash(&14u32, h);
                std::hash::Hasher::write_u64(h, aver_rt::WalkHash::walk_hash(&f.0, walk));
                std::hash::Hasher::write_u64(h, aver_rt::WalkHash::walk_hash(&f.1, walk));
            }),
            Proof__view::PCases(f) => walk.node(self, |walk, h| {
                std::hash::Hash::hash(&15u32, h);
                std::hash::Hasher::write_u64(h, aver_rt::WalkHash::walk_hash(&f.0, walk));
                std::hash::Hash::hash(&f.1, h);
                std::hash::Hasher::write_u64(h, aver_rt::WalkHash::walk_hash(&f.2, walk));
                std::hash::Hasher::write_u64(h, aver_rt::WalkHash::walk_hash(&f.3, walk));
            }),
            Proof__view::PSplit(f) => walk.node(self, |walk, h| {
                std::hash::Hash::hash(&16u32, h);
                std::hash::Hasher::write_u64(h, aver_rt::WalkHash::walk_hash(&f.0, walk));
                std::hash::Hash::hash(&f.1, h);
                std::hash::Hasher::write_u64(
                    h,
                    aver_rt::shared_items::parts_list(&f.2, walk, |x, walk| {
                        aver_rt::WalkHash::walk_hash(&(*x), walk)
                    }),
                );
                std::hash::Hasher::write_u64(
                    h,
                    aver_rt::shared_items::parts_list(&f.3, walk, |x, walk| {
                        aver_rt::WalkHash::walk_hash(&(*x), walk)
                    }),
                );
            }),
            Proof__view::PHave(f) => walk.node(self, |walk, h| {
                std::hash::Hash::hash(&17u32, h);
                std::hash::Hash::hash(&f.0, h);
                std::hash::Hasher::write_u64(h, aver_rt::WalkHash::walk_hash(&f.1, walk));
                std::hash::Hasher::write_u64(h, aver_rt::WalkHash::walk_hash(&f.2, walk));
                std::hash::Hasher::write_u64(h, aver_rt::WalkHash::walk_hash(&f.3, walk));
            }),
            Proof__view::PEnum(f) => walk.node(self, |walk, h| {
                std::hash::Hash::hash(&18u32, h);
                std::hash::Hash::hash(&f.0, h);
                std::hash::Hasher::write_u64(h, aver_rt::WalkHash::walk_hash(&f.1, walk));
                std::hash::Hasher::write_u64(h, aver_rt::WalkHash::walk_hash(&f.2, walk));
                std::hash::Hasher::write_u64(
                    h,
                    aver_rt::shared_items::parts_list(&f.3, walk, |x, walk| {
                        aver_rt::WalkHash::walk_hash(&(*x), walk)
                    }),
                );
            }),
            Proof__view::PAbsurd(f) => walk.node(self, |walk, h| {
                std::hash::Hash::hash(&19u32, h);
                std::hash::Hasher::write_u64(h, aver_rt::WalkHash::walk_hash(&f.0, walk));
                std::hash::Hasher::write_u64(h, aver_rt::WalkHash::walk_hash(&f.1, walk));
                std::hash::Hasher::write_u64(h, aver_rt::WalkHash::walk_hash(&f.2, walk));
            }),
            Proof__view::PInduct(f) => walk.node(self, |walk, h| {
                std::hash::Hash::hash(&20u32, h);
                std::hash::Hash::hash(&f.0, h);
                std::hash::Hasher::write_u64(
                    h,
                    aver_rt::shared_items::parts_list(&f.1, walk, |x, walk| {
                        aver_rt::WalkHash::walk_hash(&(*x), walk)
                    }),
                );
                std::hash::Hasher::write_u64(h, aver_rt::WalkHash::walk_hash(&f.2, walk));
                std::hash::Hasher::write_u64(h, aver_rt::WalkHash::walk_hash(&f.3, walk));
                std::hash::Hash::hash(&f.4, h);
                std::hash::Hasher::write_u64(
                    h,
                    aver_rt::shared_items::parts_list(&f.5, walk, |x, walk| {
                        aver_rt::WalkHash::walk_hash(&(*x), walk)
                    }),
                );
            }),
            Proof__view::PListInduct(f) => walk.node(self, |walk, h| {
                std::hash::Hash::hash(&21u32, h);
                std::hash::Hasher::write_u64(h, aver_rt::WalkHash::walk_hash(&f.0, walk));
                std::hash::Hasher::write_u64(h, aver_rt::WalkHash::walk_hash(&f.1, walk));
                std::hash::Hasher::write_u64(h, aver_rt::WalkHash::walk_hash(&f.2, walk));
                std::hash::Hash::hash(&f.3, h);
                std::hash::Hasher::write_u64(h, aver_rt::WalkHash::walk_hash(&f.4, walk));
                std::hash::Hash::hash(&f.5, h);
                std::hash::Hash::hash(&f.6, h);
                std::hash::Hash::hash(&f.7, h);
                std::hash::Hasher::write_u64(
                    h,
                    aver_rt::shared_items::parts_list(&f.8, walk, |x, walk| {
                        aver_rt::WalkHash::walk_hash(&(*x), walk)
                    }),
                );
                std::hash::Hasher::write_u64(h, aver_rt::WalkHash::walk_hash(&f.9, walk));
            }),
            Proof__view::PListCases(f) => walk.node(self, |walk, h| {
                std::hash::Hash::hash(&22u32, h);
                std::hash::Hash::hash(&f.0, h);
                std::hash::Hasher::write_u64(h, aver_rt::WalkHash::walk_hash(&f.1, walk));
                std::hash::Hasher::write_u64(h, aver_rt::WalkHash::walk_hash(&f.2, walk));
                std::hash::Hasher::write_u64(h, aver_rt::WalkHash::walk_hash(&f.3, walk));
                std::hash::Hash::hash(&f.4, h);
                std::hash::Hash::hash(&f.5, h);
                std::hash::Hasher::write_u64(h, aver_rt::WalkHash::walk_hash(&f.6, walk));
            }),
            Proof__view::PLenInduct(f) => walk.node(self, |walk, h| {
                std::hash::Hash::hash(&23u32, h);
                std::hash::Hash::hash(&f.0, h);
                std::hash::Hasher::write_u64(h, aver_rt::WalkHash::walk_hash(&f.1, walk));
                std::hash::Hasher::write_u64(h, aver_rt::WalkHash::walk_hash(&f.2, walk));
                std::hash::Hash::hash(&f.3, h);
                std::hash::Hash::hash(&f.4, h);
                std::hash::Hash::hash(&f.5, h);
                std::hash::Hash::hash(&f.6, h);
                std::hash::Hash::hash(&f.7, h);
                std::hash::Hasher::write_u64(h, aver_rt::WalkHash::walk_hash(&f.8, walk));
            }),
            Proof__view::PSizeInduct(f) => walk.node(self, |walk, h| {
                std::hash::Hash::hash(&24u32, h);
                std::hash::Hash::hash(&f.0, h);
                std::hash::Hasher::write_u64(h, aver_rt::WalkHash::walk_hash(&f.1, walk));
                std::hash::Hasher::write_u64(h, aver_rt::WalkHash::walk_hash(&f.2, walk));
                std::hash::Hash::hash(&f.3, h);
                std::hash::Hash::hash(&f.4, h);
                std::hash::Hash::hash(&f.5, h);
                std::hash::Hash::hash(&f.6, h);
                std::hash::Hash::hash(&f.7, h);
                std::hash::Hasher::write_u64(h, aver_rt::WalkHash::walk_hash(&f.8, walk));
            }),
            Proof__view::PSubterm(f) => walk.node(self, |walk, h| {
                std::hash::Hash::hash(&25u32, h);
                std::hash::Hasher::write_u64(h, aver_rt::WalkHash::walk_hash(&f.0, walk));
                std::hash::Hasher::write_u64(h, aver_rt::WalkHash::walk_hash(&f.1, walk));
                std::hash::Hash::hash(&f.2, h);
            }),
            Proof__view::PRing(f) => walk.node(self, |walk, h| {
                std::hash::Hash::hash(&26u32, h);
                std::hash::Hasher::write_u64(h, aver_rt::WalkHash::walk_hash(&f.0, walk));
                std::hash::Hasher::write_u64(h, aver_rt::WalkHash::walk_hash(&f.1, walk));
            }),
            Proof__view::PLinear(f) => walk.node(self, |walk, h| {
                std::hash::Hash::hash(&27u32, h);
                std::hash::Hasher::write_u64(h, aver_rt::WalkHash::walk_hash(&f.1, walk));
                std::hash::Hash::hash(&f.0, h);
                std::hash::Hash::hash(&f.2, h);
                std::hash::Hash::hash(&f.3, h);
                std::hash::Hash::hash(&f.4, h);
            }),
        }
    }
}

impl Eq for Proof {}

#[derive(Clone, Debug, Eq, Hash)]
#[repr(C)]
pub struct Proof__PJoint(
    pub AverStr,
    pub aver_rt::AverList<Law>,
    pub aver_rt::AverList<Proof>,
    pub aver_rt::AverList<Script>,
);

impl PartialEq for Proof__PJoint {
    fn eq(&self, other: &Self) -> bool {
        std::ptr::eq(self, other)
            || self.0 == other.0 && self.1 == other.1 && self.2 == other.2 && self.3 == other.3
    }
}

impl aver_rt::WalkEq for Proof__PJoint {
    fn walk_eq<'v>(&'v self, other: &'v Self, walk: aver_rt::Walk<'_, 'v>) -> bool {
        self.0 == other.0
            && self.1 == other.1
            && aver_rt::shared_items::eq_list(&self.2, &other.2, walk, |x, y, walk| {
                (*x).walk_eq(&(*y), walk)
            })
            && aver_rt::shared_items::eq_list(&self.3, &other.3, walk, |x, y, walk| {
                (*x).walk_eq(&(*y), walk)
            })
    }
}

impl aver_rt::thin::HandOver for Proof__PJoint {}

#[derive(Clone, Debug, Eq, Hash)]
#[repr(C)]
pub struct Proof__PMeasure(pub aver_rt::AverList<MeasureClaim>);

impl PartialEq for Proof__PMeasure {
    fn eq(&self, other: &Self) -> bool {
        std::ptr::eq(self, other) || self.0 == other.0
    }
}

impl aver_rt::WalkEq for Proof__PMeasure {
    fn walk_eq<'v>(&'v self, other: &'v Self, walk: aver_rt::Walk<'_, 'v>) -> bool {
        aver_rt::shared_items::eq_list(&self.0, &other.0, walk, |x, y, walk| {
            (*x).walk_eq(&(*y), walk)
        })
    }
}

impl aver_rt::thin::HandOver for Proof__PMeasure {}

#[derive(Clone, Debug, Eq, Hash)]
#[repr(C)]
pub struct Proof__PRefl(pub crate::proof_kernel::aver_generated::kernel::term::Term);

impl PartialEq for Proof__PRefl {
    fn eq(&self, other: &Self) -> bool {
        std::ptr::eq(self, other) || self.0 == other.0
    }
}

impl aver_rt::WalkEq for Proof__PRefl {
    fn walk_eq<'v>(&'v self, other: &'v Self, walk: aver_rt::Walk<'_, 'v>) -> bool {
        self.0.walk_eq(&other.0, walk)
    }
}

impl aver_rt::thin::HandOver for Proof__PRefl {
    fn hand_over(self, pending: aver_rt::thin::Pending<'_>) {
        aver_rt::thin::HandOver::hand_over(self.0, pending);
    }
}

#[derive(Clone, Debug, Eq, Hash)]
#[repr(C)]
pub struct Proof__PSymm(pub Proof);

impl PartialEq for Proof__PSymm {
    fn eq(&self, other: &Self) -> bool {
        std::ptr::eq(self, other) || self.0 == other.0
    }
}

impl aver_rt::WalkEq for Proof__PSymm {
    fn walk_eq<'v>(&'v self, other: &'v Self, walk: aver_rt::Walk<'_, 'v>) -> bool {
        self.0.walk_eq(&other.0, walk)
    }
}

impl aver_rt::thin::HandOver for Proof__PSymm {
    fn hand_over(self, pending: aver_rt::thin::Pending<'_>) {
        aver_rt::thin::HandOver::hand_over(self.0, pending);
    }
}

#[derive(Clone, Debug, Eq, Hash)]
#[repr(C)]
pub struct Proof__PTrans(
    pub aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term>,
    pub aver_rt::AverList<Proof>,
);

impl PartialEq for Proof__PTrans {
    fn eq(&self, other: &Self) -> bool {
        std::ptr::eq(self, other) || self.0 == other.0 && self.1 == other.1
    }
}

impl aver_rt::WalkEq for Proof__PTrans {
    fn walk_eq<'v>(&'v self, other: &'v Self, walk: aver_rt::Walk<'_, 'v>) -> bool {
        aver_rt::shared_items::eq_list(&self.0, &other.0, walk, |x, y, walk| {
            (*x).walk_eq(&(*y), walk)
        }) && aver_rt::shared_items::eq_list(&self.1, &other.1, walk, |x, y, walk| {
            (*x).walk_eq(&(*y), walk)
        })
    }
}

impl aver_rt::thin::HandOver for Proof__PTrans {}

#[derive(Clone, Debug, Eq, Hash)]
#[repr(C)]
pub struct Proof__PCongr(
    pub crate::proof_kernel::aver_generated::kernel::term::Term,
    pub Proof,
);

impl PartialEq for Proof__PCongr {
    fn eq(&self, other: &Self) -> bool {
        std::ptr::eq(self, other) || self.0 == other.0 && self.1 == other.1
    }
}

impl aver_rt::WalkEq for Proof__PCongr {
    fn walk_eq<'v>(&'v self, other: &'v Self, walk: aver_rt::Walk<'_, 'v>) -> bool {
        self.0.walk_eq(&other.0, walk) && self.1.walk_eq(&other.1, walk)
    }
}

impl aver_rt::thin::HandOver for Proof__PCongr {
    fn hand_over(self, pending: aver_rt::thin::Pending<'_>) {
        aver_rt::thin::HandOver::hand_over(self.0, pending);
        aver_rt::thin::HandOver::hand_over(self.1, pending);
    }
}

#[derive(Clone, Eq, Hash)]
#[repr(C)]
pub struct Proof__PUnfold(
    pub aver_rt::AverInt,
    pub AverStr,
    pub aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term>,
    pub aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term>,
    pub aver_rt::AverList<Proof>,
);

impl PartialEq for Proof__PUnfold {
    fn eq(&self, other: &Self) -> bool {
        std::ptr::eq(self, other)
            || self.0 == other.0
                && self.1 == other.1
                && self.2 == other.2
                && self.3 == other.3
                && self.4 == other.4
    }
}

impl aver_rt::WalkEq for Proof__PUnfold {
    fn walk_eq<'v>(&'v self, other: &'v Self, walk: aver_rt::Walk<'_, 'v>) -> bool {
        self.0 == other.0
            && self.1 == other.1
            && aver_rt::shared_items::eq_list(&self.2, &other.2, walk, |x, y, walk| {
                (*x).walk_eq(&(*y), walk)
            })
            && aver_rt::shared_items::eq_list(&self.3, &other.3, walk, |x, y, walk| {
                (*x).walk_eq(&(*y), walk)
            })
            && aver_rt::shared_items::eq_list(&self.4, &other.4, walk, |x, y, walk| {
                (*x).walk_eq(&(*y), walk)
            })
    }
}

impl aver_rt::thin::HandOver for Proof__PUnfold {}

impl std::fmt::Debug for Proof__PUnfold {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_tuple("Proof__PUnfold")
            .field(&self.1)
            .field(&self.0)
            .field(&self.2)
            .field(&self.3)
            .field(&self.4)
            .finish()
    }
}

#[derive(Clone, Debug, Eq, Hash)]
#[repr(C)]
pub struct Proof__PConst(pub AverStr);

impl PartialEq for Proof__PConst {
    fn eq(&self, other: &Self) -> bool {
        std::ptr::eq(self, other) || self.0 == other.0
    }
}

impl aver_rt::thin::HandOver for Proof__PConst {}

#[derive(Clone, Debug, Eq, Hash)]
#[repr(C)]
pub struct Proof__PArm(
    pub aver_rt::AverInt,
    pub aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term>,
    pub crate::proof_kernel::aver_generated::kernel::term::Term,
    pub Proof,
);

impl PartialEq for Proof__PArm {
    fn eq(&self, other: &Self) -> bool {
        std::ptr::eq(self, other)
            || self.0 == other.0 && self.1 == other.1 && self.2 == other.2 && self.3 == other.3
    }
}

impl aver_rt::WalkEq for Proof__PArm {
    fn walk_eq<'v>(&'v self, other: &'v Self, walk: aver_rt::Walk<'_, 'v>) -> bool {
        self.0 == other.0
            && aver_rt::shared_items::eq_list(&self.1, &other.1, walk, |x, y, walk| {
                (*x).walk_eq(&(*y), walk)
            })
            && self.2.walk_eq(&other.2, walk)
            && self.3.walk_eq(&other.3, walk)
    }
}

impl aver_rt::thin::HandOver for Proof__PArm {
    fn hand_over(self, pending: aver_rt::thin::Pending<'_>) {
        aver_rt::thin::HandOver::hand_over(self.2, pending);
        aver_rt::thin::HandOver::hand_over(self.3, pending);
    }
}

#[derive(Clone, Debug, Eq, Hash)]
#[repr(C)]
pub struct Proof__PProj(pub crate::proof_kernel::aver_generated::kernel::term::Term);

impl PartialEq for Proof__PProj {
    fn eq(&self, other: &Self) -> bool {
        std::ptr::eq(self, other) || self.0 == other.0
    }
}

impl aver_rt::WalkEq for Proof__PProj {
    fn walk_eq<'v>(&'v self, other: &'v Self, walk: aver_rt::Walk<'_, 'v>) -> bool {
        self.0.walk_eq(&other.0, walk)
    }
}

impl aver_rt::thin::HandOver for Proof__PProj {
    fn hand_over(self, pending: aver_rt::thin::Pending<'_>) {
        aver_rt::thin::HandOver::hand_over(self.0, pending);
    }
}

#[derive(Clone, Debug, Eq, Hash)]
#[repr(C)]
pub struct Proof__PCell(pub crate::proof_kernel::aver_generated::kernel::term::Term);

impl PartialEq for Proof__PCell {
    fn eq(&self, other: &Self) -> bool {
        std::ptr::eq(self, other) || self.0 == other.0
    }
}

impl aver_rt::WalkEq for Proof__PCell {
    fn walk_eq<'v>(&'v self, other: &'v Self, walk: aver_rt::Walk<'_, 'v>) -> bool {
        self.0.walk_eq(&other.0, walk)
    }
}

impl aver_rt::thin::HandOver for Proof__PCell {
    fn hand_over(self, pending: aver_rt::thin::Pending<'_>) {
        aver_rt::thin::HandOver::hand_over(self.0, pending);
    }
}

#[derive(Clone, Debug, Eq, Hash)]
#[repr(C)]
pub struct Proof__PHyp(pub AverStr);

impl PartialEq for Proof__PHyp {
    fn eq(&self, other: &Self) -> bool {
        std::ptr::eq(self, other) || self.0 == other.0
    }
}

impl aver_rt::thin::HandOver for Proof__PHyp {}

#[derive(Clone, Debug, Eq, Hash)]
#[repr(C)]
pub struct Proof__PRule(
    pub AverStr,
    pub aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding>,
    pub aver_rt::AverList<Proof>,
);

impl PartialEq for Proof__PRule {
    fn eq(&self, other: &Self) -> bool {
        std::ptr::eq(self, other) || self.0 == other.0 && self.1 == other.1 && self.2 == other.2
    }
}

impl aver_rt::WalkEq for Proof__PRule {
    fn walk_eq<'v>(&'v self, other: &'v Self, walk: aver_rt::Walk<'_, 'v>) -> bool {
        self.0 == other.0
            && self.1 == other.1
            && aver_rt::shared_items::eq_list(&self.2, &other.2, walk, |x, y, walk| {
                (*x).walk_eq(&(*y), walk)
            })
    }
}

impl aver_rt::thin::HandOver for Proof__PRule {}

#[derive(Clone, Debug, Eq, Hash)]
#[repr(C)]
pub struct Proof__PLaw(
    pub AverStr,
    pub aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding>,
    pub aver_rt::AverList<Proof>,
);

impl PartialEq for Proof__PLaw {
    fn eq(&self, other: &Self) -> bool {
        std::ptr::eq(self, other) || self.0 == other.0 && self.1 == other.1 && self.2 == other.2
    }
}

impl aver_rt::WalkEq for Proof__PLaw {
    fn walk_eq<'v>(&'v self, other: &'v Self, walk: aver_rt::Walk<'_, 'v>) -> bool {
        self.0 == other.0
            && self.1 == other.1
            && aver_rt::shared_items::eq_list(&self.2, &other.2, walk, |x, y, walk| {
                (*x).walk_eq(&(*y), walk)
            })
    }
}

impl aver_rt::thin::HandOver for Proof__PLaw {}

#[derive(Clone, Debug, Eq, Hash)]
#[repr(C)]
pub struct Proof__PCompute(
    pub crate::proof_kernel::aver_generated::kernel::term::Term,
    pub crate::proof_kernel::aver_generated::kernel::term::Term,
);

impl PartialEq for Proof__PCompute {
    fn eq(&self, other: &Self) -> bool {
        std::ptr::eq(self, other) || self.0 == other.0 && self.1 == other.1
    }
}

impl aver_rt::WalkEq for Proof__PCompute {
    fn walk_eq<'v>(&'v self, other: &'v Self, walk: aver_rt::Walk<'_, 'v>) -> bool {
        self.0.walk_eq(&other.0, walk) && self.1.walk_eq(&other.1, walk)
    }
}

impl aver_rt::thin::HandOver for Proof__PCompute {
    fn hand_over(self, pending: aver_rt::thin::Pending<'_>) {
        aver_rt::thin::HandOver::hand_over(self.0, pending);
        aver_rt::thin::HandOver::hand_over(self.1, pending);
    }
}

#[derive(Clone, Debug, Eq, Hash)]
#[repr(C)]
pub struct Proof__PCases(
    pub crate::proof_kernel::aver_generated::kernel::term::Term,
    pub AverStr,
    pub Proof,
    pub Proof,
);

impl PartialEq for Proof__PCases {
    fn eq(&self, other: &Self) -> bool {
        std::ptr::eq(self, other)
            || self.1 == other.1 && self.0 == other.0 && self.2 == other.2 && self.3 == other.3
    }
}

impl aver_rt::WalkEq for Proof__PCases {
    fn walk_eq<'v>(&'v self, other: &'v Self, walk: aver_rt::Walk<'_, 'v>) -> bool {
        self.1 == other.1
            && self.0.walk_eq(&other.0, walk)
            && self.2.walk_eq(&other.2, walk)
            && self.3.walk_eq(&other.3, walk)
    }
}

impl aver_rt::thin::HandOver for Proof__PCases {
    fn hand_over(self, pending: aver_rt::thin::Pending<'_>) {
        aver_rt::thin::HandOver::hand_over(self.0, pending);
        aver_rt::thin::HandOver::hand_over(self.2, pending);
        aver_rt::thin::HandOver::hand_over(self.3, pending);
    }
}

#[derive(Clone, Debug, Eq, Hash)]
#[repr(C)]
pub struct Proof__PSplit(
    pub crate::proof_kernel::aver_generated::kernel::term::Term,
    pub AverStr,
    pub aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term>,
    pub aver_rt::AverList<SplitCase>,
);

impl PartialEq for Proof__PSplit {
    fn eq(&self, other: &Self) -> bool {
        std::ptr::eq(self, other)
            || self.1 == other.1 && self.0 == other.0 && self.2 == other.2 && self.3 == other.3
    }
}

impl aver_rt::WalkEq for Proof__PSplit {
    fn walk_eq<'v>(&'v self, other: &'v Self, walk: aver_rt::Walk<'_, 'v>) -> bool {
        self.1 == other.1
            && self.0.walk_eq(&other.0, walk)
            && aver_rt::shared_items::eq_list(&self.2, &other.2, walk, |x, y, walk| {
                (*x).walk_eq(&(*y), walk)
            })
            && aver_rt::shared_items::eq_list(&self.3, &other.3, walk, |x, y, walk| {
                (*x).walk_eq(&(*y), walk)
            })
    }
}

impl aver_rt::thin::HandOver for Proof__PSplit {
    fn hand_over(self, pending: aver_rt::thin::Pending<'_>) {
        aver_rt::thin::HandOver::hand_over(self.0, pending);
    }
}

#[derive(Clone, Debug, Eq, Hash)]
#[repr(C)]
pub struct Proof__PHave(
    pub AverStr,
    pub crate::proof_kernel::aver_generated::kernel::term::Term,
    pub Proof,
    pub Proof,
);

impl PartialEq for Proof__PHave {
    fn eq(&self, other: &Self) -> bool {
        std::ptr::eq(self, other)
            || self.0 == other.0 && self.1 == other.1 && self.2 == other.2 && self.3 == other.3
    }
}

impl aver_rt::WalkEq for Proof__PHave {
    fn walk_eq<'v>(&'v self, other: &'v Self, walk: aver_rt::Walk<'_, 'v>) -> bool {
        self.0 == other.0
            && self.1.walk_eq(&other.1, walk)
            && self.2.walk_eq(&other.2, walk)
            && self.3.walk_eq(&other.3, walk)
    }
}

impl aver_rt::thin::HandOver for Proof__PHave {
    fn hand_over(self, pending: aver_rt::thin::Pending<'_>) {
        aver_rt::thin::HandOver::hand_over(self.1, pending);
        aver_rt::thin::HandOver::hand_over(self.2, pending);
        aver_rt::thin::HandOver::hand_over(self.3, pending);
    }
}

#[derive(Clone, Debug, Eq, Hash)]
#[repr(C)]
pub struct Proof__PEnum(
    pub AverStr,
    pub crate::proof_kernel::aver_generated::kernel::term::Term,
    pub crate::proof_kernel::aver_generated::kernel::term::Term,
    pub aver_rt::AverList<Proof>,
);

impl PartialEq for Proof__PEnum {
    fn eq(&self, other: &Self) -> bool {
        std::ptr::eq(self, other)
            || self.0 == other.0 && self.1 == other.1 && self.2 == other.2 && self.3 == other.3
    }
}

impl aver_rt::WalkEq for Proof__PEnum {
    fn walk_eq<'v>(&'v self, other: &'v Self, walk: aver_rt::Walk<'_, 'v>) -> bool {
        self.0 == other.0
            && self.1.walk_eq(&other.1, walk)
            && self.2.walk_eq(&other.2, walk)
            && aver_rt::shared_items::eq_list(&self.3, &other.3, walk, |x, y, walk| {
                (*x).walk_eq(&(*y), walk)
            })
    }
}

impl aver_rt::thin::HandOver for Proof__PEnum {
    fn hand_over(self, pending: aver_rt::thin::Pending<'_>) {
        aver_rt::thin::HandOver::hand_over(self.1, pending);
        aver_rt::thin::HandOver::hand_over(self.2, pending);
    }
}

#[derive(Clone, Debug, Eq, Hash)]
#[repr(C)]
pub struct Proof__PAbsurd(
    pub Proof,
    pub crate::proof_kernel::aver_generated::kernel::term::Term,
    pub crate::proof_kernel::aver_generated::kernel::term::Term,
);

impl PartialEq for Proof__PAbsurd {
    fn eq(&self, other: &Self) -> bool {
        std::ptr::eq(self, other) || self.0 == other.0 && self.1 == other.1 && self.2 == other.2
    }
}

impl aver_rt::WalkEq for Proof__PAbsurd {
    fn walk_eq<'v>(&'v self, other: &'v Self, walk: aver_rt::Walk<'_, 'v>) -> bool {
        self.0.walk_eq(&other.0, walk)
            && self.1.walk_eq(&other.1, walk)
            && self.2.walk_eq(&other.2, walk)
    }
}

impl aver_rt::thin::HandOver for Proof__PAbsurd {
    fn hand_over(self, pending: aver_rt::thin::Pending<'_>) {
        aver_rt::thin::HandOver::hand_over(self.0, pending);
        aver_rt::thin::HandOver::hand_over(self.1, pending);
        aver_rt::thin::HandOver::hand_over(self.2, pending);
    }
}

#[derive(Clone, Debug, Eq, Hash)]
#[repr(C)]
pub struct Proof__PInduct(
    pub AverStr,
    pub aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term>,
    pub crate::proof_kernel::aver_generated::kernel::term::Term,
    pub crate::proof_kernel::aver_generated::kernel::term::Term,
    pub aver_rt::AverList<AverStr>,
    pub aver_rt::AverList<Case>,
);

impl PartialEq for Proof__PInduct {
    fn eq(&self, other: &Self) -> bool {
        std::ptr::eq(self, other)
            || self.0 == other.0
                && self.1 == other.1
                && self.2 == other.2
                && self.3 == other.3
                && self.4 == other.4
                && self.5 == other.5
    }
}

impl aver_rt::WalkEq for Proof__PInduct {
    fn walk_eq<'v>(&'v self, other: &'v Self, walk: aver_rt::Walk<'_, 'v>) -> bool {
        self.0 == other.0
            && aver_rt::shared_items::eq_list(&self.1, &other.1, walk, |x, y, walk| {
                (*x).walk_eq(&(*y), walk)
            })
            && self.2.walk_eq(&other.2, walk)
            && self.3.walk_eq(&other.3, walk)
            && self.4 == other.4
            && aver_rt::shared_items::eq_list(&self.5, &other.5, walk, |x, y, walk| {
                (*x).walk_eq(&(*y), walk)
            })
    }
}

impl aver_rt::thin::HandOver for Proof__PInduct {
    fn hand_over(self, pending: aver_rt::thin::Pending<'_>) {
        aver_rt::thin::HandOver::hand_over(self.2, pending);
        aver_rt::thin::HandOver::hand_over(self.3, pending);
    }
}

#[derive(Clone, Debug, Eq, Hash)]
#[repr(C)]
pub struct Proof__PListInduct(
    pub crate::proof_kernel::aver_generated::kernel::term::Term,
    pub crate::proof_kernel::aver_generated::kernel::term::Term,
    pub crate::proof_kernel::aver_generated::kernel::term::Term,
    pub aver_rt::AverList<AverStr>,
    pub Proof,
    pub AverStr,
    pub AverStr,
    pub aver_rt::AverList<AverStr>,
    pub aver_rt::AverList<IhAt>,
    pub Proof,
);

impl PartialEq for Proof__PListInduct {
    fn eq(&self, other: &Self) -> bool {
        std::ptr::eq(self, other)
            || self.5 == other.5
                && self.6 == other.6
                && self.0 == other.0
                && self.1 == other.1
                && self.2 == other.2
                && self.3 == other.3
                && self.4 == other.4
                && self.7 == other.7
                && self.8 == other.8
                && self.9 == other.9
    }
}

impl aver_rt::WalkEq for Proof__PListInduct {
    fn walk_eq<'v>(&'v self, other: &'v Self, walk: aver_rt::Walk<'_, 'v>) -> bool {
        self.5 == other.5
            && self.6 == other.6
            && self.0.walk_eq(&other.0, walk)
            && self.1.walk_eq(&other.1, walk)
            && self.2.walk_eq(&other.2, walk)
            && self.3 == other.3
            && self.4.walk_eq(&other.4, walk)
            && self.7 == other.7
            && aver_rt::shared_items::eq_list(&self.8, &other.8, walk, |x, y, walk| {
                (*x).walk_eq(&(*y), walk)
            })
            && self.9.walk_eq(&other.9, walk)
    }
}

impl aver_rt::thin::HandOver for Proof__PListInduct {
    fn hand_over(self, pending: aver_rt::thin::Pending<'_>) {
        aver_rt::thin::HandOver::hand_over(self.0, pending);
        aver_rt::thin::HandOver::hand_over(self.1, pending);
        aver_rt::thin::HandOver::hand_over(self.2, pending);
        aver_rt::thin::HandOver::hand_over(self.4, pending);
        aver_rt::thin::HandOver::hand_over(self.9, pending);
    }
}

#[derive(Clone, Debug, Eq, Hash)]
#[repr(C)]
pub struct Proof__PListCases(
    pub AverStr,
    pub crate::proof_kernel::aver_generated::kernel::term::Term,
    pub crate::proof_kernel::aver_generated::kernel::term::Term,
    pub Proof,
    pub AverStr,
    pub AverStr,
    pub Proof,
);

impl PartialEq for Proof__PListCases {
    fn eq(&self, other: &Self) -> bool {
        std::ptr::eq(self, other)
            || self.0 == other.0
                && self.4 == other.4
                && self.5 == other.5
                && self.1 == other.1
                && self.2 == other.2
                && self.3 == other.3
                && self.6 == other.6
    }
}

impl aver_rt::WalkEq for Proof__PListCases {
    fn walk_eq<'v>(&'v self, other: &'v Self, walk: aver_rt::Walk<'_, 'v>) -> bool {
        self.0 == other.0
            && self.4 == other.4
            && self.5 == other.5
            && self.1.walk_eq(&other.1, walk)
            && self.2.walk_eq(&other.2, walk)
            && self.3.walk_eq(&other.3, walk)
            && self.6.walk_eq(&other.6, walk)
    }
}

impl aver_rt::thin::HandOver for Proof__PListCases {
    fn hand_over(self, pending: aver_rt::thin::Pending<'_>) {
        aver_rt::thin::HandOver::hand_over(self.1, pending);
        aver_rt::thin::HandOver::hand_over(self.2, pending);
        aver_rt::thin::HandOver::hand_over(self.3, pending);
        aver_rt::thin::HandOver::hand_over(self.6, pending);
    }
}

#[derive(Clone, Debug, Eq, Hash)]
#[repr(C)]
pub struct Proof__PLenInduct(
    pub AverStr,
    pub crate::proof_kernel::aver_generated::kernel::term::Term,
    pub crate::proof_kernel::aver_generated::kernel::term::Term,
    pub aver_rt::AverList<AverStr>,
    pub aver_rt::AverList<AverStr>,
    pub AverStr,
    pub AverStr,
    pub AverStr,
    pub Proof,
);

impl PartialEq for Proof__PLenInduct {
    fn eq(&self, other: &Self) -> bool {
        std::ptr::eq(self, other)
            || self.0 == other.0
                && self.5 == other.5
                && self.6 == other.6
                && self.7 == other.7
                && self.1 == other.1
                && self.2 == other.2
                && self.3 == other.3
                && self.4 == other.4
                && self.8 == other.8
    }
}

impl aver_rt::WalkEq for Proof__PLenInduct {
    fn walk_eq<'v>(&'v self, other: &'v Self, walk: aver_rt::Walk<'_, 'v>) -> bool {
        self.0 == other.0
            && self.5 == other.5
            && self.6 == other.6
            && self.7 == other.7
            && self.1.walk_eq(&other.1, walk)
            && self.2.walk_eq(&other.2, walk)
            && self.3 == other.3
            && self.4 == other.4
            && self.8.walk_eq(&other.8, walk)
    }
}

impl aver_rt::thin::HandOver for Proof__PLenInduct {
    fn hand_over(self, pending: aver_rt::thin::Pending<'_>) {
        aver_rt::thin::HandOver::hand_over(self.1, pending);
        aver_rt::thin::HandOver::hand_over(self.2, pending);
        aver_rt::thin::HandOver::hand_over(self.8, pending);
    }
}

#[derive(Clone, Debug, Eq, Hash)]
#[repr(C)]
pub struct Proof__PSizeInduct(
    pub AverStr,
    pub crate::proof_kernel::aver_generated::kernel::term::Term,
    pub crate::proof_kernel::aver_generated::kernel::term::Term,
    pub aver_rt::AverList<AverStr>,
    pub aver_rt::AverList<AverStr>,
    pub AverStr,
    pub AverStr,
    pub AverStr,
    pub Proof,
);

impl PartialEq for Proof__PSizeInduct {
    fn eq(&self, other: &Self) -> bool {
        std::ptr::eq(self, other)
            || self.0 == other.0
                && self.5 == other.5
                && self.6 == other.6
                && self.7 == other.7
                && self.1 == other.1
                && self.2 == other.2
                && self.3 == other.3
                && self.4 == other.4
                && self.8 == other.8
    }
}

impl aver_rt::WalkEq for Proof__PSizeInduct {
    fn walk_eq<'v>(&'v self, other: &'v Self, walk: aver_rt::Walk<'_, 'v>) -> bool {
        self.0 == other.0
            && self.5 == other.5
            && self.6 == other.6
            && self.7 == other.7
            && self.1.walk_eq(&other.1, walk)
            && self.2.walk_eq(&other.2, walk)
            && self.3 == other.3
            && self.4 == other.4
            && self.8.walk_eq(&other.8, walk)
    }
}

impl aver_rt::thin::HandOver for Proof__PSizeInduct {
    fn hand_over(self, pending: aver_rt::thin::Pending<'_>) {
        aver_rt::thin::HandOver::hand_over(self.1, pending);
        aver_rt::thin::HandOver::hand_over(self.2, pending);
        aver_rt::thin::HandOver::hand_over(self.8, pending);
    }
}

#[derive(Clone, Debug, Eq, Hash)]
#[repr(C)]
pub struct Proof__PSubterm(
    pub crate::proof_kernel::aver_generated::kernel::term::Term,
    pub crate::proof_kernel::aver_generated::kernel::term::Term,
    pub aver_rt::AverList<AverStr>,
);

impl PartialEq for Proof__PSubterm {
    fn eq(&self, other: &Self) -> bool {
        std::ptr::eq(self, other) || self.0 == other.0 && self.1 == other.1 && self.2 == other.2
    }
}

impl aver_rt::WalkEq for Proof__PSubterm {
    fn walk_eq<'v>(&'v self, other: &'v Self, walk: aver_rt::Walk<'_, 'v>) -> bool {
        self.0.walk_eq(&other.0, walk) && self.1.walk_eq(&other.1, walk) && self.2 == other.2
    }
}

impl aver_rt::thin::HandOver for Proof__PSubterm {
    fn hand_over(self, pending: aver_rt::thin::Pending<'_>) {
        aver_rt::thin::HandOver::hand_over(self.0, pending);
        aver_rt::thin::HandOver::hand_over(self.1, pending);
    }
}

#[derive(Clone, Debug, Eq, Hash)]
#[repr(C)]
pub struct Proof__PRing(
    pub crate::proof_kernel::aver_generated::kernel::term::Term,
    pub crate::proof_kernel::aver_generated::kernel::term::Term,
);

impl PartialEq for Proof__PRing {
    fn eq(&self, other: &Self) -> bool {
        std::ptr::eq(self, other) || self.0 == other.0 && self.1 == other.1
    }
}

impl aver_rt::WalkEq for Proof__PRing {
    fn walk_eq<'v>(&'v self, other: &'v Self, walk: aver_rt::Walk<'_, 'v>) -> bool {
        self.0.walk_eq(&other.0, walk) && self.1.walk_eq(&other.1, walk)
    }
}

impl aver_rt::thin::HandOver for Proof__PRing {
    fn hand_over(self, pending: aver_rt::thin::Pending<'_>) {
        aver_rt::thin::HandOver::hand_over(self.0, pending);
        aver_rt::thin::HandOver::hand_over(self.1, pending);
    }
}

#[derive(Clone, Eq, Hash)]
#[repr(C)]
pub struct Proof__PLinear(
    pub bool,
    pub crate::proof_kernel::aver_generated::kernel::term::Term,
    pub aver_rt::AverList<AverStr>,
    pub aver_rt::AverIntList,
    pub aver_rt::AverList<Cut>,
);

impl PartialEq for Proof__PLinear {
    fn eq(&self, other: &Self) -> bool {
        std::ptr::eq(self, other)
            || self.0 == other.0
                && self.1 == other.1
                && self.2 == other.2
                && self.3 == other.3
                && self.4 == other.4
    }
}

impl aver_rt::WalkEq for Proof__PLinear {
    fn walk_eq<'v>(&'v self, other: &'v Self, walk: aver_rt::Walk<'_, 'v>) -> bool {
        self.0 == other.0
            && self.1.walk_eq(&other.1, walk)
            && self.2 == other.2
            && self.3 == other.3
            && self.4 == other.4
    }
}

impl aver_rt::thin::HandOver for Proof__PLinear {
    fn hand_over(self, pending: aver_rt::thin::Pending<'_>) {
        aver_rt::thin::HandOver::hand_over(self.1, pending);
    }
}

impl std::fmt::Debug for Proof__PLinear {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_tuple("Proof__PLinear")
            .field(&self.1)
            .field(&self.0)
            .field(&self.2)
            .field(&self.3)
            .field(&self.4)
            .finish()
    }
}

impl aver_rt::WalkEq for Proof {
    #[inline(always)]
    fn walk_eq<'v>(&'v self, other: &'v Self, walk: aver_rt::Walk<'_, 'v>) -> bool {
        Proof::ptr_eq(self, other) || self.aver_walk_eq_nodes(other, walk)
    }
}

impl Proof {
    #[inline(never)]
    fn aver_walk_eq_nodes<'v>(&'v self, other: &'v Self, walk: aver_rt::Walk<'_, 'v>) -> bool {
        use ::aver_rt::WalkEq as _;
        match Proof::view_pair(self, other) {
            Some(Proof__pair::PJoint(a0, b0)) => {
                walk.node(self, other, false, |walk| a0.walk_eq(b0, walk))
            }
            Some(Proof__pair::PMeasure(a0, b0)) => {
                walk.node(self, other, false, |walk| a0.walk_eq(b0, walk))
            }
            Some(Proof__pair::PRefl(a0, b0)) => {
                walk.node(self, other, false, |walk| a0.walk_eq(b0, walk))
            }
            Some(Proof__pair::PSymm(a0, b0)) => {
                walk.node(self, other, false, |walk| a0.walk_eq(b0, walk))
            }
            Some(Proof__pair::PTrans(a0, b0)) => {
                walk.node(self, other, false, |walk| a0.walk_eq(b0, walk))
            }
            Some(Proof__pair::PCongr(a0, b0)) => {
                walk.node(self, other, false, |walk| a0.walk_eq(b0, walk))
            }
            Some(Proof__pair::PUnfold(a0, b0)) => {
                a0.0 == b0.0 && walk.node(self, other, false, |walk| a0.walk_eq(b0, walk))
            }
            Some(Proof__pair::PConst(a0, b0)) => a0 == b0,
            Some(Proof__pair::PArm(a0, b0)) => {
                a0.0 == b0.0 && walk.node(self, other, false, |walk| a0.walk_eq(b0, walk))
            }
            Some(Proof__pair::PProj(a0, b0)) => {
                walk.node(self, other, false, |walk| a0.walk_eq(b0, walk))
            }
            Some(Proof__pair::PCell(a0, b0)) => {
                walk.node(self, other, false, |walk| a0.walk_eq(b0, walk))
            }
            Some(Proof__pair::PHyp(a0, b0)) => a0 == b0,
            Some(Proof__pair::PRule(a0, b0)) => {
                walk.node(self, other, false, |walk| a0.walk_eq(b0, walk))
            }
            Some(Proof__pair::PLaw(a0, b0)) => {
                walk.node(self, other, false, |walk| a0.walk_eq(b0, walk))
            }
            Some(Proof__pair::PCompute(a0, b0)) => {
                walk.node(self, other, false, |walk| a0.walk_eq(b0, walk))
            }
            Some(Proof__pair::PCases(a0, b0)) => {
                walk.node(self, other, false, |walk| a0.walk_eq(b0, walk))
            }
            Some(Proof__pair::PSplit(a0, b0)) => {
                walk.node(self, other, false, |walk| a0.walk_eq(b0, walk))
            }
            Some(Proof__pair::PHave(a0, b0)) => {
                walk.node(self, other, false, |walk| a0.walk_eq(b0, walk))
            }
            Some(Proof__pair::PEnum(a0, b0)) => {
                walk.node(self, other, false, |walk| a0.walk_eq(b0, walk))
            }
            Some(Proof__pair::PAbsurd(a0, b0)) => {
                walk.node(self, other, false, |walk| a0.walk_eq(b0, walk))
            }
            Some(Proof__pair::PInduct(a0, b0)) => {
                walk.node(self, other, false, |walk| a0.walk_eq(b0, walk))
            }
            Some(Proof__pair::PListInduct(a0, b0)) => {
                walk.node(self, other, false, |walk| a0.walk_eq(b0, walk))
            }
            Some(Proof__pair::PListCases(a0, b0)) => {
                walk.node(self, other, false, |walk| a0.walk_eq(b0, walk))
            }
            Some(Proof__pair::PLenInduct(a0, b0)) => {
                walk.node(self, other, false, |walk| a0.walk_eq(b0, walk))
            }
            Some(Proof__pair::PSizeInduct(a0, b0)) => {
                walk.node(self, other, false, |walk| a0.walk_eq(b0, walk))
            }
            Some(Proof__pair::PSubterm(a0, b0)) => {
                walk.node(self, other, false, |walk| a0.walk_eq(b0, walk))
            }
            Some(Proof__pair::PRing(a0, b0)) => {
                walk.node(self, other, false, |walk| a0.walk_eq(b0, walk))
            }
            Some(Proof__pair::PLinear(a0, b0)) => {
                a0.0 == b0.0 && walk.node(self, other, false, |walk| a0.walk_eq(b0, walk))
            }
            None => false,
        }
    }
}

impl PartialEq for Proof {
    #[inline]
    fn eq(&self, other: &Self) -> bool {
        aver_rt::walk_eq(self, other)
    }
}

impl Proof {
    fn aver_key_rank(&self) -> usize {
        match self.view() {
            Proof__view::PAbsurd(..) => 0,
            Proof__view::PArm(..) => 1,
            Proof__view::PCases(..) => 2,
            Proof__view::PCell(..) => 3,
            Proof__view::PCompute(..) => 4,
            Proof__view::PCongr(..) => 5,
            Proof__view::PConst(..) => 6,
            Proof__view::PEnum(..) => 7,
            Proof__view::PHave(..) => 8,
            Proof__view::PHyp(..) => 9,
            Proof__view::PInduct(..) => 10,
            Proof__view::PJoint(..) => 11,
            Proof__view::PLaw(..) => 12,
            Proof__view::PLenInduct(..) => 13,
            Proof__view::PLinear(..) => 14,
            Proof__view::PListCases(..) => 15,
            Proof__view::PListInduct(..) => 16,
            Proof__view::PMeasure(..) => 17,
            Proof__view::PProj(..) => 18,
            Proof__view::PRefl(..) => 19,
            Proof__view::PRing(..) => 20,
            Proof__view::PRule(..) => 21,
            Proof__view::PSizeInduct(..) => 22,
            Proof__view::PSplit(..) => 23,
            Proof__view::PSubterm(..) => 24,
            Proof__view::PSymm(..) => 25,
            Proof__view::PTrans(..) => 26,
            Proof__view::PUnfold(..) => 27,
        }
    }
}

impl PartialOrd for Proof {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for Proof {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        let rank = self.aver_key_rank().cmp(&other.aver_key_rank());
        if rank != std::cmp::Ordering::Equal {
            return rank;
        }
        match Proof::view_pair(self, other) {
            Some(Proof__pair::PAbsurd(a, b)) => std::cmp::Ordering::Equal
                .then_with(|| (&a.0).cmp((&b.0)))
                .then_with(|| (&a.1).cmp((&b.1)))
                .then_with(|| (&a.2).cmp((&b.2))),
            Some(Proof__pair::PArm(a, b)) => std::cmp::Ordering::Equal
                .then_with(|| (&a.0).cmp((&b.0)))
                .then_with(|| (&a.1).cmp((&b.1)))
                .then_with(|| (&a.2).cmp((&b.2)))
                .then_with(|| (&a.3).cmp((&b.3))),
            Some(Proof__pair::PCases(a, b)) => std::cmp::Ordering::Equal
                .then_with(|| (&a.0).cmp((&b.0)))
                .then_with(|| (&a.1).cmp((&b.1)))
                .then_with(|| (&a.2).cmp((&b.2)))
                .then_with(|| (&a.3).cmp((&b.3))),
            Some(Proof__pair::PCell(a, b)) => {
                std::cmp::Ordering::Equal.then_with(|| (&a.0).cmp((&b.0)))
            }
            Some(Proof__pair::PCompute(a, b)) => std::cmp::Ordering::Equal
                .then_with(|| (&a.0).cmp((&b.0)))
                .then_with(|| (&a.1).cmp((&b.1))),
            Some(Proof__pair::PCongr(a, b)) => std::cmp::Ordering::Equal
                .then_with(|| (&a.0).cmp((&b.0)))
                .then_with(|| (&a.1).cmp((&b.1))),
            Some(Proof__pair::PConst(a, b)) => {
                std::cmp::Ordering::Equal.then_with(|| (&a.0).cmp((&b.0)))
            }
            Some(Proof__pair::PEnum(a, b)) => std::cmp::Ordering::Equal
                .then_with(|| (&a.0).cmp((&b.0)))
                .then_with(|| (&a.1).cmp((&b.1)))
                .then_with(|| (&a.2).cmp((&b.2)))
                .then_with(|| (&a.3).cmp((&b.3))),
            Some(Proof__pair::PHave(a, b)) => std::cmp::Ordering::Equal
                .then_with(|| (&a.0).cmp((&b.0)))
                .then_with(|| (&a.1).cmp((&b.1)))
                .then_with(|| (&a.2).cmp((&b.2)))
                .then_with(|| (&a.3).cmp((&b.3))),
            Some(Proof__pair::PHyp(a, b)) => {
                std::cmp::Ordering::Equal.then_with(|| (&a.0).cmp((&b.0)))
            }
            Some(Proof__pair::PInduct(a, b)) => std::cmp::Ordering::Equal
                .then_with(|| (&a.0).cmp((&b.0)))
                .then_with(|| (&a.1).cmp((&b.1)))
                .then_with(|| (&a.2).cmp((&b.2)))
                .then_with(|| (&a.3).cmp((&b.3)))
                .then_with(|| (&a.4).cmp((&b.4)))
                .then_with(|| (&a.5).cmp((&b.5))),
            Some(Proof__pair::PJoint(a, b)) => std::cmp::Ordering::Equal
                .then_with(|| (&a.0).cmp((&b.0)))
                .then_with(|| (&a.1).cmp((&b.1)))
                .then_with(|| (&a.2).cmp((&b.2)))
                .then_with(|| (&a.3).cmp((&b.3))),
            Some(Proof__pair::PLaw(a, b)) => std::cmp::Ordering::Equal
                .then_with(|| (&a.0).cmp((&b.0)))
                .then_with(|| (&a.1).cmp((&b.1)))
                .then_with(|| (&a.2).cmp((&b.2))),
            Some(Proof__pair::PLenInduct(a, b)) => std::cmp::Ordering::Equal
                .then_with(|| (&a.0).cmp((&b.0)))
                .then_with(|| (&a.1).cmp((&b.1)))
                .then_with(|| (&a.2).cmp((&b.2)))
                .then_with(|| (&a.3).cmp((&b.3)))
                .then_with(|| (&a.4).cmp((&b.4)))
                .then_with(|| (&a.5).cmp((&b.5)))
                .then_with(|| (&a.6).cmp((&b.6)))
                .then_with(|| (&a.7).cmp((&b.7)))
                .then_with(|| (&a.8).cmp((&b.8))),
            Some(Proof__pair::PLinear(a, b)) => std::cmp::Ordering::Equal
                .then_with(|| (&a.1).cmp((&b.1)))
                .then_with(|| (&a.0).cmp((&b.0)))
                .then_with(|| (&a.2).cmp((&b.2)))
                .then_with(|| (&a.3).cmp((&b.3)))
                .then_with(|| (&a.4).cmp((&b.4))),
            Some(Proof__pair::PListCases(a, b)) => std::cmp::Ordering::Equal
                .then_with(|| (&a.0).cmp((&b.0)))
                .then_with(|| (&a.1).cmp((&b.1)))
                .then_with(|| (&a.2).cmp((&b.2)))
                .then_with(|| (&a.3).cmp((&b.3)))
                .then_with(|| (&a.4).cmp((&b.4)))
                .then_with(|| (&a.5).cmp((&b.5)))
                .then_with(|| (&a.6).cmp((&b.6))),
            Some(Proof__pair::PListInduct(a, b)) => std::cmp::Ordering::Equal
                .then_with(|| (&a.0).cmp((&b.0)))
                .then_with(|| (&a.1).cmp((&b.1)))
                .then_with(|| (&a.2).cmp((&b.2)))
                .then_with(|| (&a.3).cmp((&b.3)))
                .then_with(|| (&a.4).cmp((&b.4)))
                .then_with(|| (&a.5).cmp((&b.5)))
                .then_with(|| (&a.6).cmp((&b.6)))
                .then_with(|| (&a.7).cmp((&b.7)))
                .then_with(|| (&a.8).cmp((&b.8)))
                .then_with(|| (&a.9).cmp((&b.9))),
            Some(Proof__pair::PMeasure(a, b)) => {
                std::cmp::Ordering::Equal.then_with(|| (&a.0).cmp((&b.0)))
            }
            Some(Proof__pair::PProj(a, b)) => {
                std::cmp::Ordering::Equal.then_with(|| (&a.0).cmp((&b.0)))
            }
            Some(Proof__pair::PRefl(a, b)) => {
                std::cmp::Ordering::Equal.then_with(|| (&a.0).cmp((&b.0)))
            }
            Some(Proof__pair::PRing(a, b)) => std::cmp::Ordering::Equal
                .then_with(|| (&a.0).cmp((&b.0)))
                .then_with(|| (&a.1).cmp((&b.1))),
            Some(Proof__pair::PRule(a, b)) => std::cmp::Ordering::Equal
                .then_with(|| (&a.0).cmp((&b.0)))
                .then_with(|| (&a.1).cmp((&b.1)))
                .then_with(|| (&a.2).cmp((&b.2))),
            Some(Proof__pair::PSizeInduct(a, b)) => std::cmp::Ordering::Equal
                .then_with(|| (&a.0).cmp((&b.0)))
                .then_with(|| (&a.1).cmp((&b.1)))
                .then_with(|| (&a.2).cmp((&b.2)))
                .then_with(|| (&a.3).cmp((&b.3)))
                .then_with(|| (&a.4).cmp((&b.4)))
                .then_with(|| (&a.5).cmp((&b.5)))
                .then_with(|| (&a.6).cmp((&b.6)))
                .then_with(|| (&a.7).cmp((&b.7)))
                .then_with(|| (&a.8).cmp((&b.8))),
            Some(Proof__pair::PSplit(a, b)) => std::cmp::Ordering::Equal
                .then_with(|| (&a.0).cmp((&b.0)))
                .then_with(|| (&a.1).cmp((&b.1)))
                .then_with(|| (&a.2).cmp((&b.2)))
                .then_with(|| (&a.3).cmp((&b.3))),
            Some(Proof__pair::PSubterm(a, b)) => std::cmp::Ordering::Equal
                .then_with(|| (&a.0).cmp((&b.0)))
                .then_with(|| (&a.1).cmp((&b.1)))
                .then_with(|| (&a.2).cmp((&b.2))),
            Some(Proof__pair::PSymm(a, b)) => {
                std::cmp::Ordering::Equal.then_with(|| (&a.0).cmp((&b.0)))
            }
            Some(Proof__pair::PTrans(a, b)) => std::cmp::Ordering::Equal
                .then_with(|| (&a.0).cmp((&b.0)))
                .then_with(|| (&a.1).cmp((&b.1))),
            Some(Proof__pair::PUnfold(a, b)) => std::cmp::Ordering::Equal
                .then_with(|| (&a.1).cmp((&b.1)))
                .then_with(|| (&a.0).cmp((&b.0)))
                .then_with(|| (&a.2).cmp((&b.2)))
                .then_with(|| (&a.3).cmp((&b.3)))
                .then_with(|| (&a.4).cmp((&b.4))),
            _ => std::cmp::Ordering::Equal,
        }
    }
}

impl aver_rt::AverDisplay for Proof {
    fn aver_display(&self) -> String {
        match self.view() {
            Proof__view::PJoint(f) => format!(
                "PJoint({})",
                vec![
                    (&f.0).aver_display_inner(),
                    (&f.1).aver_display_inner(),
                    (&f.2).aver_display_inner(),
                    (&f.3).aver_display_inner()
                ]
                .join(", ")
            ),
            Proof__view::PMeasure(f) => format!("PMeasure({})", (&f.0).aver_display_inner()),
            Proof__view::PRefl(f) => format!("PRefl({})", (&f.0).aver_display_inner()),
            Proof__view::PSymm(f) => format!("PSymm({})", (&f.0).aver_display_inner()),
            Proof__view::PTrans(f) => format!(
                "PTrans({})",
                vec![(&f.0).aver_display_inner(), (&f.1).aver_display_inner()].join(", ")
            ),
            Proof__view::PCongr(f) => format!(
                "PCongr({})",
                vec![(&f.0).aver_display_inner(), (&f.1).aver_display_inner()].join(", ")
            ),
            Proof__view::PUnfold(f) => format!(
                "PUnfold({})",
                vec![
                    (&f.1).aver_display_inner(),
                    (&f.0).aver_display_inner(),
                    (&f.2).aver_display_inner(),
                    (&f.3).aver_display_inner(),
                    (&f.4).aver_display_inner()
                ]
                .join(", ")
            ),
            Proof__view::PConst(f) => format!("PConst({})", (&f.0).aver_display_inner()),
            Proof__view::PArm(f) => format!(
                "PArm({})",
                vec![
                    (&f.0).aver_display_inner(),
                    (&f.1).aver_display_inner(),
                    (&f.2).aver_display_inner(),
                    (&f.3).aver_display_inner()
                ]
                .join(", ")
            ),
            Proof__view::PProj(f) => format!("PProj({})", (&f.0).aver_display_inner()),
            Proof__view::PCell(f) => format!("PCell({})", (&f.0).aver_display_inner()),
            Proof__view::PHyp(f) => format!("PHyp({})", (&f.0).aver_display_inner()),
            Proof__view::PRule(f) => format!(
                "PRule({})",
                vec![
                    (&f.0).aver_display_inner(),
                    (&f.1).aver_display_inner(),
                    (&f.2).aver_display_inner()
                ]
                .join(", ")
            ),
            Proof__view::PLaw(f) => format!(
                "PLaw({})",
                vec![
                    (&f.0).aver_display_inner(),
                    (&f.1).aver_display_inner(),
                    (&f.2).aver_display_inner()
                ]
                .join(", ")
            ),
            Proof__view::PCompute(f) => format!(
                "PCompute({})",
                vec![(&f.0).aver_display_inner(), (&f.1).aver_display_inner()].join(", ")
            ),
            Proof__view::PCases(f) => format!(
                "PCases({})",
                vec![
                    (&f.0).aver_display_inner(),
                    (&f.1).aver_display_inner(),
                    (&f.2).aver_display_inner(),
                    (&f.3).aver_display_inner()
                ]
                .join(", ")
            ),
            Proof__view::PSplit(f) => format!(
                "PSplit({})",
                vec![
                    (&f.0).aver_display_inner(),
                    (&f.1).aver_display_inner(),
                    (&f.2).aver_display_inner(),
                    (&f.3).aver_display_inner()
                ]
                .join(", ")
            ),
            Proof__view::PHave(f) => format!(
                "PHave({})",
                vec![
                    (&f.0).aver_display_inner(),
                    (&f.1).aver_display_inner(),
                    (&f.2).aver_display_inner(),
                    (&f.3).aver_display_inner()
                ]
                .join(", ")
            ),
            Proof__view::PEnum(f) => format!(
                "PEnum({})",
                vec![
                    (&f.0).aver_display_inner(),
                    (&f.1).aver_display_inner(),
                    (&f.2).aver_display_inner(),
                    (&f.3).aver_display_inner()
                ]
                .join(", ")
            ),
            Proof__view::PAbsurd(f) => format!(
                "PAbsurd({})",
                vec![
                    (&f.0).aver_display_inner(),
                    (&f.1).aver_display_inner(),
                    (&f.2).aver_display_inner()
                ]
                .join(", ")
            ),
            Proof__view::PInduct(f) => format!(
                "PInduct({})",
                vec![
                    (&f.0).aver_display_inner(),
                    (&f.1).aver_display_inner(),
                    (&f.2).aver_display_inner(),
                    (&f.3).aver_display_inner(),
                    (&f.4).aver_display_inner(),
                    (&f.5).aver_display_inner()
                ]
                .join(", ")
            ),
            Proof__view::PListInduct(f) => format!(
                "PListInduct({})",
                vec![
                    (&f.0).aver_display_inner(),
                    (&f.1).aver_display_inner(),
                    (&f.2).aver_display_inner(),
                    (&f.3).aver_display_inner(),
                    (&f.4).aver_display_inner(),
                    (&f.5).aver_display_inner(),
                    (&f.6).aver_display_inner(),
                    (&f.7).aver_display_inner(),
                    (&f.8).aver_display_inner(),
                    (&f.9).aver_display_inner()
                ]
                .join(", ")
            ),
            Proof__view::PListCases(f) => format!(
                "PListCases({})",
                vec![
                    (&f.0).aver_display_inner(),
                    (&f.1).aver_display_inner(),
                    (&f.2).aver_display_inner(),
                    (&f.3).aver_display_inner(),
                    (&f.4).aver_display_inner(),
                    (&f.5).aver_display_inner(),
                    (&f.6).aver_display_inner()
                ]
                .join(", ")
            ),
            Proof__view::PLenInduct(f) => format!(
                "PLenInduct({})",
                vec![
                    (&f.0).aver_display_inner(),
                    (&f.1).aver_display_inner(),
                    (&f.2).aver_display_inner(),
                    (&f.3).aver_display_inner(),
                    (&f.4).aver_display_inner(),
                    (&f.5).aver_display_inner(),
                    (&f.6).aver_display_inner(),
                    (&f.7).aver_display_inner(),
                    (&f.8).aver_display_inner()
                ]
                .join(", ")
            ),
            Proof__view::PSizeInduct(f) => format!(
                "PSizeInduct({})",
                vec![
                    (&f.0).aver_display_inner(),
                    (&f.1).aver_display_inner(),
                    (&f.2).aver_display_inner(),
                    (&f.3).aver_display_inner(),
                    (&f.4).aver_display_inner(),
                    (&f.5).aver_display_inner(),
                    (&f.6).aver_display_inner(),
                    (&f.7).aver_display_inner(),
                    (&f.8).aver_display_inner()
                ]
                .join(", ")
            ),
            Proof__view::PSubterm(f) => format!(
                "PSubterm({})",
                vec![
                    (&f.0).aver_display_inner(),
                    (&f.1).aver_display_inner(),
                    (&f.2).aver_display_inner()
                ]
                .join(", ")
            ),
            Proof__view::PRing(f) => format!(
                "PRing({})",
                vec![(&f.0).aver_display_inner(), (&f.1).aver_display_inner()].join(", ")
            ),
            Proof__view::PLinear(f) => format!(
                "PLinear({})",
                vec![
                    (&f.1).aver_display_inner(),
                    (&f.0).aver_display_inner(),
                    (&f.2).aver_display_inner(),
                    (&f.3).aver_display_inner(),
                    (&f.4).aver_display_inner()
                ]
                .join(", ")
            ),
        }
    }
    fn aver_display_inner(&self) -> String {
        self.aver_display()
    }
}

#[derive(Clone, Debug, Eq)]
pub struct MeasureClaim {
    pub law: Law,
    pub entries: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term>,
    pub proof: Proof,
}

impl MeasureClaim {
    fn aver_fast_eq(&self, other: &Self) -> bool {
        self.law == other.law
            && aver_rt::shared_items::fast_list(&self.entries, &other.entries, |x, y| (*x) == (*y))
            && self.proof == other.proof
    }
}

impl PartialEq for MeasureClaim {
    #[inline]
    fn eq(&self, other: &Self) -> bool {
        aver_rt::shared_items::top(self, other, Self::aver_fast_eq)
    }
}

impl aver_rt::WalkEq for MeasureClaim {
    fn walk_eq<'v>(&'v self, other: &'v Self, walk: aver_rt::Walk<'_, 'v>) -> bool {
        self.law == other.law
            && aver_rt::shared_items::eq_list(&self.entries, &other.entries, walk, |x, y, walk| {
                (*x).walk_eq(&(*y), walk)
            })
            && self.proof.walk_eq(&other.proof, walk)
    }
}

impl std::hash::Hash for MeasureClaim {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        aver_rt::shared_hash::hash(self, state)
    }
}

impl aver_rt::WalkHash for MeasureClaim {
    fn stream<H: std::hash::Hasher>(&self, state: &mut H, left: u32) -> u32 {
        if left == 0 {
            return 0;
        }
        let left = left - 1;
        std::hash::Hash::hash(&self.law, state);
        let left = aver_rt::shared_items::stream_items(
            self.entries.iter(),
            state,
            left,
            |x, state, left| aver_rt::WalkHash::stream(&(*x), state, left),
        );
        let left = aver_rt::WalkHash::stream(&self.proof, state, left);
        left
    }

    fn walk_hash(&self, walk: aver_rt::HashWalk<'_>) -> u64 {
        let h = &mut aver_rt::shared_hash::node_hasher();
        std::hash::Hash::hash(&self.law, h);
        std::hash::Hasher::write_u64(
            h,
            aver_rt::shared_items::parts_list(&self.entries, walk, |x, walk| {
                aver_rt::WalkHash::walk_hash(&(*x), walk)
            }),
        );
        std::hash::Hasher::write_u64(h, aver_rt::WalkHash::walk_hash(&self.proof, walk));
        std::hash::Hasher::finish(h)
    }
}

impl PartialOrd for MeasureClaim {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for MeasureClaim {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        std::cmp::Ordering::Equal
            .then_with(|| self.entries.cmp(&other.entries))
            .then_with(|| self.law.cmp(&other.law))
            .then_with(|| self.proof.cmp(&other.proof))
    }
}

impl aver_rt::AverDisplay for MeasureClaim {
    fn aver_display(&self) -> String {
        format!(
            "MeasureClaim({})",
            vec![
                format!("law: {}", self.law.aver_display_inner()),
                format!("entries: {}", self.entries.aver_display_inner()),
                format!("proof: {}", self.proof.aver_display_inner())
            ]
            .join(", ")
        )
    }
    fn aver_display_inner(&self) -> String {
        self.aver_display()
    }
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct Cut {
    pub divisor: aver_rt::AverInt,
    pub weights: aver_rt::AverIntList,
}

impl PartialOrd for Cut {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for Cut {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        std::cmp::Ordering::Equal
            .then_with(|| self.divisor.cmp(&other.divisor))
            .then_with(|| self.weights.cmp(&other.weights))
    }
}

impl aver_rt::AverDisplay for Cut {
    fn aver_display(&self) -> String {
        format!(
            "Cut({})",
            vec![
                format!("divisor: {}", self.divisor.aver_display_inner()),
                format!("weights: {}", self.weights.aver_display_inner())
            ]
            .join(", ")
        )
    }
    fn aver_display_inner(&self) -> String {
        self.aver_display()
    }
}

#[derive(Clone, Debug, Eq)]
pub struct Case {
    pub binders: aver_rt::AverList<AverStr>,
    pub ihs: aver_rt::AverList<AverStr>,
    pub carry: aver_rt::AverList<aver_rt::AverList<Proof>>,
    pub more: aver_rt::AverList<More>,
    pub proof: Proof,
}

impl Case {
    fn aver_fast_eq(&self, other: &Self) -> bool {
        self.binders == other.binders
            && self.ihs == other.ihs
            && aver_rt::shared_items::fast_list(&self.carry, &other.carry, |x, y| {
                aver_rt::shared_items::fast_list(&(*x), &(*y), |x, y| (*x) == (*y))
            })
            && aver_rt::shared_items::fast_list(&self.more, &other.more, |x, y| {
                (*x).aver_fast_eq(&(*y))
            })
            && self.proof == other.proof
    }
}

impl PartialEq for Case {
    #[inline]
    fn eq(&self, other: &Self) -> bool {
        aver_rt::shared_items::top(self, other, Self::aver_fast_eq)
    }
}

impl aver_rt::WalkEq for Case {
    fn walk_eq<'v>(&'v self, other: &'v Self, walk: aver_rt::Walk<'_, 'v>) -> bool {
        self.binders == other.binders
            && self.ihs == other.ihs
            && aver_rt::shared_items::eq_list(&self.carry, &other.carry, walk, |x, y, walk| {
                aver_rt::shared_items::eq_list(&(*x), &(*y), walk, |x, y, walk| {
                    (*x).walk_eq(&(*y), walk)
                })
            })
            && aver_rt::shared_items::eq_list(&self.more, &other.more, walk, |x, y, walk| {
                (*x).walk_eq(&(*y), walk)
            })
            && self.proof.walk_eq(&other.proof, walk)
    }
}

impl std::hash::Hash for Case {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        aver_rt::shared_hash::hash(self, state)
    }
}

impl aver_rt::WalkHash for Case {
    fn stream<H: std::hash::Hasher>(&self, state: &mut H, left: u32) -> u32 {
        if left == 0 {
            return 0;
        }
        let left = left - 1;
        std::hash::Hash::hash(&self.binders, state);
        std::hash::Hash::hash(&self.ihs, state);
        let left = aver_rt::shared_items::stream_items(
            self.carry.iter(),
            state,
            left,
            |x, state, left| {
                aver_rt::shared_items::stream_items((*x).iter(), state, left, |x, state, left| {
                    aver_rt::WalkHash::stream(&(*x), state, left)
                })
            },
        );
        let left =
            aver_rt::shared_items::stream_items(self.more.iter(), state, left, |x, state, left| {
                aver_rt::WalkHash::stream(&(*x), state, left)
            });
        let left = aver_rt::WalkHash::stream(&self.proof, state, left);
        left
    }

    fn walk_hash(&self, walk: aver_rt::HashWalk<'_>) -> u64 {
        let h = &mut aver_rt::shared_hash::node_hasher();
        std::hash::Hash::hash(&self.binders, h);
        std::hash::Hash::hash(&self.ihs, h);
        std::hash::Hasher::write_u64(
            h,
            aver_rt::shared_items::parts_list(&self.carry, walk, |x, walk| {
                aver_rt::shared_items::parts_list(&(*x), walk, |x, walk| {
                    aver_rt::WalkHash::walk_hash(&(*x), walk)
                })
            }),
        );
        std::hash::Hasher::write_u64(
            h,
            aver_rt::shared_items::parts_list(&self.more, walk, |x, walk| {
                aver_rt::WalkHash::walk_hash(&(*x), walk)
            }),
        );
        std::hash::Hasher::write_u64(h, aver_rt::WalkHash::walk_hash(&self.proof, walk));
        std::hash::Hasher::finish(h)
    }
}

impl PartialOrd for Case {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for Case {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        std::cmp::Ordering::Equal
            .then_with(|| self.binders.cmp(&other.binders))
            .then_with(|| self.carry.cmp(&other.carry))
            .then_with(|| self.ihs.cmp(&other.ihs))
            .then_with(|| self.more.cmp(&other.more))
            .then_with(|| self.proof.cmp(&other.proof))
    }
}

impl aver_rt::AverDisplay for Case {
    fn aver_display(&self) -> String {
        format!(
            "Case({})",
            vec![
                format!("binders: {}", self.binders.aver_display_inner()),
                format!("ihs: {}", self.ihs.aver_display_inner()),
                format!("carry: {}", self.carry.aver_display_inner()),
                format!("more: {}", self.more.aver_display_inner()),
                format!("proof: {}", self.proof.aver_display_inner())
            ]
            .join(", ")
        )
    }
    fn aver_display_inner(&self) -> String {
        self.aver_display()
    }
}

#[derive(Clone, Debug, Eq)]
pub struct SplitCase {
    pub ctor: AverStr,
    pub binders: aver_rt::AverList<AverStr>,
    pub proof: Proof,
}

impl SplitCase {
    fn aver_fast_eq(&self, other: &Self) -> bool {
        self.ctor == other.ctor && self.binders == other.binders && self.proof == other.proof
    }
}

impl PartialEq for SplitCase {
    #[inline]
    fn eq(&self, other: &Self) -> bool {
        aver_rt::shared_items::top(self, other, Self::aver_fast_eq)
    }
}

impl aver_rt::WalkEq for SplitCase {
    fn walk_eq<'v>(&'v self, other: &'v Self, walk: aver_rt::Walk<'_, 'v>) -> bool {
        self.ctor == other.ctor
            && self.binders == other.binders
            && self.proof.walk_eq(&other.proof, walk)
    }
}

impl std::hash::Hash for SplitCase {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        aver_rt::shared_hash::hash(self, state)
    }
}

impl aver_rt::WalkHash for SplitCase {
    fn stream<H: std::hash::Hasher>(&self, state: &mut H, left: u32) -> u32 {
        std::hash::Hash::hash(&self.ctor, state);
        std::hash::Hash::hash(&self.binders, state);
        let left = aver_rt::WalkHash::stream(&self.proof, state, left);
        left
    }

    fn walk_hash(&self, walk: aver_rt::HashWalk<'_>) -> u64 {
        let h = &mut aver_rt::shared_hash::node_hasher();
        std::hash::Hash::hash(&self.ctor, h);
        std::hash::Hash::hash(&self.binders, h);
        std::hash::Hasher::write_u64(h, aver_rt::WalkHash::walk_hash(&self.proof, walk));
        std::hash::Hasher::finish(h)
    }
}

impl PartialOrd for SplitCase {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for SplitCase {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        std::cmp::Ordering::Equal
            .then_with(|| self.binders.cmp(&other.binders))
            .then_with(|| self.ctor.cmp(&other.ctor))
            .then_with(|| self.proof.cmp(&other.proof))
    }
}

impl aver_rt::AverDisplay for SplitCase {
    fn aver_display(&self) -> String {
        format!(
            "SplitCase({})",
            vec![
                format!("ctor: {}", self.ctor.aver_display_inner()),
                format!("binders: {}", self.binders.aver_display_inner()),
                format!("proof: {}", self.proof.aver_display_inner())
            ]
            .join(", ")
        )
    }
    fn aver_display_inner(&self) -> String {
        self.aver_display()
    }
}

#[derive(Clone, Debug, Eq)]
pub struct More {
    pub call: aver_rt::AverInt,
    pub ih: IhAt,
}

impl More {
    fn aver_fast_eq(&self, other: &Self) -> bool {
        self.call == other.call && self.ih.aver_fast_eq(&other.ih)
    }
}

impl PartialEq for More {
    #[inline]
    fn eq(&self, other: &Self) -> bool {
        aver_rt::shared_items::top(self, other, Self::aver_fast_eq)
    }
}

impl aver_rt::WalkEq for More {
    fn walk_eq<'v>(&'v self, other: &'v Self, walk: aver_rt::Walk<'_, 'v>) -> bool {
        self.call == other.call && self.ih.walk_eq(&other.ih, walk)
    }
}

impl std::hash::Hash for More {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        aver_rt::shared_hash::hash(self, state)
    }
}

impl aver_rt::WalkHash for More {
    fn stream<H: std::hash::Hasher>(&self, state: &mut H, left: u32) -> u32 {
        std::hash::Hash::hash(&self.call, state);
        let left = aver_rt::WalkHash::stream(&self.ih, state, left);
        left
    }

    fn walk_hash(&self, walk: aver_rt::HashWalk<'_>) -> u64 {
        let h = &mut aver_rt::shared_hash::node_hasher();
        std::hash::Hash::hash(&self.call, h);
        std::hash::Hasher::write_u64(h, aver_rt::WalkHash::walk_hash(&self.ih, walk));
        std::hash::Hasher::finish(h)
    }
}

impl PartialOrd for More {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for More {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        std::cmp::Ordering::Equal
            .then_with(|| self.call.cmp(&other.call))
            .then_with(|| self.ih.cmp(&other.ih))
    }
}

impl aver_rt::AverDisplay for More {
    fn aver_display(&self) -> String {
        format!(
            "More({})",
            vec![
                format!("call: {}", self.call.aver_display_inner()),
                format!("ih: {}", self.ih.aver_display_inner())
            ]
            .join(", ")
        )
    }
    fn aver_display_inner(&self) -> String {
        self.aver_display()
    }
}

#[derive(Clone, Debug, Eq)]
pub struct IhAt {
    pub name: AverStr,
    pub at: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term>,
    pub carry: aver_rt::AverList<Proof>,
}

impl IhAt {
    fn aver_fast_eq(&self, other: &Self) -> bool {
        self.name == other.name
            && aver_rt::shared_items::fast_list(&self.at, &other.at, |x, y| (*x) == (*y))
            && aver_rt::shared_items::fast_list(&self.carry, &other.carry, |x, y| (*x) == (*y))
    }
}

impl PartialEq for IhAt {
    #[inline]
    fn eq(&self, other: &Self) -> bool {
        aver_rt::shared_items::top(self, other, Self::aver_fast_eq)
    }
}

impl aver_rt::WalkEq for IhAt {
    fn walk_eq<'v>(&'v self, other: &'v Self, walk: aver_rt::Walk<'_, 'v>) -> bool {
        self.name == other.name
            && aver_rt::shared_items::eq_list(&self.at, &other.at, walk, |x, y, walk| {
                (*x).walk_eq(&(*y), walk)
            })
            && aver_rt::shared_items::eq_list(&self.carry, &other.carry, walk, |x, y, walk| {
                (*x).walk_eq(&(*y), walk)
            })
    }
}

impl std::hash::Hash for IhAt {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        aver_rt::shared_hash::hash(self, state)
    }
}

impl aver_rt::WalkHash for IhAt {
    fn stream<H: std::hash::Hasher>(&self, state: &mut H, left: u32) -> u32 {
        if left == 0 {
            return 0;
        }
        let left = left - 1;
        std::hash::Hash::hash(&self.name, state);
        let left =
            aver_rt::shared_items::stream_items(self.at.iter(), state, left, |x, state, left| {
                aver_rt::WalkHash::stream(&(*x), state, left)
            });
        let left = aver_rt::shared_items::stream_items(
            self.carry.iter(),
            state,
            left,
            |x, state, left| aver_rt::WalkHash::stream(&(*x), state, left),
        );
        left
    }

    fn walk_hash(&self, walk: aver_rt::HashWalk<'_>) -> u64 {
        let h = &mut aver_rt::shared_hash::node_hasher();
        std::hash::Hash::hash(&self.name, h);
        std::hash::Hasher::write_u64(
            h,
            aver_rt::shared_items::parts_list(&self.at, walk, |x, walk| {
                aver_rt::WalkHash::walk_hash(&(*x), walk)
            }),
        );
        std::hash::Hasher::write_u64(
            h,
            aver_rt::shared_items::parts_list(&self.carry, walk, |x, walk| {
                aver_rt::WalkHash::walk_hash(&(*x), walk)
            }),
        );
        std::hash::Hasher::finish(h)
    }
}

impl PartialOrd for IhAt {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for IhAt {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        std::cmp::Ordering::Equal
            .then_with(|| self.at.cmp(&other.at))
            .then_with(|| self.carry.cmp(&other.carry))
            .then_with(|| self.name.cmp(&other.name))
    }
}

impl aver_rt::AverDisplay for IhAt {
    fn aver_display(&self) -> String {
        format!(
            "IhAt({})",
            vec![
                format!("name: {}", self.name.aver_display_inner()),
                format!("at: {}", self.at.aver_display_inner()),
                format!("carry: {}", self.carry.aver_display_inner())
            ]
            .join(", ")
        )
    }
    fn aver_display_inner(&self) -> String {
        self.aver_display()
    }
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct Def {
    pub name: AverStr,
    pub params: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::TypedVar>,
    pub ret: crate::proof_kernel::aver_generated::kernel::term::Ty,
    pub lets: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Binding>,
    pub body: crate::proof_kernel::aver_generated::kernel::term::Term,
}

impl PartialOrd for Def {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for Def {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        std::cmp::Ordering::Equal
            .then_with(|| self.body.cmp(&other.body))
            .then_with(|| self.lets.cmp(&other.lets))
            .then_with(|| self.name.cmp(&other.name))
            .then_with(|| self.params.cmp(&other.params))
            .then_with(|| self.ret.cmp(&other.ret))
    }
}

impl aver_rt::AverDisplay for Def {
    fn aver_display(&self) -> String {
        format!(
            "Def({})",
            vec![
                format!("name: {}", self.name.aver_display_inner()),
                format!("params: {}", self.params.aver_display_inner()),
                format!("ret: {}", self.ret.aver_display_inner()),
                format!("lets: {}", self.lets.aver_display_inner()),
                format!("body: {}", self.body.aver_display_inner())
            ]
            .join(", ")
        )
    }
    fn aver_display_inner(&self) -> String {
        self.aver_display()
    }
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct Const {
    pub name: AverStr,
    pub ty: crate::proof_kernel::aver_generated::kernel::term::Ty,
    pub value: crate::proof_kernel::aver_generated::kernel::term::Term,
}

impl PartialOrd for Const {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for Const {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        std::cmp::Ordering::Equal
            .then_with(|| self.name.cmp(&other.name))
            .then_with(|| self.ty.cmp(&other.ty))
            .then_with(|| self.value.cmp(&other.value))
    }
}

impl aver_rt::AverDisplay for Const {
    fn aver_display(&self) -> String {
        format!(
            "Const({})",
            vec![
                format!("name: {}", self.name.aver_display_inner()),
                format!("ty: {}", self.ty.aver_display_inner()),
                format!("value: {}", self.value.aver_display_inner())
            ]
            .join(", ")
        )
    }
    fn aver_display_inner(&self) -> String {
        self.aver_display()
    }
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct Variant {
    pub name: AverStr,
    pub fields: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Ty>,
}

impl PartialOrd for Variant {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for Variant {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        std::cmp::Ordering::Equal
            .then_with(|| self.fields.cmp(&other.fields))
            .then_with(|| self.name.cmp(&other.name))
    }
}

impl aver_rt::AverDisplay for Variant {
    fn aver_display(&self) -> String {
        format!(
            "Variant({})",
            vec![
                format!("name: {}", self.name.aver_display_inner()),
                format!("fields: {}", self.fields.aver_display_inner())
            ]
            .join(", ")
        )
    }
    fn aver_display_inner(&self) -> String {
        self.aver_display()
    }
}

#[derive(Clone, Debug, Eq, Hash)]
pub struct Sum {
    pub name: AverStr,
    pub eq: bool,
    pub variants: aver_rt::AverList<Variant>,
}

impl PartialEq for Sum {
    fn eq(&self, other: &Self) -> bool {
        self.eq == other.eq && self.name == other.name && self.variants == other.variants
    }
}

impl PartialOrd for Sum {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for Sum {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        std::cmp::Ordering::Equal
            .then_with(|| self.eq.cmp(&other.eq))
            .then_with(|| self.name.cmp(&other.name))
            .then_with(|| self.variants.cmp(&other.variants))
    }
}

impl aver_rt::AverDisplay for Sum {
    fn aver_display(&self) -> String {
        format!(
            "Sum({})",
            vec![
                format!("name: {}", self.name.aver_display_inner()),
                format!("eq: {}", self.eq.aver_display_inner()),
                format!("variants: {}", self.variants.aver_display_inner())
            ]
            .join(", ")
        )
    }
    fn aver_display_inner(&self) -> String {
        self.aver_display()
    }
}

#[derive(Clone, Debug, Eq, Hash)]
pub struct Rec {
    pub name: AverStr,
    pub eq: bool,
    pub fields: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::TypedVar>,
}

impl PartialEq for Rec {
    fn eq(&self, other: &Self) -> bool {
        self.eq == other.eq && self.name == other.name && self.fields == other.fields
    }
}

impl PartialOrd for Rec {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for Rec {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        std::cmp::Ordering::Equal
            .then_with(|| self.eq.cmp(&other.eq))
            .then_with(|| self.fields.cmp(&other.fields))
            .then_with(|| self.name.cmp(&other.name))
    }
}

impl aver_rt::AverDisplay for Rec {
    fn aver_display(&self) -> String {
        format!(
            "Rec({})",
            vec![
                format!("name: {}", self.name.aver_display_inner()),
                format!("eq: {}", self.eq.aver_display_inner()),
                format!("fields: {}", self.fields.aver_display_inner())
            ]
            .join(", ")
        )
    }
    fn aver_display_inner(&self) -> String {
        self.aver_display()
    }
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct FnSig {
    pub name: AverStr,
    pub params: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Ty>,
    pub ret: crate::proof_kernel::aver_generated::kernel::term::Ty,
    pub r#loop: aver_rt::AverList<AverStr>,
}

impl PartialOrd for FnSig {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for FnSig {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        std::cmp::Ordering::Equal
            .then_with(|| self.r#loop.cmp(&other.r#loop))
            .then_with(|| self.name.cmp(&other.name))
            .then_with(|| self.params.cmp(&other.params))
            .then_with(|| self.ret.cmp(&other.ret))
    }
}

impl aver_rt::AverDisplay for FnSig {
    fn aver_display(&self) -> String {
        format!(
            "FnSig({})",
            vec![
                format!("name: {}", self.name.aver_display_inner()),
                format!("params: {}", self.params.aver_display_inner()),
                format!("ret: {}", self.ret.aver_display_inner()),
                format!("loop: {}", self.r#loop.aver_display_inner())
            ]
            .join(", ")
        )
    }
    fn aver_display_inner(&self) -> String {
        self.aver_display()
    }
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct Law {
    pub key: AverStr,
    pub givens: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::TypedVar>,
    pub premise: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term>,
    pub lhs: crate::proof_kernel::aver_generated::kernel::term::Term,
    pub rhs: crate::proof_kernel::aver_generated::kernel::term::Term,
}

impl PartialOrd for Law {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for Law {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        std::cmp::Ordering::Equal
            .then_with(|| self.givens.cmp(&other.givens))
            .then_with(|| self.key.cmp(&other.key))
            .then_with(|| self.lhs.cmp(&other.lhs))
            .then_with(|| self.premise.cmp(&other.premise))
            .then_with(|| self.rhs.cmp(&other.rhs))
    }
}

impl aver_rt::AverDisplay for Law {
    fn aver_display(&self) -> String {
        format!(
            "Law({})",
            vec![
                format!("key: {}", self.key.aver_display_inner()),
                format!("givens: {}", self.givens.aver_display_inner()),
                format!("premise: {}", self.premise.aver_display_inner()),
                format!("lhs: {}", self.lhs.aver_display_inner()),
                format!("rhs: {}", self.rhs.aver_display_inner())
            ]
            .join(", ")
        )
    }
    fn aver_display_inner(&self) -> String {
        self.aver_display()
    }
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct Ending {
    pub f: AverStr,
    pub law: Law,
}

impl PartialOrd for Ending {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for Ending {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        std::cmp::Ordering::Equal
            .then_with(|| self.f.cmp(&other.f))
            .then_with(|| self.law.cmp(&other.law))
    }
}

impl aver_rt::AverDisplay for Ending {
    fn aver_display(&self) -> String {
        format!(
            "Ending({})",
            vec![
                format!("f: {}", self.f.aver_display_inner()),
                format!("law: {}", self.law.aver_display_inner())
            ]
            .join(", ")
        )
    }
    fn aver_display_inner(&self) -> String {
        self.aver_display()
    }
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct Shrink {
    pub f: AverStr,
    pub params: aver_rt::AverList<AverStr>,
    pub guard: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term>,
    pub entries: aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::Term>,
}

impl PartialOrd for Shrink {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for Shrink {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        std::cmp::Ordering::Equal
            .then_with(|| self.entries.cmp(&other.entries))
            .then_with(|| self.f.cmp(&other.f))
            .then_with(|| self.guard.cmp(&other.guard))
            .then_with(|| self.params.cmp(&other.params))
    }
}

impl aver_rt::AverDisplay for Shrink {
    fn aver_display(&self) -> String {
        format!(
            "Shrink({})",
            vec![
                format!("f: {}", self.f.aver_display_inner()),
                format!("params: {}", self.params.aver_display_inner()),
                format!("guard: {}", self.guard.aver_display_inner()),
                format!("entries: {}", self.entries.aver_display_inner())
            ]
            .join(", ")
        )
    }
    fn aver_display_inner(&self) -> String {
        self.aver_display()
    }
}

#[derive(Clone, Debug, Eq)]
pub struct Fact {
    pub law: Law,
    pub proof: Proof,
}

impl Fact {
    fn aver_fast_eq(&self, other: &Self) -> bool {
        self.law == other.law && self.proof == other.proof
    }
}

impl PartialEq for Fact {
    #[inline]
    fn eq(&self, other: &Self) -> bool {
        aver_rt::shared_items::top(self, other, Self::aver_fast_eq)
    }
}

impl aver_rt::WalkEq for Fact {
    fn walk_eq<'v>(&'v self, other: &'v Self, walk: aver_rt::Walk<'_, 'v>) -> bool {
        self.law == other.law && self.proof.walk_eq(&other.proof, walk)
    }
}

impl std::hash::Hash for Fact {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        aver_rt::shared_hash::hash(self, state)
    }
}

impl aver_rt::WalkHash for Fact {
    fn stream<H: std::hash::Hasher>(&self, state: &mut H, left: u32) -> u32 {
        std::hash::Hash::hash(&self.law, state);
        let left = aver_rt::WalkHash::stream(&self.proof, state, left);
        left
    }

    fn walk_hash(&self, walk: aver_rt::HashWalk<'_>) -> u64 {
        let h = &mut aver_rt::shared_hash::node_hasher();
        std::hash::Hash::hash(&self.law, h);
        std::hash::Hasher::write_u64(h, aver_rt::WalkHash::walk_hash(&self.proof, walk));
        std::hash::Hasher::finish(h)
    }
}

impl PartialOrd for Fact {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for Fact {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        std::cmp::Ordering::Equal
            .then_with(|| self.law.cmp(&other.law))
            .then_with(|| self.proof.cmp(&other.proof))
    }
}

impl aver_rt::AverDisplay for Fact {
    fn aver_display(&self) -> String {
        format!(
            "Fact({})",
            vec![
                format!("law: {}", self.law.aver_display_inner()),
                format!("proof: {}", self.proof.aver_display_inner())
            ]
            .join(", ")
        )
    }
    fn aver_display_inner(&self) -> String {
        self.aver_display()
    }
}

pub type Script = Box<Script__Fields>;

#[derive(Clone, Debug, Eq)]
pub struct Script__Fields {
    pub ends: AverStr,
    pub endings: aver_rt::AverList<Ending>,
    pub obligation: Law,
    pub defs: aver_rt::AverList<Def>,
    pub consts: aver_rt::AverList<Const>,
    pub sums: aver_rt::AverList<Sum>,
    pub recs: aver_rt::AverList<Rec>,
    pub sigs: aver_rt::AverList<FnSig>,
    pub laws: aver_rt::AverList<Law>,
    pub shrinks: aver_rt::AverList<Shrink>,
    pub facts: aver_rt::AverList<Fact>,
    pub proof: Proof,
}

impl Script__Fields {
    fn aver_fast_eq(&self, other: &Self) -> bool {
        self.ends == other.ends
            && self.endings == other.endings
            && self.obligation == other.obligation
            && self.defs == other.defs
            && self.consts == other.consts
            && self.sums == other.sums
            && self.recs == other.recs
            && self.sigs == other.sigs
            && self.laws == other.laws
            && self.shrinks == other.shrinks
            && aver_rt::shared_items::fast_list(&self.facts, &other.facts, |x, y| {
                (*x).aver_fast_eq(&(*y))
            })
            && self.proof == other.proof
    }
}

impl PartialEq for Script__Fields {
    #[inline]
    fn eq(&self, other: &Self) -> bool {
        aver_rt::shared_items::top(self, other, Self::aver_fast_eq)
    }
}

impl aver_rt::WalkEq for Script__Fields {
    fn walk_eq<'v>(&'v self, other: &'v Self, walk: aver_rt::Walk<'_, 'v>) -> bool {
        self.ends == other.ends
            && self.endings == other.endings
            && self.obligation == other.obligation
            && self.defs == other.defs
            && self.consts == other.consts
            && self.sums == other.sums
            && self.recs == other.recs
            && self.sigs == other.sigs
            && self.laws == other.laws
            && self.shrinks == other.shrinks
            && aver_rt::shared_items::eq_list(&self.facts, &other.facts, walk, |x, y, walk| {
                (*x).walk_eq(&(*y), walk)
            })
            && self.proof.walk_eq(&other.proof, walk)
    }
}

impl std::hash::Hash for Script__Fields {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        aver_rt::shared_hash::hash(self, state)
    }
}

impl aver_rt::WalkHash for Script__Fields {
    fn stream<H: std::hash::Hasher>(&self, state: &mut H, left: u32) -> u32 {
        if left == 0 {
            return 0;
        }
        let left = left - 1;
        std::hash::Hash::hash(&self.ends, state);
        std::hash::Hash::hash(&self.endings, state);
        std::hash::Hash::hash(&self.obligation, state);
        std::hash::Hash::hash(&self.defs, state);
        std::hash::Hash::hash(&self.consts, state);
        std::hash::Hash::hash(&self.sums, state);
        std::hash::Hash::hash(&self.recs, state);
        std::hash::Hash::hash(&self.sigs, state);
        std::hash::Hash::hash(&self.laws, state);
        std::hash::Hash::hash(&self.shrinks, state);
        let left = aver_rt::shared_items::stream_items(
            self.facts.iter(),
            state,
            left,
            |x, state, left| aver_rt::WalkHash::stream(&(*x), state, left),
        );
        let left = aver_rt::WalkHash::stream(&self.proof, state, left);
        left
    }

    fn walk_hash(&self, walk: aver_rt::HashWalk<'_>) -> u64 {
        let h = &mut aver_rt::shared_hash::node_hasher();
        std::hash::Hash::hash(&self.ends, h);
        std::hash::Hash::hash(&self.endings, h);
        std::hash::Hash::hash(&self.obligation, h);
        std::hash::Hash::hash(&self.defs, h);
        std::hash::Hash::hash(&self.consts, h);
        std::hash::Hash::hash(&self.sums, h);
        std::hash::Hash::hash(&self.recs, h);
        std::hash::Hash::hash(&self.sigs, h);
        std::hash::Hash::hash(&self.laws, h);
        std::hash::Hash::hash(&self.shrinks, h);
        std::hash::Hasher::write_u64(
            h,
            aver_rt::shared_items::parts_list(&self.facts, walk, |x, walk| {
                aver_rt::WalkHash::walk_hash(&(*x), walk)
            }),
        );
        std::hash::Hasher::write_u64(h, aver_rt::WalkHash::walk_hash(&self.proof, walk));
        std::hash::Hasher::finish(h)
    }
}

impl PartialOrd for Script__Fields {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for Script__Fields {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        std::cmp::Ordering::Equal
            .then_with(|| self.consts.cmp(&other.consts))
            .then_with(|| self.defs.cmp(&other.defs))
            .then_with(|| self.endings.cmp(&other.endings))
            .then_with(|| self.ends.cmp(&other.ends))
            .then_with(|| self.facts.cmp(&other.facts))
            .then_with(|| self.laws.cmp(&other.laws))
            .then_with(|| self.obligation.cmp(&other.obligation))
            .then_with(|| self.proof.cmp(&other.proof))
            .then_with(|| self.recs.cmp(&other.recs))
            .then_with(|| self.shrinks.cmp(&other.shrinks))
            .then_with(|| self.sigs.cmp(&other.sigs))
            .then_with(|| self.sums.cmp(&other.sums))
    }
}

impl aver_rt::AverDisplay for Script__Fields {
    fn aver_display(&self) -> String {
        format!(
            "Script({})",
            vec![
                format!("ends: {}", self.ends.aver_display_inner()),
                format!("endings: {}", self.endings.aver_display_inner()),
                format!("obligation: {}", self.obligation.aver_display_inner()),
                format!("defs: {}", self.defs.aver_display_inner()),
                format!("consts: {}", self.consts.aver_display_inner()),
                format!("sums: {}", self.sums.aver_display_inner()),
                format!("recs: {}", self.recs.aver_display_inner()),
                format!("sigs: {}", self.sigs.aver_display_inner()),
                format!("laws: {}", self.laws.aver_display_inner()),
                format!("shrinks: {}", self.shrinks.aver_display_inner()),
                format!("facts: {}", self.facts.aver_display_inner()),
                format!("proof: {}", self.proof.aver_display_inner())
            ]
            .join(", ")
        )
    }
    fn aver_display_inner(&self) -> String {
        self.aver_display()
    }
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct Given {
    pub name: AverStr,
    pub fin: crate::proof_kernel::aver_generated::kernel::term::Fin,
}

impl PartialOrd for Given {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for Given {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        std::cmp::Ordering::Equal
            .then_with(|| self.fin.cmp(&other.fin))
            .then_with(|| self.name.cmp(&other.name))
    }
}

impl aver_rt::AverDisplay for Given {
    fn aver_display(&self) -> String {
        format!(
            "Given({})",
            vec![
                format!("name: {}", self.name.aver_display_inner()),
                format!("fin: {}", self.fin.aver_display_inner())
            ]
            .join(", ")
        )
    }
    fn aver_display_inner(&self) -> String {
        self.aver_display()
    }
}

pub type Goal = aver_rt::Counted<Goal__Fields>;

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct Goal__Fields {
    pub __count: aver_rt::Count,
    pub obligation: Law,
    pub finite: aver_rt::AverList<Given>,
    pub lists: aver_rt::AverList<AverStr>,
    pub ints: aver_rt::AverList<AverStr>,
    pub defs: aver_rt::AverList<Def>,
    pub consts: aver_rt::AverList<Const>,
    pub sums: aver_rt::AverList<Sum>,
    pub recs: aver_rt::AverList<Rec>,
    pub laws: aver_rt::AverList<Law>,
    pub facts: aver_rt::AverList<Fact>,
    pub hyps: aver_rt::AverList<Hyp>,
}

// SAFETY: `count` is always the same field.
unsafe impl aver_rt::Counts for Goal__Fields {
    fn count(&self) -> &aver_rt::Count {
        &self.__count
    }
}

impl PartialOrd for Goal__Fields {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for Goal__Fields {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        std::cmp::Ordering::Equal
            .then_with(|| self.consts.cmp(&other.consts))
            .then_with(|| self.defs.cmp(&other.defs))
            .then_with(|| self.facts.cmp(&other.facts))
            .then_with(|| self.finite.cmp(&other.finite))
            .then_with(|| self.hyps.cmp(&other.hyps))
            .then_with(|| self.ints.cmp(&other.ints))
            .then_with(|| self.laws.cmp(&other.laws))
            .then_with(|| self.lists.cmp(&other.lists))
            .then_with(|| self.obligation.cmp(&other.obligation))
            .then_with(|| self.recs.cmp(&other.recs))
            .then_with(|| self.sums.cmp(&other.sums))
    }
}

impl aver_rt::AverDisplay for Goal__Fields {
    fn aver_display(&self) -> String {
        format!(
            "Goal({})",
            vec![
                format!("obligation: {}", self.obligation.aver_display_inner()),
                format!("finite: {}", self.finite.aver_display_inner()),
                format!("lists: {}", self.lists.aver_display_inner()),
                format!("ints: {}", self.ints.aver_display_inner()),
                format!("defs: {}", self.defs.aver_display_inner()),
                format!("consts: {}", self.consts.aver_display_inner()),
                format!("sums: {}", self.sums.aver_display_inner()),
                format!("recs: {}", self.recs.aver_display_inner()),
                format!("laws: {}", self.laws.aver_display_inner()),
                format!("facts: {}", self.facts.aver_display_inner()),
                format!("hyps: {}", self.hyps.aver_display_inner())
            ]
            .join(", ")
        )
    }
    fn aver_display_inner(&self) -> String {
        self.aver_display()
    }
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub struct Hyp {
    pub name: AverStr,
    pub eqn: crate::proof_kernel::aver_generated::kernel::term::Eqn,
}

impl PartialOrd for Hyp {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for Hyp {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        std::cmp::Ordering::Equal
            .then_with(|| self.eqn.cmp(&other.eqn))
            .then_with(|| self.name.cmp(&other.name))
    }
}

impl aver_rt::AverDisplay for Hyp {
    fn aver_display(&self) -> String {
        format!(
            "Hyp({})",
            vec![
                format!("name: {}", self.name.aver_display_inner()),
                format!("eqn: {}", self.eqn.aver_display_inner())
            ]
            .join(", ")
        )
    }
    fn aver_display_inner(&self) -> String {
        self.aver_display()
    }
}

/// A law's when, if it has one.
#[inline(always)]
pub fn premiseOf(law @ _: &Law) -> Option<crate::proof_kernel::aver_generated::kernel::term::Term> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = law.premise.clone();
        match aver_rt::list_uncons(&__list_subject) {
            Some((p, rest)) => Some(p.clone()),
            None => None,
        }
    }
}

/// The names of typed variables, in order.
#[inline(always)]
pub fn givenNames(
    gs @ _: &aver_rt::AverList<crate::proof_kernel::aver_generated::kernel::term::TypedVar>,
) -> aver_rt::AverList<AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = gs;
        match aver_rt::list_uncons(__list_subject) {
            Some((g, rest)) => aver_rt::AverList::prepend_owned(
                g.name.clone(),
                crate::proof_kernel::aver_generated::kernel::proof::givenNames(&rest),
            ),
            None => aver_rt::AverList::empty(),
        }
    }
}

/// A definition by name.
#[inline(always)]
pub fn findDef(name @ _: &AverStr, ds @ _: &aver_rt::AverList<Def>) -> Option<Def> {
    let mut __hold1: aver_rt::AverList<Def> = <aver_rt::AverList<Def>>::empty();
    let mut ds @ _: &aver_rt::AverList<Def> = ds;
    loop {
        crate::proof_kernel::cancel_checkpoint();
        {
            let __list_subject = ds;
            match aver_rt::list_uncons_lent_head(__list_subject) {
                Some((d, rest)) => {
                    if (&(d.name) == name) {
                        return Some(d.clone());
                    } else {
                        {
                            let __tco1 = rest;
                            match __tco1 {
                                aver_rt::ListRest::Lent(__rest) => {
                                    ds = __rest;
                                }
                                aver_rt::ListRest::Owned(__rest) => {
                                    __hold1 = __rest;
                                    ds = &__hold1;
                                }
                                aver_rt::ListRest::Next => {
                                    if ::core::ptr::eq(ds, &__hold1) {
                                        aver_rt::list_step_rest(&mut __hold1);
                                    } else {
                                        __hold1 = aver_rt::list_rest(ds);
                                    }
                                    ds = &__hold1;
                                }
                            }
                            continue;
                        }
                    }
                }
                None => {
                    return None;
                }
            }
        }
    }
}

#[allow(dead_code)]
#[inline(always)]
pub fn __ret_findDef<'a>(
    name @ _: &AverStr,
    ds @ _: &'a aver_rt::AverList<Def>,
) -> Option<&'a Def> {
    let mut __walk = ds.iter();
    loop {
        crate::proof_kernel::cancel_checkpoint();
        match __walk.next() {
            None => {
                return None;
            }
            Some(d @ _) => {
                if (&(d.name) == name) {
                    return Some(d);
                } else {
                    continue;
                }
            }
        }
    }
}

/// The constructors of a sum, in order.
#[inline(always)]
pub fn variantNames(vs @ _: &aver_rt::AverList<Variant>) -> aver_rt::AverList<AverStr> {
    crate::proof_kernel::cancel_checkpoint();
    {
        let __list_subject = vs;
        match aver_rt::list_uncons(__list_subject) {
            Some((v, rest)) => aver_rt::AverList::prepend_owned(
                v.name.clone(),
                crate::proof_kernel::aver_generated::kernel::proof::variantNames(&rest),
            ),
            None => aver_rt::AverList::empty(),
        }
    }
}
