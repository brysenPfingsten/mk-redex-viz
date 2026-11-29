const appendo = `(defrel (appendo l s out)
  (conde
    [(== l '())
    (== s out)]
    [(fresh (a d res)
      (== l (cons a d))
      (== out (cons a res))
      (appendo d s res))]
  ))

(run* (q) (appendo (list 'minikanren) (list 'visualizer) q))`;

const appendoh1 = `(defrel (appendoh l s out)
  (conde
   [(== l '()) (== s out)]
   [(fresh (a d res)
      (== l (cons a d))
      (== out (cons a res))
      (appendoh d s out))]))

(run* (q) (appendoh '(dog) q '(dog cat)))`

const appendoh2 = `(defrel (appendoh l s out)
  (conde
   [(== l '()) (== s out)]
   [(fresh (a d res)
      (appendoh d s res)
      (== l (cons a d))
      (== out (cons a res)))]))

(run* (q r s) (appendoh q r s))`

const same = `(defrel (same x y)
  (== x y))

(run* (q)
  (conde
    [(conde
       [(same q 'turtle)]
       [(same q 'cat)]
       [(== q 'dog)])]
    [(same q 'fish)]))`

const div3o = `(defrel (same-counto bn)
  (conde
   [(== bn \`(1 1))]
   [(fresh (a ad dd)
      (== \`(,a ,ad . ,dd) bn)
      (conde
       [(== a ad) (same-counto dd)]
       [(== \`(,a ,ad) '(1 0)) (mod+1o dd)]
       [(== \`(,a ,ad) '(0 1)) (mod+2o dd)]))]))

(defrel (mod+1o bn)
  (conde
   [(== bn \`(0 1))]
   [(fresh (a ad dd)
      (== \`(,a ,ad . ,dd) bn)
      (conde
       [(== a ad) (mod+1o dd)]
       [(== \`(,a ,ad) '(1 0)) (mod+2o dd)]
       [(== \`(,a ,ad) '(0 1)) (same-counto dd)]))]))

(defrel (mod+2o bn)
  (conde
   [(== bn '(1))]
   [(fresh (a ad dd)
      (== \`(,a ,ad . ,dd) bn)
      (conde
       [(== a ad) (mod+2o dd)]
       [(== \`(,a ,ad) '(1 0)) (same-counto dd)]
       [(== \`(,a ,ad) '(0 1)) (mod+1o dd)]))]))

(defrel (multiple-of-threeo bn)
  (conde
   [(== bn '())]
   [(same-counto bn)]))

(run* (q) (multiple-of-threeo q))`

const membero = `(defrel (membero l x out)
  (fresh (a d)
        (== (cons a d) l)
    (conde
      [(=/= a x)
      (membero d x out)]
      [(== a x)
      (== l out)]
    )))

(run* (q) (membero (list 'dog 'lion 'bear 'giraffe 'lion) 'lion q))`

export interface Example {
  label: string;
  code: string;
}

export const examples: Example[] = [
  { label: 'appendo', code: appendo },
  { label: 'appendoh 1', code: appendoh1 },
  { label: 'appendoh 2', code: appendoh2 },
  { label: 'same', code: same },
  { label: 'div3o', code: div3o },
  { label: 'membero', code: membero },
];
