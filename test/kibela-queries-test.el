;; -*- lexical-binding: t; -*-

(require 'kibela)
(require 'ert)

(ert-deftest test-kibela-graphql-query-group-notes-prev ()
  (let ((expected (graphql-query
                   (:arguments (($id . ID!) ($perPage . Int!) ($cursor . String))
                               (group
                                :arguments ((id . ($ id)))
                                (notes
                                 :arguments((last . ($ perPage))
                                            (before . ($ cursor))
                                            (orderBy . ((field . CONTENT_UPDATED_AT) (direction . DESC))))
                                 (pageInfo
                                  hasNextPage
                                  hasPreviousPage)
                                 (edges
                                  cursor
                                  (node
                                   id
                                   title
                                   content
                                   contentUpdatedAt
                                   coediting
                                   canBeUpdated
                                   url))))))))
    (should (equal expected kibela-graphql-query-group-notes-prev))))

(ert-deftest test-kibela-graphql-query-group-notes-next ()
  (let ((expected (graphql-query
                   (:arguments (($id . ID!) ($perPage . Int!) ($cursor . String))
                               (group
                                :arguments ((id . ($ id)))
                                (notes
                                 :arguments((first . ($ perPage))
                                            (after . ($ cursor))
                                            (orderBy . ((field . CONTENT_UPDATED_AT) (direction . DESC))))
                                 (pageInfo
                                  hasNextPage
                                  hasPreviousPage)
                                 (edges
                                  cursor
                                  (node
                                   id
                                   title
                                   content
                                   contentUpdatedAt
                                   coediting
                                   canBeUpdated
                                   url))))))))
    (should (equal expected kibela-graphql-query-group-notes-next))))

(ert-deftest test-kibela-graphql-query-recent-browsing-notes-prev ()
  (let ((expected (graphql-query
                   (:arguments
                    (($perPage . Int!) ($cursor . String))
                    (noteBrowsingHistories
                     :arguments
                     ((last . ($ perPage)) (before . ($ cursor)))
                     (pageInfo hasNextPage hasPreviousPage)
                     (edges
                      cursor
                      (node
                       (note id title content contentUpdatedAt coediting canBeUpdated url))))))))
    (should (equal expected kibela-graphql-query-recent-browsing-notes-prev))))

(ert-deftest test-kibela-graphql-query-recent-browsing-notes-next ()
  (let ((expected (graphql-query
                   (:arguments
                    (($perPage . Int!) ($cursor . String))
                    (noteBrowsingHistories
                     :arguments
                     ((first . ($ perPage)) (after . ($ cursor)))
                     (pageInfo hasNextPage hasPreviousPage)
                     (edges
                      cursor
                      (node
                       (note id title content contentUpdatedAt coediting canBeUpdated url))))))))
    (should (equal expected kibela-graphql-query-recent-browsing-notes-next))))

(ert-deftest test-kibela-graphql-query-note ()
  (let ((expected (graphql-query
                   (:arguments
                    (($id . ID!))
                    (note
                     :arguments
                     ((id . ($ id)))
                     title
                     content
                     coediting
                     canBeUpdated
                     isLikedByCurrentUser
                     url
                     (groups id name)
                     (folders
                      :arguments ((first . 100)) (edges (node id fullName (group id name)))))))))
    (should (equal expected kibela-graphql-query-note))))

(ert-deftest test-kibela-graphql-query-default-group ()
  (let ((expected (graphql-query ((defaultGroup id name)))))
    (should (equal expected kibela-graphql-query-default-group))))

(ert-deftest test-kibela-graphql-query-note-templates ()
  (let ((expected (graphql-query
                   ((noteTemplates
                     :arguments ((first . 100))
                     (edges
                      (node
                       id
                       name
                       title
                       evaluatedTitle
                       content
                       (groups id name)
                       (folders id fullName evaluatedFullName (group id name)))))))))
    (should (equal expected kibela-graphql-query-note-templates))))

(ert-deftest test-kibela-graphql-mutation-create-note ()
  (let ((expected (graphql-mutation
                   (:arguments
                    (($input . CreateNoteInput!))
                    (createNote :arguments ((input . ($ input))) (note title content))))))
    (should (equal expected kibela-graphql-mutation-create-note))))

(ert-deftest test-kibela-graphql-mutation-update-note ()
  (let ((expected (graphql-mutation
                   (:arguments
                    (($input . UpdateNoteInput!))
                    (updateNote :arguments ((input . ($ input))) (note title content))))))
    (should (equal expected kibela-graphql-mutation-update-note))))

(ert-deftest test-kibela-graphql-mutation-like-note ()
  (let ((expected (graphql-mutation
                   (:arguments
                    (($input . LikeInput!))
                    (like
                     :arguments ((input . ($ input)))
                     (likers :arguments ((first . 100)) (totalCount) (edges (node id))))))))
    (should (equal expected kibela-graphql-mutation-like-note))))

(ert-deftest test-kibela-graphql-mutation-unlike-note ()
  (let ((expected (graphql-mutation
                   (:arguments
                    (($input . UnlikeInput!))
                    (unlike
                     :arguments ((input . ($ input)))
                     (likers :arguments ((first . 100)) (totalCount) (edges (node id))))))))
    (should (equal expected kibela-graphql-mutation-unlike-note))))