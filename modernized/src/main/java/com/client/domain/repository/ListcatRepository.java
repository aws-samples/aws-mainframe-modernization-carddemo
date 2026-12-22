package com.client.domain.repository;

import com.client.domain.model.Listcat;
import org.springframework.data.jpa.repository.JpaRepository;
import org.springframework.stereotype.Repository;

/**
 * Spring Data JPA Repository for: LISTCAT
 * @citation cpy/LISTCAT.cpy
 * Target: PostgreSQL on Cloud SQL (schema from the approved Agent 07 plan).
 */
@Repository
public interface ListcatRepository extends JpaRepository<Listcat, String> {
}
